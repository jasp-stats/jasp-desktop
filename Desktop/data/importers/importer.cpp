//
// Copyright (C) 2013-2026 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
#include "importer.h"
#include "qutils.h"
#include "columnutils.h"
#include "log.h"
#include <QMutexLocker>
#include <QThread>
#include <QVariant>
#include <QScopeGuard>
#include "../datasetpackage.h"
#include "timers.h"
#include "undostack.h"
#include <QThreadPool>
#include <memory>
#include <queue>
#include "data/asyncloader.h"
#include "gui/preferencesmodel.h"

namespace
{
void initColumnFromImport(ImportColumn * importColumn, Column * column, const std::function<void(int)> & progressCells)
{
	int prevRowSent = 0,
		stepSize	= std::max(int(importColumn->size())/100, 100);

	auto handleRow = [&](int curRow)
	{
		if(progressCells && (curRow - prevRowSent > stepSize || curRow >= int(importColumn->size()) - 1))
		{
			progressCells(curRow - prevRowSent);
			prevRowSent = curRow;
		}
	};

	column->db().preloadInterfaceForThread();

	//Data-fact metadata the import knows but the sniffing cannot derive. It goes in *before* the
	//values: initFromLookups measures the column widths with the decided type applied (see
	//Column::setType), and that measurement must render with the final metadata - a currency
	//column with code SEK shows "kr", not the interface locale's own symbol.
	//Only when the column has no opinion of its own, though: a sync must not clobber what the
	//user gave the column in the data editor (the file decides for columns that have none), and
	//a recycled column is cleared at recycle time so it reads as fresh (see the newColumns loop).
	if(column->currencyCode().empty() && !importColumn->currencyCode().empty())
		column->setCurrencyCode(importColumn->currencyCode());
	if(column->timezone().empty() && !importColumn->timezone().empty())
		column->setTimezone(importColumn->timezone());

	column->initFromLookups(
				importColumn->name(),
				importColumn->size(),
				[importColumn, &handleRow](size_t row) { handleRow(int(row)); return importColumn->valueLookup(row); },
				[importColumn, &handleRow](size_t row) { handleRow(int(row)); return importColumn->labelLookup(row); },
				importColumn->title(),
				importColumn->getColumnType(),
				importColumn->allEmptyValuesAsStrings(),
				DataSetPackage::thresholdScale(),
				DataSetPackage::orderByValueByDefault(),
				importColumn->valuesUseLocale(),
				importColumn->readNumbersAs());
}
} // namespace

Importer::Importer() 
{
	//Turns out that jasp importer and jaspimporter old are not Importers... Great...
	DataSetPackage::pkg()->setIsJaspFile(false);
}

Importer::~Importer() {}

class InitColumnTask : public QRunnable
{
public:
	InitColumnTask(
		ImportColumn * importColumn,
		Column * datasetColumn,
		std::function<void(int)> progressCells = [](int){},
		std::function<void(std::exception_ptr)> onException = nullptr)
		: _importColumn(importColumn), _column(datasetColumn), _progressCells(progressCells), _onException(std::move(onException))
	{
		assert(_column);
		setAutoDelete(true);
	}
	
	void run() override
	{
		//Always notify finish() on every exit path so Importer's wait condition can never deadlock,
		//and capture any exception instead of letting it escape QRunnable::run() and terminate.
		auto notifyFinished = qScopeGuard([this]() { _importColumn->finish(!_progressCells); });

		try
		{
			initColumnFromImport(_importColumn, _column, _progressCells);
		}
		catch(...)
		{
			if(_onException)
				_onException(std::current_exception());
		}
	}
		
private:
	ImportColumn							*	_importColumn	= nullptr;
	Column									*	_column			= nullptr;
	std::function<void(int)>					_progressCells	= nullptr;
	std::function<void(std::exception_ptr)>		_onException;
};

void Importer::importColumnFinished(ImportColumn * column, bool doCallback)
{
	QMutexLocker lock(&_serialFinishing);
	
	try
	{
		_waitingFor.erase(column);
		if(doCallback && _importDataSet && _importDataSet->columnCount() > 0)
			_progressCallback(50 + 25 * (_importDataSet->columnCount() - _waitingFor.size()) / _importDataSet->columnCount());
		delete column;
	}
	catch(std::exception & e)
	{
		Log::log() << "A problem occured during threaded loading: " << e.what() << std::endl;
		if(!_taskException)
			_taskException = std::current_exception();
	}
	catch(...)
	{
		Log::log() << "An unknown problem occured during threaded loading." << std::endl;
		if(!_taskException)
			_taskException = std::current_exception();
	}

	if(_waitingFor.empty())
		_finishCondition.wakeAll();
}

void Importer::loadDataSet(const std::string &locator, DataSet * dataSet, std::function<void(int)> progressCallback)
{
	int64_t timeBeginS = Utils::currentSeconds();
	_progressCallback = progressCallback;
	_synching = false;
	_taskException = nullptr;

	JASPTIMER_RESUME(Importer::loadDataSet loadFile);
	std::unique_ptr<ImportDataSet> importDataSet(loadFile(locator, progressCallback));
	JASPTIMER_STOP(Importer::loadDataSet loadFile);

	if (!importDataSet)
		throw LoaderException("No data loaded", true);

	_importDataSet = importDataSet.get();
	auto clearImportPtr = qScopeGuard([this]() { _importDataSet = nullptr; });
	
	JASPTIMER_RESUME(Importer::loadDataSet createDataSetAndLoad);
	int columnCount = importDataSet->columnCount();

	if (columnCount > 0)
	{
		int		rowCount		= importDataSet->rowCount(),
				totalCells		= rowCount * importDataSet->columnCount(),
				processed		= 0,
				stepSize		= std::max(totalCells/100, 100);
		{
			QMutexLocker lock(&_serialFinishing);
			_waitingFor = std::set<ImportColumn*>(importDataSet->begin(), importDataSet->end());
		}
		QMutex	callMutex;
		
		auto totalCellsCallback = [&,this](int cells)
		{
			QMutexLocker lock(&callMutex);
			if(totalCells > 0 && ((processed % stepSize) + cells > stepSize || processed + cells >= totalCells))
				_progressCallback(50 + 25 * float(processed + cells) / float(totalCells));
			processed += cells;
		};

		auto recordTaskException = [this](std::exception_ptr ex)
		{
			QMutexLocker lock(&_serialFinishing);
			if(!_taskException)
				_taskException = ex;
		};

		dataSet->beginBatchedToDB(true);	//defer the model announcements: one reset at batch end instead of two per column
		bool batchEnded = false;
		auto ensureBatchEnd = qScopeGuard([&]() {
			if(!batchEnded)
				dataSet->endBatchedToDB();
		});

		dataSet->setDescription(importDataSet->description());
		dataSet->setColumnCount(columnCount);
		dataSet->setRowCount(rowCount);
		
		for(int colNo=0; colNo<columnCount; colNo++)
		{
			ImportColumn	* importColumn	= importDataSet->getColumn(colNo);
			Column			* dataSetColumn	= dataSet->column(colNo);
			InitColumnTask	* task			= new InitColumnTask(importColumn, dataSetColumn, totalCellsCallback, recordTaskException);
			
			connect(importColumn, &ImportColumn::finished, this, &Importer::importColumnFinished, Qt::DirectConnection);
			
			QThreadPool::globalInstance()->start(task);
		}
		
		{
			QMutexLocker lock(&_serialFinishing);
			while(!_waitingFor.empty())
				_finishCondition.wait(&_serialFinishing);
		}

		//importColumnFinished already deleted every completed ImportColumn; clear the vector so
		//~ImportDataSet won't double-free them (even if we rethrow below).
		importDataSet->clearColumns();

		if(_taskException)
			std::rethrow_exception(_taskException);
		
		batchEnded = true;
		dataSet->endBatchedToDB([&](float f){ progressCallback(75 + f * 25); });
	}
	JASPTIMER_STOP(Importer::loadDataSet createDataSetAndLoad);
	
	importDataSet->clearColumns();
	
	int64_t totalS = (Utils::currentSeconds() - timeBeginS);
	Log::log() << "Loading '" << locator << "' took " << totalS << "s or " << (totalS / 60) << "m" << std::endl;
}

void Importer::syncDataSet(const std::string &locator, DataSet * dataSet, std::function<void(int)> progress)
{
	Log::log() << "[Importer::syncDataSet] START: locator=" << locator << ", dataSetId=" << (dataSet ? dataSet->id() : -1) << std::endl;

	if(!dataSet)
		throw LoaderException(fq(tr("No dataset found for sync")));

	_synching			= true;
	_progressCallback	= progress;
	int64_t timeBeginS	= Utils::currentSeconds();

	//Stage 1 (worker thread): read and parse the external file into an isolated ImportDataSet
	//without touching the live GUI-owned DataSet. If loadFile throws, the dataset stays intact.
	std::unique_ptr<ImportDataSet> importDataSet(loadFile(locator, progress));
	Log::log() << "[Importer::syncDataSet] loadFile returned, importDataSet=" << importDataSet.get() << std::endl;

	if(!importDataSet)
		throw LoaderException("No data loaded", true);

	Log::log() << "[Importer::syncDataSet] Calling checkDoSync" << std::endl;
	if(! emit DataSetPackage::pkg()->checkDoSync())
	{
		Log::log() << "[Importer::syncDataSet] checkDoSync returned false, aborting" << std::endl;
		_synching = false;
		return;
	}
	Log::log() << "[Importer::syncDataSet] checkDoSync returned true, continuing" << std::endl;

	//Stage 2 (DataSet's owning GUI thread): apply the parsed columns atomically to the live
	//QAbstractTableModel / Columns / Labels on their owning thread so views never read half-mutated
	//vectors, Label/Column destruction never triggers cross-thread QCoreApplication::sendEvent
	//assertions, and SQLite writes do not contend with GUI-thread calls.
	auto applySyncOnDataSetThread = [&]()
	{
		struct SynchingGuard
		{
			DataSet * ds;
			explicit SynchingGuard(DataSet * ds) : ds(ds)	{ if(ds) ds->setSynchingData(true);		}
			~SynchingGuard()								{ if(ds) ds->setSynchingData(false);	}
		} synchingGuard(dataSet);

		const bool rowCountChanged = importDataSet->rowCount() != dataSet->rowCount();
		Log::log() << "[Importer::syncDataSet] rowCountChanged=" << rowCountChanged << std::endl;

		ColumnSet oldColumns;
		for(Column * c : dataSet->columns())
			if(!c->isComputed())
				oldColumns.insert(c);

		stringvec	changedColumns,
					missingColumns,
					newColumnOrder;
		strstrmap	changeNameColumns; //origname -> newname

		const int	rowCount	= importDataSet->rowCount(),
					totalCells	= rowCount * importDataSet->columnCount(),
					stepSize	= std::max(totalCells/100, 100);
		int			processed	= 0;

		auto totalCellsCallback = [&](int cells)
		{
			if(totalCells > 0 && ((processed % stepSize) + cells > stepSize || processed + cells >= totalCells))
				_progressCallback(50 + 25 * float(processed + cells) / float(totalCells));
			processed += cells;
		};

		dataSet->beginBatchedToDB(true);	//defer the model announcements: one reset at batch end instead of two per column
		bool batchEnded = false;
		auto ensureBatchEnd = qScopeGuard([&]() {
			if(!batchEnded)
				dataSet->endBatchedToDB();
		});

		dataSet->setRowCount(importDataSet->rowCount());

		std::vector<std::pair<ImportColumn *, Column *>> columnsToInit;
		ImportColumns newColumns;

		//First we simply make sure that every column in the import dataset that has the same name as one in the data is linked to it.
		for (ImportColumn * importColumn : importDataSet->columns())
		{
			newColumnOrder.push_back(importColumn->name());

			Column * dataSetColumn = dataSet->column(importColumn->name());

			if(dataSetColumn)
			{
				oldColumns.erase(dataSetColumn);

				//Is there a difference?
				if(dataSetColumn->isColumnDifferentFromStringLookUps(
					importColumn->title(),
					importColumn->size(),
					[&importColumn](size_t r){ return importColumn->valueLookupAsShown(r); },
					[&importColumn](size_t r, double & number){ return ColumnUtils::getDoubleValue(importColumn->valueLookup(r), number, importColumn->valuesUseLocale()); }, //Just like Column::setValues reads it
					[&importColumn](size_t r){ return importColumn->labelLookup(r); },
					importColumn->allEmptyValuesAsStrings(),
					importColumn->readNumbersAs()
					))
				{
					columnsToInit.emplace_back(importColumn, dataSetColumn);
					changedColumns.push_back(dataSetColumn->name());
				}
				else if(rowCountChanged)
					changedColumns.push_back(dataSetColumn->name());
			}
			else
				newColumns.push_back(importColumn);
		}

		//lets make sure to replace any changed columns by going through the columns in a predictable order:
		std::queue<Column*> oldColQ;
		for(Column * col : dataSet->columns())
			if(oldColumns.count(col))
				oldColQ.push(col);

		//prefs() is absent when the importer runs without the GUI (unit tests, headless use);
		bool keepMissingColsWhenSyncing = PreferencesModel::prefs() && PreferencesModel::prefs()->keepMissingColsWhenSyncing();

		for(ImportColumn * newColumn : newColumns)
		{
			Log::log() << "New column " << newColumn->name() << std::endl;

			Column * dataSetColumn = (!keepMissingColsWhenSyncing && oldColQ.size() > 0) ? oldColQ.front() : dataSet->createColumn(newColumn->name());

			if(!keepMissingColsWhenSyncing && oldColQ.size() > 0 && oldColQ.front() == dataSetColumn)
			{
				changeNameColumns[dataSetColumn->name()] = newColumn->name();

				//A recycled column is a different column now: the metadata of the column it replaces
				//must not bleed into the replacement (initColumnFromImport fills the blanks from the file's
				//own detection, and only then - see there).
				dataSetColumn->setCurrencyCode("");
				dataSetColumn->setTimezone("");

				oldColQ.pop();
			}

			columnsToInit.emplace_back(newColumn, dataSetColumn);
			oldColumns.erase(dataSetColumn); //cause were replacing it with whatever the new column is
		}

		for(const auto & pair : columnsToInit)
			initColumnFromImport(pair.first, pair.second, totalCellsCallback);

		batchEnded = true;
		dataSet->endBatchedToDB([&](float f){ progress(75 + f * 25); });

		for (Column * oldCol : oldColumns) //already checked for not being computed column at creation list
		{
			if (keepMissingColsWhenSyncing)
			{
				//getColumnIndex() gives the column's position in the full dataset, which can exceed
				//newColumnOrder's size (it holds the imported columns plus any missing ones already re-inserted
				//here). Clamp to [0, size] so the insert iterator stays valid; out of range means append.
				int i = dataSet->getColumnIndex(oldCol->name());
				if (i < 0 || i > int(newColumnOrder.size()))
					i = int(newColumnOrder.size());
				newColumnOrder.insert(newColumnOrder.begin() + i, oldCol->name());
			}
			else
			{
				Log::log() << "Column deleted " << oldCol->name() << std::endl;

				missingColumns.push_back(oldCol->name());
				dataSet->removeColumn(oldCol->name());
			}
		}

		emit dataSet->datasetChanged(dataSet->id(), tq(changedColumns), tq(missingColumns), tq(changeNameColumns), rowCountChanged, newColumns.size() > 0);

		const stringvec namesBefore = dataSet->getColumnNames();

		if(newColumnOrder.size() > 0)
			dataSet->columnsReorder(newColumnOrder);

		dataSet->setManualEdits(false); //On the synched dataset itself, which is not necessarily the shown one

		if(rowCountChanged || changedColumns.size() || missingColumns.size() || newColumns.size() || namesBefore != dataSet->getColumnNames())
			dataSet->undoStack()->clear(); //The edits in there were made in other data, undoing them now would change the wrong cells
	};

	if(QThread::currentThread() == dataSet->thread())
	{
		applySyncOnDataSetThread();
	}
	else
	{
		std::exception_ptr applyException;
		const bool invoked = QMetaObject::invokeMethod(
			dataSet,
			[&]()
			{
				try
				{
					applySyncOnDataSetThread();
				}
				catch(...)
				{
					applyException = std::current_exception();
				}
			},
			Qt::BlockingQueuedConnection);

		if(!invoked)
			throw std::runtime_error(fq(tr("Could not apply synchronized data to dataset.")));
		if(applyException)
			std::rethrow_exception(applyException);
	}

	_synching = false;

	int64_t totalS = (Utils::currentSeconds() - timeBeginS);
	Log::log() << "[Importer::syncDataSet] Synching '" << locator << "' took " << totalS << "s or " << (totalS / 60) << "m" << std::endl;
	Log::log() << "[Importer::syncDataSet] END" << std::endl;
}
