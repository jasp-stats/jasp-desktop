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
#include "log.h"
#include <cassert>
#include <QMutexLocker>
#include <QThread>
#include "timers.h"
#include "qutils.h"
#include "dataset.h"
#include "appinfo.h"
#include "workspace.h"
#include "dataenums.h"
#include "columnencoder.h"
#include "columnutils.h"
#include "jsonutilities.h"
#include "databaseinterface.h"
#include "undostack.h"

stringset DataSet::_defaultEmptyvalues;

DataSet::DataSet(Workspace * workspace, int id)
	: DataSetBaseNode(dataSetBaseNodeType::dataSet, workspace),
	  _workspace(workspace)
{
	Log::log() << "DataSet::DataSet(id=" << id << ")" << std::endl;

	_encoder = ColumnEncoder::createCanonical();	// the DataSet owns the mint, the namespaces (views) belong to the filters
	_syncer  = new DataSetSyncer(this);
	_emptyValues	= new EmptyValues(nullptr);
	//DataSetBaseNode already moved `this` to the GUI thread; keep our helper QObjects on the same
	//thread so QFileSystemWatcher, timers, and signals never cross thread boundaries.
	if(_syncer->thread() != thread())
		_syncer->moveToThread(thread());
	if(_emptyValues->thread() != thread())
		_emptyValues->moveToThread(thread());
	connect(_emptyValues,	&EmptyValues::emptyValuesChanged,	this,		&DataSet::emptyValuesChanged			);
	connect(this,			&DataSet::emptyValuesChanged,		_workspace, &Workspace::emptyValuesChanged			);
	
	if(id == -1)			dbCreate();
	else if(id > 0)			dbLoad(id);
	
	_undoStack = new UndoStack(nullptr);
	if(_undoStack->thread() != thread())
		_undoStack->moveToThread(thread());
	
	//Undoing the hand-made edits all the way back to the synced point (setDataFileSynch marks that
	//spot on the stack) means the data matches its data file again, so the synching can go back on.
	connect(_undoStack,			&QUndoStack::cleanChanged,	this,		&DataSet::handleUndoCleanChanged			);
	
	connect(this,			&DataSet::datasetChanged,			this,		&DataSet::handleDataSetChanged			);
	
	connect(this,			&DataSet::showYesNo,				_workspace, &Workspace::showYesNo					);
	connect(this,			&DataSet::askPassword,				_workspace, &Workspace::askPassword					);
	connect(this,			&DataSet::showWarning,				_workspace, &Workspace::showWarning					);
	//The columns change during a synchronization from the data file as well, but that is not an edit by
	//the user: acting on it would switch the external synching off again after every single sync.
	connect(this,			&DataSet::manualEditMade,			this,		[this]()
	{
		if(_synchingDataNow)
			return;

		setManualEdits(true);
	});
	connect(this,			&DataSet::datasetChanged,			_workspace, &Workspace::datasetChanged				);
	connect(this,			&DataSet::labelsReordered,			_workspace, &Workspace::labelsReordered				);

	connect(this,			&DataSet::somethingModified,		_workspace, &Workspace::enableModified				);
	connect(this,			&DataSet::sendFilter,				_workspace, &Workspace::sendFilter					);
	connect(this,			&DataSet::sendFilterByName,			_workspace, &Workspace::sendFilterByName			);
	connect(this,			&DataSet::filtersCountChanged,		_workspace, &Workspace::filtersCountChanged			);
	connect(this,			&DataSet::refreshAllAnalyses,		_workspace, &Workspace::refreshAllAnalyses			);
	connect(this,			&DataSet::refreshAllCompCols,		_workspace, &Workspace::refreshAllCompCols			);
	
	connect(_workspace,		&Workspace::filterByNameDone,		this,		&DataSet::filterByNameDone				);

	_description = fq(tr("Originally created empty by %1 on %2").arg(tq(AppInfo::getShortDesc())).arg(tq(Utils::currentDateTime())));

	connect(_syncer, &DataSetSyncer::askPassword,  this, [this](int, QString title, QString msg) -> QString { return emit askPassword(title, msg); });
	connect(_syncer, &DataSetSyncer::askYesNo,     this, [this](int, QString title, QString msg) -> bool   { return emit showYesNo(title, msg); });
	connect(_syncer, &DataSetSyncer::showWarning,  this, [this](int, QString title, QString msg)          { emit showWarning(title, msg); });
	connect(_syncer, &DataSetSyncer::syncRequired, this, &DataSet::syncRequired);
}

DataSet::~DataSet()
{
	JASPTIMER_SCOPE(DataSet::~DataSet);

	//If this dataset's encoder is the one currently active (shown), make sure the indirection doesn't
	//keep pointing at it once it's freed. Otherwise later encode/decode would dereference freed memory.
	if(ColumnEncoder::currentEncoder() == _encoder)
		ColumnEncoder::setCurrentEncoder(nullptr);

	if(_undoStack)
	{
		disconnect(_undoStack, nullptr, this, nullptr);
		delete _undoStack;
		_undoStack = nullptr;
	}
	delete _syncer;
	_syncer = nullptr;
	delete _encoder;
	_encoder = nullptr;

	for(Column * col : _columns)
		unregisterNode(col);

	_columns.clear();
	
	delete _emptyValues;
	
	for(Filter * f : _filters)
		unregisterNode(f);
		
	_emptyValues	= nullptr;
	_defaultFilter	= nullptr;

	//Detach the shown column *before* the (QObject-child) columns are destroyed below: otherwise the
	//first destroyed column that is the shown one calls setShownColumn(nullptr) -> setShownDataSet,
	//which dereferences this dataset's already-deleted encoder while the workspace is destructing
	//(SEGV at teardown, hit when several datasets lived in one workspace).
	_shownColumn	= nullptr;
	_shownFilter	= nullptr;
}

void DataSet::deleteShownFilter()
{
	if(_shownFilter != _defaultFilter)
		removeFilter(_shownFilter);
}

void DataSet::addFilter()
{
	std::string filterName;
	
	int filterId = 0;
	do
	{
		filterName = fq(tr("Filter %1").arg(filterId++));
	}
	while(filterExists(filterName));
	
	showFilter(createFilter(filterName));
}

Filter *DataSet::loadStoredFilter(const std::string & name)
{
	if(name.empty() || name == DEFAULT_FILTER_NAME)
		return nullptr;	//the default filter is always live; a second default object would be a bug

	if(Filter * existing = filter(name))
		return existing;

	try
	{
		return createFilter(name, false);	//dbLoad by name keeps the row id; registers itself into _filters
	}
	catch(...)
	{
		Log::log() << "DataSet::loadStoredFilter: could not materialise stored filter '" << name << "'" << std::endl;
		return nullptr;
	}
}

void DataSet::showFilter(Filter * f)
{
	if(f->data() != this)
		return;
	
	_shownFilter = f;
	emit shownFilterChanged(this);
	refresh();	
}

Filter * DataSet::showFilter(const std::string &filterName)
{
	if(filterName == "")
	{
		_shownFilter = nullptr;
		return nullptr;
	}
	
	Filter * found = filter(filterName);;
	
	try
	{
		if(!found)
			found = new Filter(this, filterName, false);
	}
	catch(...){}
	
	if(!found)
		found = defaultFilter();
	
	if(found && found != _shownFilter)
		showFilter(found);
	
	return found;
}
	

Filter * DataSet::showFilter(const QString &filterName)
{
	return showFilter(fq(filterName));
}

QString DataSet::name() const
{
	return tq(db().dataSetName(id()));
}

QString DataSet::title() const
{
	return _title.empty() ? name().replace("_", " ") : tq(_title);
}


Filter * DataSet::filter(const std::string &name)
{
	for(Filter * f : _filters)
		if(f->name() == name)
			return f;
	
	return _defaultFilter && _defaultFilter->name() == name ? _defaultFilter : nullptr;
}

Filter *DataSet::filter(int id)
{
	for(Filter * f : _filters)
		if(f->id() == id)
			return f;
	
	return _defaultFilter && _defaultFilter->id() == id ? _defaultFilter : nullptr;
}

void DataSet::registerFilter(Filter *f)
{
	_filters.push_back(f);
	emit filtersCountChanged();
}

void DataSet::removeFilter(Filter *f)
{
	if(!f || f == _defaultFilter)
		return;

	const int removedId = f->id();

	//Before anything is torn down: the consumers of this filter (chained filters, computed
	//columns, computed datasets) are gated on it, and only while it is still in the workspace
	//can the reference scan see who they are. Workspace::onFilterRemoved dispatches whatever
	//the gate held back on it - a dangling reference then fails loudly at run time instead of
	//stalling the consumer invalidated forever.
	if(_workspace)
		_workspace->onFilterRemoved(f, true);	//the input-clearing loop below runs right after

	f->dbDelete();

	//Computed datasets that used this filter as their input would otherwise keep a dangling
	//defaultInputFilterId. Clear it and surface an error so the user knows why the computed dataset
	//can no longer be produced.
	if(removedId > 0 && _workspace)
		for(DataSet * ds : _workspace->dataSets())
			if(ds != this && ds->isComputed() && ds->defaultInputFilterId() == removedId)
			{
				ds->setDefaultInputFilterId(-1);
				ds->setError("The filter used as input for this computed dataset was removed.");
			}

	//If the removed filter is the shown one, pick a surviving replacement so _shownFilter never dangles.
	bool wasShown = _shownFilter == f;
	size_t indexWas = 0;

	Filters newList;
	for(size_t i=0; i<_filters.size(); i++)
		if(_filters[i] != f)
			newList.push_back(_filters[i]);
		else
			indexWas = i;

	_filters = newList;

	emit filterRemoved(f);
	emit filtersCountChanged();

	if(wasShown)
	{
		_shownFilter = _filters.empty() ? _defaultFilter : _filters[std::min(indexWas, _filters.size() - 1)];
		emit shownFilterChanged(this);
		incRevision();
		refresh();
	}

	delete f;
}

void DataSet::dbDelete()
{
	JASPTIMER_SCOPE(DataSet::dbDelete);
	
	assert(_dataSetId != -1);
	
	for(Filter * f : _filters)
	{
		f->dbDelete();
		delete f;
	}
	
	_filters.clear();
	
	
	for(Column * c : _columns)
	{
		c->dbDelete();
		delete c;
	}
	
	_columns.clear();
	_shownColumn	= nullptr; //children are freed above; don't leave a dangling reference

	db().dataSetDelete(_dataSetId);
	
	_dataSetId = -1;
}

void DataSet::markColumnTypeChanged(const QString & columnName)
{
	QMutexLocker lock(&_batchChangedMutex);
	if(!_deferredColumnTypeChanges.contains(columnName))
		_deferredColumnTypeChanges.append(columnName);
}

void DataSet::beginBatchedToDB(bool deferModelAnnouncements)
{
	if(_writeBatchedToDBDepth == 0)
	{
		QMutexLocker lock(&_batchChangedMutex);
		_changedDuringBatch = {};
		_deferredColumnTypeChanges.clear();
	}

	if(deferModelAnnouncements)
		_modelAnnouncementDeferred.store(true, std::memory_order_relaxed);

	_writeBatchedToDBDepth++;
}

void DataSet::endBatchedToDB(std::function<void(float)> progressCallback, Columns columns)
{
	if(columns.size() == 0)
		columns = _columns;

	assert(columns.size() != _columns.size() || _writeBatchedToDBDepth);

	if(_writeBatchedToDBDepth > 0)
		_writeBatchedToDBDepth--;
	
	if(_writeBatchedToDBDepth == 0)
	{
		if(columns.size())
			db().dataSetBatchedValuesUpdate(this, columns, [&progressCallback](float f){ progressCallback(0.75 + (f * 0.25));});
		else
			progressCallback(1);

		//Column names/types have (just) been (re)loaded into this DataSet, so keep our own encoder in
		//sync; when this dataset is the shown/current one it is what the encoder indirection points at.
		// (zoo run 2, codeF): the mint must keep the TYPED triple-per-column shape - a
		//names-only re-mint here (the shape a fresh import/sync ends with, and startFileSyncing's
		//immediate doSync() guarantees one after every load) downgrades every view's block to one
		//slot per column, so a bind-time encodeRScript (rlang/JAGS textareas) mints indexes the
		//engine's typed mint decodes as a different column entirely.
		_encoder->setCurrentNames(getColumnTypesMap());

		incRevision(); //Should trigger reload at engine end
	}

	//The deferred model announcements of an import/sync batch fire here, once: the whole
	//burst (setColumnCount/setRowCount/createColumn-per-column) collapses into a single
	//modelReset instead of one or two per column, followed by any deferred columnTypeChanged
	//notifications for columns whose type changed from a non-unknown type during the batch.
	if(_writeBatchedToDBDepth == 0 && _modelAnnouncementDeferred.load(std::memory_order_relaxed))
	{
		_modelAnnouncementDeferred.store(false, std::memory_order_relaxed);
		const bool dirty = _modelAnnouncementDirty.exchange(false, std::memory_order_relaxed);
		QStringList deferredTypeChanges;
		{
			QMutexLocker lock(&_batchChangedMutex);
			deferredTypeChanges.swap(_deferredColumnTypeChanges);
		}

		if(dirty || !deferredTypeChanges.isEmpty())
		{
			auto flushAnnouncements = [this, dirty, deferredTypeChanges]()
			{
				if(dirty)
					refresh();
				for(const QString & colName : deferredTypeChanges)
					emit columnTypeChanged(colName);
			};

			if(QThread::currentThread() == thread())
				flushAnnouncements();
			else
				QMetaObject::invokeMethod(this, flushAnnouncements, Qt::BlockingQueuedConnection);
		}
	}
}

int DataSet::getColumnIndex(const std::string & name) const 
{
	for(size_t i=0; i<_columns.size(); i++)
		if(_columns[i]->name() == name)
			return i;
	return -1;
}

int DataSet::columnIndex(const Column * col) const
{
	for(size_t i=0; i<_columns.size(); i++)
		if(_columns[i] == col)
			return i;
	return -1;
}

void DataSet::columnsReorder(stringvec order)
{
	//Perhaps the new order is derived from a synched datafile, which lacks any computed columns.
	stringset	compCols,
				orderSet(order.begin(), order.end()),
				colSet;
	
	for(size_t i=0; i<_columns.size(); i++)
	{
		Column * col = _columns[i];
		
		if(col->isComputed())
		{
			if(!orderSet.count(col->name()))
			{
				order.insert(order.begin() + i, col->name()); //Put the computed column right in the data where it used to be
				orderSet.insert(col->name());
			}
			
			compCols.insert(col->name());
		}
	}
	
	assert(order.size() == _columns.size());
	assert(order.size() == orderSet.size());
	
	std::map<std::string, Column*> nameColMap;
	
	for(Column * col : _columns)
	{
		assert(col->name() != "");
		nameColMap[col->name()] = col;
		colSet.insert(col->name());
	}
	
	assert(colSet == orderSet);

	bool alreadyInOrder = true;
	for(size_t i=0; i<_columns.size(); i++)
	{
		if(_columns[i]->name() != order[i])
		{
			alreadyInOrder = false;
			break;
		}
	}
	if(alreadyInOrder)
		return;
	
	for(size_t i=0; i<_columns.size(); i++)
	{
		_columns[i] =  nameColMap[order[i]];
		_columns[i] -> setIndex(i);
	}
	
	incRevision();
	
	refresh();
}

void DataSet::columnRefreshed(Column *column)
{
	if(_modelAnnouncementDeferred.load(std::memory_order_relaxed))
	{
		_modelAnnouncementDirty.store(true, std::memory_order_relaxed);
		return;
	}

	int idx = columnIndex(column);
	emit dataChanged(index(0, idx), index(qMax(rowCount() - 1, 0), idx), roleNames().keys());
}

Column *DataSet::column(const std::string &name)
{
	for(Column * column : _columns)
		if(column->name() == name)
			return column;

	return nullptr;
}

Column *DataSet::column(const QString &name)
{
	return column(fq(name));
}

Column *DataSet::column(int index)
{
	if(index < 0 || index >= _columns.size())
		return nullptr;

	return _columns[index];
}


void DataSet::removeColumn(size_t index)
{
	assert(_dataSetId > 0);

	const bool announce = !_modelAnnouncementDeferred.load(std::memory_order_relaxed);
	if(announce)
		beginRemoveColumns(QModelIndex(), index, index);
	else
		_modelAnnouncementDirty.store(true, std::memory_order_relaxed);

	Column * removeMe = _columns[index];
	_columns.erase(_columns.begin() + index);

	removeMe->dbDelete();
	delete removeMe;
	
	if(announce)
		endRemoveColumns();

	incRevision();
}

void DataSet::removeColumn(const std::string & name)
{
	assert(_dataSetId > 0);
	Column * col = column(name);
	
	if(col)
		removeColumn(columnIndex(col));
}

void DataSet::insertColumns(size_t index, size_t count,	bool alterDataSetTable)
{

	assert(_dataSetId > 0);

	const bool announce = !_modelAnnouncementDeferred.load(std::memory_order_relaxed);
	if(announce)
		beginInsertColumns(QModelIndex(), index, index + count - 1);	//Qt: last = first + count - 1
	else
		_modelAnnouncementDirty.store(true, std::memory_order_relaxed);
	
	intvec colIds = db().columnsInsert(_dataSetId, count, index, "", columnType::unknown, alterDataSetTable);
	
	for(int c = 0; c<colIds.size(); c++)
	{
		Column * newColumn = new Column(this, colIds[c]);

		_columns.insert(_columns.begin()+index+c, newColumn);

		newColumn->setRowCount(_rowCount);
	}
	
	if(announce)
		endInsertColumns();

	incRevision();
}

void DataSet::insertColumn(size_t index, bool alterDataSetTable)
{
	insertColumns(index, 1, alterDataSetTable);
}


QString DataSet::insertColumnSpecial(int columnIndex, const QMap<QString, QVariant>& props)
{
	columnIndex = std::min(std::max(0, columnIndex), columnCount());

	insertColumn(columnIndex);
	
	Column * col = column(columnIndex);

	col->setName(				props.contains("name")			? fq(props["name"].toString())					: freeNewColumnName(columnIndex)	);
	col->setDefaultValues(		props.contains("type")			? columnType(props["type"].toInt())				: columnType::scale					);
	col->setCodeType(			props.contains("computed")		? computedColumnType(props["computed"].toInt())	: computedColumnType::notComputed	);
	col->setComputeFilter(fq(	props.contains("computeFilter")	? props["computeFilter"].toString()				: ""								));

	incRevision();
	
	emit datasetChanged(_dataSetId, tq(stringvec{col->name()}), {}, {}, false, true);

	_encoder->setCurrentNames(	getColumnTypesMap());
	
	if(col->codeType() == computedColumnType::constructorCode || col->codeType() == computedColumnType::rCode)
		setShownColumn(col);
	
	refresh();

	return tq(col->name());
}

Column * DataSet::createColumn(const std::string & name, columnType columnType)
{

	if(getColumnIndex(name) >= 0)
		return nullptr;

	const bool announce = !_modelAnnouncementDeferred.load(std::memory_order_relaxed);
	if(announce)
		beginInsertColumns(QModelIndex(), columnCount(), columnCount());
	else
		_modelAnnouncementDirty.store(true, std::memory_order_relaxed);
	
	Column * col = new Column(this, db().columnInsert(_dataSetId, -1, name));
	col->setName(name);
	col->setDefaultValues(columnType, false);
	_columns.push_back(col);
	if(announce)
		endInsertColumns();

	incRevision();
	
	refresh();
	if(!_synchingDataNow)
		emit manualEditMade();

	return col;
}


size_t DataSet::getMaximumColumnWidthInCharacters(size_t columnIndex) const
{
	if(columnIndex >= columnCount())
		return 0;

	return _columns[columnIndex]->getMaximumWidthInCharactersIncludingShadow();
}

stringvec DataSet::getColumnNames()
{
	stringvec names;

	for(Column * col : _columns)
		names.push_back(col->name());

	return names;
}


std::map<std::string,columnType> DataSet::getColumnTypesMap()
{
	std::map<std::string,columnType> theMap;

	for(const Column * col : columns())
		theMap[col->name()] = col->type();

	return theMap;
}

ColumnEncoder * DataSet::shownEncoder()
{
	Filter * f = shownFilter();
	return f ? f->columnEncoder() : nullptr;
}

void DataSet::setDataFileAndTimeStamp(const std::string &dataFilePath, long timestamp)
{
	bool isChange		= _dataFilePath	!= dataFilePath || _dataFileTimestamp	!= timestamp;
	_dataFileTimestamp	= timestamp;		
	_dataFilePath		= dataFilePath;
	if(isChange) dbUpdate(); 
	
	if(isChange)
	{
		emit dataFileChanged();
		emit dataTimestampChanged();
	}
}

void DataSet::setDataFile(const std::string &dataFilePath)	
{ 
	bool isChange	= _dataFilePath	!= dataFilePath;
	_dataFilePath	= dataFilePath;
	if(isChange) dbUpdate(); 
	
	if(isChange)
		emit dataFileChanged();
}

void DataSet::setDataTimestamp(long timestamp)						
{ 
	bool isChange		= _dataFileTimestamp	!= timestamp;
	_dataFileTimestamp	= timestamp;		
	if(isChange) dbUpdate(); 
	
	if(isChange)
		emit dataTimestampChanged();
}

void DataSet::setDatabaseJson(const Json::Value & databaseJson)
{ 

	bool isChange	= _database	!= databaseJson;
	_database	= databaseJson;
	if(isChange) dbUpdate(); 
	
	if(isChange)
		emit databaseJsonChanged(); 
}

void DataSet::setManualEdits(bool manualEdits)
{
	if(_manualEdits == manualEdits)
		return;

	_manualEdits = manualEdits;

	//Changing the data by hand means the data file no longer describes this dataset, so stop synching
	//with it: otherwise the next change of that file silently reverts those edits. Remembering whether
	//the synching was on at all is what lets undoing the edits (handleUndoCleanChanged) turn it back
	//on, and only then.
	if(_manualEdits)
	{
		_synchTurnedOffByManualEdits = _dataFileSynch;
		setDataFileSynch(false);
	}

	emit manualEditsChanged();
}

void DataSet::setDataFileSynch(bool synchronizing)					
{ 
	bool isChange	= _dataFileSynch	!= synchronizing;
	_dataFileSynch	= synchronizing;	
	if(isChange) dbUpdate(); 
	
	//Synching on means the data matches the data file as it is right now, so whatever hand-made edits
	//switched it off before are water under the bridge. Marking that spot in the undo stack lets undoing
	//edits back to it tell that the data matches the file again (see handleUndoCleanChanged).
	if(synchronizing)
	{
		_synchTurnedOffByManualEdits = false;

		//Clear the flag here and not just in DataSetPackage::setSynchingExternally: the synching can also
		//come back on straight through the syncer (FileMenu::setCurrentDataFile when a generated data
		//file lands). A stale true would make the *next* setManualEdits(true) return early, leaving the
		//synching on while the data diverges from the file again.
		setManualEdits(false);

		if(_undoStack)
			_undoStack->setClean();
	}

	if(isChange)
		emit dataFileSynchChanged();
}

void DataSet::handleUndoCleanChanged(bool clean)
{
	//Undone back to the point where the data still matched the data file (see setDataFileSynch), so
	//the edits that switched the synching off are gone and it can go back on. Only when those edits
	//were what switched it off, of course.
	if(!clean || !_manualEdits || !_synchTurnedOffByManualEdits || !_syncer)
		return;

	//startFileSyncing() re-arms the watcher and flips dataFileSynch back on, which clears the
	//manual-edits bookkeeping and announces itself (via Workspace's shown-dataset relays). It is a
	//no-op when the file is gone, which leaves everything as it was.
	_syncer->startFileSyncing(tq(_dataFilePath));
}

void DataSet::dbCreate()
{
	JASPTIMER_SCOPE(DataSet::dbCreate);
	
	assert(!_defaultFilter && _dataSetId == -1);
	
	db().transactionWriteBegin();

	//The variables are probably empty though:
	_dataSetId		= db().dataSetInsert(_dataFilePath, _dataFileTimestamp, _description, _database.toStyledString(), _emptyValues->toJson().toStyledString(), _dataFileSynch, _csvDelimiter, _importLocale);
	_defaultFilter	= new Filter(this);
	
	_defaultFilter->dbCreate();
	_columns.clear();

	db().transactionWriteEnd();

	_rowCount		= 0;

	//Mint the (still empty) column names through the canonical; the default filter's view - whose
	//block is rewritten as a consequence - got its final id from dbCreate above, so the funnel is
	//live from here on.
	_encoder->setCurrentNames(getColumnTypesMap());
}

void DataSet::dbUpdate()
{
	assert(_dataSetId > 0);
	db().dataSetUpdate(_dataSetId, _title, _dataFilePath, _dataFileTimestamp, _description, _database.toStyledString(), _emptyValues->toJson().toStyledString(), _dataFileSynch, _csvDelimiter, _importLocale);
	incRevision();
}

void DataSet::dbLoad(int id, std::function<void(float)> progressCallback, Version doUpgradeFrom)
{
	JASPTIMER_SCOPE(DataSet::dbLoad);

	assert(_dataSetId == -1 || _dataSetId == id || (_dataSetId != -1 && id == -1));

	if(id != -1 && !db().dataSetExists(id))
	{
		Log::log() << "No DataSet with id " << id << "!" << std::endl;
		return;
	}
		
	if(id != -1)
		_dataSetId	= id;

	assert(_dataSetId > 0);

	std::string emptyVals, databaseJson;

	db().dataSetLoad(_dataSetId, _title, _dataFilePath, _dataFileTimestamp, _description, databaseJson, emptyVals, _revision, _dataFileSynch, _csvDelimiter, _importLocale);

	db().dataSetGetComputedInfo(_dataSetId, _invalidated, _dataSetType, _rCode, _error, _defaultInputFilterId, _constructorJson);

	//databaseJson was written by JASP itself, but if it ever fails to parse we must not
	//silently store null: the dataset would lose its database connection info.
	if(!Json::Reader().parse(databaseJson, _database))
		Log::log() << "DataSet " << _dataSetId << ": databaseJson from the store could not be parsed; the dataset keeps no database connection info." << std::endl;

	progressCallback(0.1);

	if(!_defaultFilter)
		_defaultFilter = new Filter(this);
	_defaultFilter->dbLoad();
	
	progressCallback(0.2);

	int colCount	= db().dataSetColCount(_dataSetId);
	_rowCount		= db().dataSetRowCount(_dataSetId);
	//Log::log() << "colCount: " << colCount << ", " << "rowCount: " << rowCount() << std::endl;

	float colProgressMult = 1.0 / colCount;
	
	bool	do019Fix	= doUpgradeFrom != Version() && doUpgradeFrom < "0.19",
			do0961Fix	= doUpgradeFrom != Version() && doUpgradeFrom < "0.96.1";

	//Ideally we have the emptyvalues before loading the columns, so we get the right labels in the labeleditor, butr for older than 0.19 stuff is complicated so we do that later.
	Json::Value emptyValsJson;
	Json::Reader().parse(emptyVals,		emptyValsJson);

	if(!do019Fix && !do0961Fix)
	{
		_emptyValues->fromJson(emptyValsJson);

		for(size_t i=0; i<colCount; i++)
		{
			if(_columns.size() == i)
				_columns.push_back(new Column(this));
	
			_columns[i]->dbLoadIndex(i, false);
			
			progressCallback(0.2 + (i * colProgressMult * 0.3)); //should end at 0.5
		}
	
		for(size_t i=colCount; i<_columns.size(); i++)
			delete _columns[i];
	
		_columns.resize(colCount);
			
		db().dataSetBatchedValuesLoad(this, [&](float p){ progressCallback(0.50 + (p * 0.25)); });
		db().dataSetBatchedLabelsLoad(this, [&](float p){ progressCallback(0.75 + (p * 0.25)); });
	}
	else
	{
		if(do019Fix)	upgradeEmptyValsFrom018To019(emptyValsJson);
		else			_emptyValues->fromJson(emptyValsJson);
			
		for(size_t i=0; i<colCount; i++)
		{
			if(_columns.size() == i)
				_columns.push_back(new Column(this));
	
			_columns[i]->dbLoadOldIndex(i);
			
			progressCallback(0.2 + (i * colProgressMult * 0.6));
		}
		
		//Now we will recreate the dataset, but because Audit can make special Filters we need to handle that here now, otherwise they dissappear		
		intset allFilters = db().dataSetGetFilters(_dataSetId);
		Filters	loadedFilters;
		
		for(int id : allFilters)
		{
			const std::string & fName = db().filterGetName(id);
			
			if(fName != DEFAULT_FILTER_NAME)
				loadedFilters.push_back(new Filter(this, fName, false)); //registers itself into _filters
		}
		
		db().dataSetCreateTable(this);
		db().dataSetBatchedValuesUpdate(this, _columns, [&](float p){ progressCallback(0.8 + (p * 0.2)); });
		
		//Persist the (recreated) filter data; the Filter objects stay owned by this DataSet.
		for(Filter * f : loadedFilters)
			f->dbUpdate(true);
	}

	//Remint the canonical with the loaded columns: every live filter view's block
	//in the global decode table is rewritten as an automatic consequence, and the views attached
	//just below (loadStoredFilter -> Filter::dbLoad) mint their blocks from this state.
	_encoder->setCurrentNames(getColumnTypesMap());

	//Eagerly materialise every stored filter (the upgrade branch above already did). Multi-dataset
	//aware selections list LIVE filters only (Workspace::_filterDropDownList, RPC dataset_info),
	//so a named filter that exists only as a db row is unselectable after a reopen - and a saved
	//selection option naming it gets coerced away by ComboBoxBase::bindTo before it ever reaches
	//the host. loadStoredFilter attaches to the existing row
	//so the db row id - the invariant saved provenance refers to - is preserved, is a no-op for
	//filters that are already live (default included), and runs after the canonical remint above
	//so the freshly attached views mint their blocks from the loaded names.
	for(const int filterRowId : db().dataSetGetFilters(_dataSetId))
		loadStoredFilter(db().filterGetName(filterRowId));
}


void DataSet::announceCellsChanged(const QModelIndex & topLeft, const QModelIndex & bottomRight)
{
	emit dataChanged(topLeft, bottomRight,
					{	Qt::DisplayRole,
						int(dataPkgRoles::value),
						int(dataPkgRoles::label),
						int(dataPkgRoles::shadowDisplay),
						int(dataPkgRoles::noSepaDisplay) });
}

void DataSet::upgradeEmptyValsFrom018To019(const Json::Value & emptyVals)
{
	//So, 0.18.0, 0.18.1, 0.18.2 jaspfiles cant be loaded in 0.18.3
	//also, those versions were pretty buggy, so here we will just try to handle the case of 0.18.3
	//above we made sure _ints and _dbls are synched again.
	//now we will extract the missing data map and turn it into emptyvalues and proper values
	
	// The emptyValues json contains
	const Json::Value	& emptyValuesPerColumn = emptyVals["emptyValuesPerColumn"], // object, names=columnnames: array of empty value strings
						& missingDataPerColumn = emptyVals["missingDataPerColumn"], // object, names=columnnames: object { "row#": "original display" }
						& workspaceEmptyValues = emptyVals["workspaceEmptyValues"]; // array of empty value strings
	
	Log::log() << "Upgrading empty values from 0.18 to higher looked at jsons:\nemptyValuesPerColumn: " << emptyValuesPerColumn.toStyledString() << "\nmissingDataPerColumn: " << missingDataPerColumn.toStyledString() << "\nworkspaceEmptyValues: " << workspaceEmptyValues.toStyledString() << std::endl;
	
	stringset workspaceEmpty = JsonUtilities::jsonStringArrayToSet(workspaceEmptyValues);
	
	for(Column * column : _columns)
	{
		if(column->type() == columnType::nominalText)
			column->setType(columnType::nominal);
		
		const Json::Value	& missingData = !missingDataPerColumn.isMember(column->name()) ? Json::nullValue : missingDataPerColumn[column->name()],
							& emptyValues = !emptyValuesPerColumn.isMember(column->name()) ? Json::nullValue : emptyValuesPerColumn[column->name()];
		
		stringset emptyValSet;
		
		if(emptyValues.isArray())
			for(const Json::Value & val : emptyValues)
				emptyValSet.insert(val.asString());
		
		if(missingData.isObject())
		{
			stringset localEmpties = column->mergeOldMissingDataMap(missingData);
			emptyValSet.insert(localEmpties.begin(), localEmpties.end());
		}
		
		//If the column and workspace sets are not the same size, and there are actually values here that are not a subset of the workspace values then that means we really do have emptyvalues for this column
		if(emptyValSet != workspaceEmpty && emptyValSet.size() && !std::includes(workspaceEmpty.begin(), workspaceEmpty.end(), emptyValSet.begin(), emptyValSet.end()))
		{
			column->setHasCustomEmptyValues(true		);
			column->setCustomEmptyValues(	emptyValSet	);
			
			Log::log() << "Based on this the new column emtpy values for " << column->name() << " are:\n" << column->emptyValues()->toJson().toStyledString() << std::endl;
		}
	}
	
	
	
	_emptyValues->setEmptyValues(workspaceEmpty);
	
	
	Log::log() << "Based on this the new workspace emtpy values are:\n" << _emptyValues->toJson().toStyledString() << std::endl;
	
	dbUpdate();
}

void DataSet::batchColumnHadChange(Column *col)
{
	QMutexLocker lock(&_batchChangedMutex);
	_changedDuringBatch.insert(col);
}

void DataSet::setColumnCount(size_t colCount)
{
	db().transactionWriteBegin();

	int curCount = _columns.size();
	
	bool alterTableAfterwards = curCount == 0 && colCount > 0;

	if(colCount > curCount)
		insertColumns(curCount, colCount-curCount, !alterTableAfterwards);

	else if(colCount < curCount)
		//size_t loop guard: with colCount == 0 the old `i >= colCount` wrapped at i==0
		//(SIZE_MAX) and removed a wild column - a deterministic crash on an R-delivered
		//empty data.frame reusing a populated dataset.
		for(size_t i = curCount; i-- > colCount;)
			removeColumn(i);
	

	incRevision();

	db().transactionWriteEnd();
	
	if(alterTableAfterwards)
		db().dataSetCreateTable(this);
}

void DataSet::setRowCount(size_t rowCount, bool alsoLoadData)
{
	_rowCount = rowCount; //Make sure we do set the rowCount variable here so the batch can easily see how big it ought to be in DatabaseInterface::dataSetBatchedValuesUpdate

	if(!writeBatchedToDB() && alsoLoadData)
	{
		db().dataSetSetRowCount(_dataSetId, rowCount);
		dbLoad(); //Make sure columns have the right data in them
	}
	else
	{
		//We are doing things batched, so its possible that a function like DatabaseInterface::dataSetBatchedValuesUpdate tries to fill up the columns.
		//It also might use the size of the vectors to know what to delete. So lets just resize those vectors a bit
		for(Column * col : _columns)
			col->setRowCount(_rowCount);
	}

	_defaultFilter->reset();
	
	refresh();
}

void DataSet::incRevision()
{
	assert(_dataSetId != -1);

	if(!writeBatchedToDB())
	{
		_revision = db().dataSetIncRevision(_dataSetId);
		checkForChanges();
	}
}

bool DataSet::checkForUpdates(std::function<void(float)> progressCallback)
{
	JASPTIMER_SCOPE(DataSet::checkForUpdates);

	if(_dataSetId == -1)
		return false;
	
	stringset prevCols;
	for(Column * col : _columns)
		prevCols.insert(col->name());
	
	size_t		rowCountPrev = rowCount();
	stringvec	colsChanged, 
				colsRemoved;
	bool		newColumns,
				rowCountChanged;
	
		
	if(_revision < db().dataSetGetRevision(_dataSetId))
	{
		dbLoad(-1, progressCallback);

		//A nameless column is a transient state (columns are inserted before they are named, by
		//the importer and by manual column insertion): reporting one as changed or removed makes
		//Filter::datasetChanged rewrite filter code around an empty name.
		prevCols.erase("");
		newColumns		= prevCols.size() < _columns.size();
		rowCountChanged = rowCountPrev != rowCount();


		colsChanged.clear();
		for(Column * col : _columns)
		{
			prevCols.erase(col->name());

			if(!col->name().empty())
				colsChanged.push_back(col->name());
		}

		colsRemoved = stringvec(prevCols.begin(), prevCols.end());
		
		emit datasetChanged(_dataSetId, tq(colsChanged), tq(colsRemoved), {}, rowCountChanged, newColumns);
		
		refresh();
		
		return true;
	}
	else
	{
		bool somethingChanged = _defaultFilter->checkForUpdates();
		
		stringset	dbFilterNames = db().dataSetFilterNames(_dataSetId);
		FilterSet	destroyUs;
		Filters		keepUs;
		
		for(Filter * f : _filters)
			if(!dbFilterNames.count(f->name()))
				destroyUs.insert(f);
			else
			{
				keepUs.push_back(f);
				
				if(f != _defaultFilter && f->checkForUpdates())
					somethingChanged = true;
			}
		
		for(const std::string & fName : dbFilterNames)
			if(!filter(fName))
			{
				Filter * missingFilter = new Filter(this, fName, false);
				
				keepUs.push_back(missingFilter);
				somethingChanged = true;
			}

		for(Column * col : _columns)
			if(col->checkForUpdates())
			{
				somethingChanged = true;

				if(!col->name().empty()) //a nameless column is transient (inserted before it is named), never a change to report
					colsChanged.push_back(col->name());
			}
		
		colsRemoved		. clear();
		newColumns		= false;
		rowCountChanged = rowCountPrev != rowCount();
		
		if(destroyUs.size() > 0)
		{
			somethingChanged = true;

			Filter * newShownFilter = nullptr;

			//If the shown filter is among the pruned (its DB row vanished), pick a surviving replacement
			//BEFORE deleting, mirroring deleteShownFilter(), so we never leave a dangling _shownFilter.
			if(_shownFilter && _shownFilter != _defaultFilter && destroyUs.count(_shownFilter))
			{
				size_t indexWas = 0;
				for(size_t i=0; i<_filters.size(); i++)
					if(_filters[i] == _shownFilter)
					{
						indexWas = i;
						break;
					}

				newShownFilter = keepUs.empty() ? _defaultFilter : keepUs[std::min(indexWas, keepUs.size() - 1)];
			}

			//Before the pruned filters leave the workspace: unstick their consumers (their
			//dispatch gate held back on them), exactly like removeFilter does.
			if(_workspace)
				for(Filter * f : destroyUs)
					_workspace->onFilterRemoved(f);

			_filters = keepUs;

			if(newShownFilter)
			{
				_shownFilter = newShownFilter;
				emit shownFilterChanged(this);
			}

			for(Filter * f : destroyUs)
			{
				emit filterRemoved(f);
				delete f;
			}
		}
		
		if(somethingChanged || colsChanged.size() || colsRemoved.size() || rowCountChanged || newColumns)
		{
			emit datasetChanged(_dataSetId, tq(colsChanged), tq(colsRemoved), {}, rowCountChanged, newColumns);
		
			refresh();
		}

		return somethingChanged || rowCountChanged;
	}
}

void DataSet::runComputedColumn(QString columnName, QString code, columnType columnType)
{
	emit _workspace->runComputedColumn(id(), columnName, code, columnType);
}

void DataSet::runComputedDataset(QString code, int defaultInputFilterId)
{
	emit _workspace->runComputedDataSet(id(), code, defaultInputFilterId);
}

std::string DataSet::rCodeStripped() const
{
	return stringUtils::stripRComments(_rCode);
}

Filter * DataSet::defaultInputFilter() const
{
	return _workspace ? _workspace->filterById(_defaultInputFilterId) : nullptr;
}

DataSet * DataSet::defaultInputDataSet() const
{
	Filter * input = defaultInputFilter();
	return input ? input->data() : nullptr;
}

std::set<int> DataSet::allInputFilterIds() const
{
	std::set<int> ids;

	if(_defaultInputFilterId >= 0)
		ids.insert(_defaultInputFilterId);

	//The live list: every qualified reference in this dataset's code is an input too. The same
	//scan the engine-request builders do (Workspace::referencedFilterIdsInCode), so the loop
	//walkers and the engine can never disagree about what this dataset reads.
	if(_workspace)
		for(const int filterId : _workspace->referencedFilterIdsInCode(_rCode, _defaultInputFilterId))
			ids.insert(filterId);

	return ids;
}

bool DataSet::dependsOnDataSet(DataSet * other) const
{
	if(!other || !_workspace)
		return false;

	for(const int filterId : allInputFilterIds())
	{
		Filter * filter = _workspace->filterById(filterId);
		if(filter && filter->data() == other)
			return true;
	}

	return false;
}

bool DataSet::iShouldBeSentAgain(int ignoreFilterId)
{
	if(!invalidated())
		return false;

	//Wait for any input dataset (the persisted input selection or a code-referenced one) that is
	//itself a computed dataset still waiting for its own (re)compute. In a cycle every
	//participant waits for every other: the loop message from refreshComputedDataSetLoopWarnings
	//tells the user to break the circle.
	for(DataSet * input : _workspace->computedDataSetInputDataSets(this))
		if(input->isComputed() && input->invalidated())
			return false;

	//Same gate for the filters this dataset reads (its input filter, or a filter referenced
	//through qualified chains in its code): a compute against a pending mask would bake the
	//stale mask into the dataset. The filter's reply re-dispatches the gated dataset
	//(Workspace::propagateFilterValidation), exactly like a pending input dataset does.
	//`ignoreFilterId` is a filter being removed right now: it stops counting as pending.
	if(_workspace)
		for(const int filterId : allInputFilterIds())
			if(filterId != ignoreFilterId)
				if(Filter * input = _workspace->filterByIdLive(filterId))
					if(input->invalidated())
						return false;

	return true;
}

void DataSet::dbUpdateComputedDatasetStuff()
{
	std::string oldError = _error;

	db().dataSetSetComputedInfo(_dataSetId, _invalidated, _dataSetType, _rCode, _error, _defaultInputFilterId, _constructorJson);
	incRevision();

	if(oldError != _error)
		emit errorChanged();
}

bool DataSet::setRCode(const std::string & rCode)
{
	if(_rCode == rCode)
		return false;

	_rCode		= rCode;
	invalidate();
	dbUpdateComputedDatasetStuff();
	emit rCodeChanged();
	checkForDependentDatasetsToBeSent(true);

	return true;
}

void DataSet::setDataSetType(computedDataSetType dataSetType)
{
	if(dataSetType == _dataSetType)
		return;

	_dataSetType = dataSetType;

	dbUpdateComputedDatasetStuff();
	emit dataSetTypeChanged();
}

bool DataSet::setConstructorJson(const std::string & constructorJson)
{
	if(_constructorJson == constructorJson)
		return false;

	_constructorJson = constructorJson;

	//Persist (alongside the rest of the computed-dataset state) but do NOT invalidate:
	//the rCode set that accompanies a constructor apply triggers the run.
	dbUpdateComputedDatasetStuff();
	emit constructorJsonChanged();

	return true;
}

void DataSet::setInvalidated(bool invalidated)
{
	if(_invalidated == invalidated)
		return;

	_invalidated = invalidated;
	db().dataSetSetComputedInfo(_dataSetId, _invalidated, _dataSetType, _rCode, _error, _defaultInputFilterId, _constructorJson);
	incRevision();
	emit invalidatedChanged();
}

bool DataSet::setError(const std::string & error)
{
	if(error == _error)
		return false;

	_error = error;
	dbUpdateComputedDatasetStuff();

	//dbUpdateComputedDatasetStuff() snapshots oldError *after* we already changed _error, so it can't
	//detect this change itself: emit explicitly (mirrors Column::setError) so QML's `error` binding
	//gets notified that a computed dataset failed.
	emit errorChanged();

	return true;
}

bool DataSet::setDefaultInputFilterId(int defaultInputFilterId)
{
	if(defaultInputFilterId == _defaultInputFilterId)
		return true;

	//No loop refusal here anymore: loops among computed datasets are a warning (same philosophy
	//as computed columns), detected by refreshComputedDataSetLoopWarnings and surfaced in the
	//DataSetWindow. The user picks their inputs; the sweep tells them when it cannot settle.

	_defaultInputFilterId = defaultInputFilterId;
	invalidate();

	//Clear any previously surfaced loop error: picking a (new) input must not leave an earlier
	//loop message persisting - the sweep re-detects when the new graph still has a cycle.
	dbUpdateComputedDatasetStuff();
	if(!_error.empty())
		setError("");

	emit defaultInputFilterChanged();

	//Changing only the *input* must still trigger a recompute (setRCode no-ops when the code text is
	//unchanged, so input-only edits used to leave the computed dataset stuck invalidated).
	checkForDependentDatasetsToBeSent(true);

	return true;
}

bool DataSet::tryAndRunComputedDataset()
{
	const std::string code = rCodeStripped();

	if(code.empty())
		return false;

	runComputedDataset(tq(code), _defaultInputFilterId);

	return true;
}

void DataSet::checkForDependentDatasetsToBeSent(bool refreshMe)
{
	//Invalidate this (if refreshMe) and every computed dataset that reads from this one - via its
	//persisted input selection or via qualified references in its code.
	for(DataSet * ds : _workspace->dataSets())
		if(ds->isComputed() && ((ds == this && refreshMe) || ds->dependsOnDataSet(this)))
			ds->invalidate();

	//Loop guard: when the computed-dataset graph contains a cycle the participants cannot make
	//progress (each waits for the others, see iShouldBeSentAgain). Mark them with the loop
	//message (visible in the DataSetWindow) but DO let the dispatch below run: loops are a
	//warning, never a refusal (same philosophy as computed columns), and an unrelated cycle must
	//not block unrelated datasets from computing.
	_workspace->refreshComputedDataSetLoopWarnings();

	//Re-dispatch only the datasets that were invalidated above (plus dependents). Crucially, this must
	//NOT re-dispatch `this` when refreshMe is false: handleDataSetChanged() (which runs on any data
	//reload, including the reload right after a successful compute) calls this with refreshMe=false and
	//`this` still invalidated at that moment; re-dispatching it there would recompute it forever.
	for(DataSet * ds : _workspace->dataSets())
		if(ds->isComputed() && ((ds == this && refreshMe) || ds->dependsOnDataSet(this)))
			if(ds->iShouldBeSentAgain())
				ds->tryAndRunComputedDataset();
}

Columns DataSet::computedColumns() const
{
	Columns computedColumns;

	for(Column * column : _columns)
		if(column->isComputed())
			computedColumns.push_back(column);

	return computedColumns;
}

void DataSet::loadOldComputedColumnsJson(const Json::Value &json)
{
	if (!json.isArray()) return;

	for(const Json::Value & colJson : json)
	{
		if (!colJson.isObject() || colJson["error"].asString().rfind("The engine crashed", 0) == 0) continue;

		const std::string name = colJson["name"].asString();

		Column * col = column(name);

		if(!col && !name.empty())
			col = createColumn(name);

		if(!col)
			continue;

		col->loadComputedColumnJsonBackwardsCompatibly(colJson);
	}

	for(Column * col : computedColumns())
		col->findDependencies();
}

void DataSet::setEmptyValuesJsonOldStuff(const Json::Value &emptyValues)
{
	// For backward compatibility we take the default ones if the workspaceEmptyValues are not specified
	Json::Value updatedEmptyValues = emptyValues;
	Json::Value emptyValuesJson(Json::arrayValue);
	for (const std::string& val : _defaultEmptyvalues)
		emptyValuesJson.append(val);
	updatedEmptyValues["workspaceEmptyValues"] = emptyValuesJson;
	_emptyValues->fromJson(updatedEmptyValues);
}

void DataSet::setEmptyValuesJson(const Json::Value &emptyValues, bool updateDB)
{
	try
	{
		if (emptyValues.isMember("workspaceEmptyValues"))
			setEmptyValuesJsonOldStuff(emptyValues);
		else
			_emptyValues->fromJson(emptyValues);
	}
	catch(std::exception & e)
	{
		Log::log() << "DataSet::setEmptyValuesJson got exception: " << e.what() << std::endl;
	}

	if (updateDB)
		dbUpdate();
}

void DataSet::setEmptyValuesFromStrings(const stringset &values)
{
	_emptyValues->setEmptyValues(values);
	for(Column * column : _columns)
		column->nonFilteredCountersReset();
	dbUpdate();
}

void DataSet::setDescription(const std::string &desc)
{
	bool isChange	= _description != desc;
	_description	= desc;
	dbUpdate();
	
	if(isChange)
		emit descriptionChanged();
}

void DataSet::refresh(bool doColumnsToo)
{
	//Inside a batch that deferred model announcements (an import/sync): skip the reset AND
	//the change-emissions below - the batch end emits one reset covering the whole burst,
	//and per-column description/dataFile announcements mid-import are noise anyway.
	if(_modelAnnouncementDeferred.load(std::memory_order_relaxed))
	{
		_modelAnnouncementDirty.store(true, std::memory_order_relaxed);
		return;
	}

	beginResetModel();
	
	
	if(doColumnsToo)
		for(Column * c : _columns)
			c->refresh(false);
	
	endResetModel(); 

	//Emit these after the reset completes: they connect into models that may re-query this DataSet,
	//which must not happen while a reset is still in progress.
	emit descriptionChanged();
	emit dataFileChanged();
	emit databaseJsonChanged();
	emit dataFileSynchChanged();
	emit dataTimestampChanged();
	emit columnsLabelFilteredCountChanged();
	emit shownFilterChanged(this);
	emit shownColumnChanged();
	emit titleChanged();
}

void DataSet::runFilters(const QString & editedColumn)
{
	//All filters are treated uniformly: Filter::columnUsed() knows about the R filter
	//code, the drag&drop json and (for the default filter) active label filters, so it
	//is the single source of truth for whether an edit can change a filter's result.
	//When we do not know which column was edited, every filter re-runs.
	for(Filter * f : _filters)
		if(editedColumn.isEmpty() || f->columnUsed(editedColumn))
			f->setInvalidated(true);
}

DatabaseInterface &DataSet::db()	
{ 
	return *DatabaseInterface::singleton(); 
}

const DatabaseInterface &DataSet::db() const
{ 
	return *DatabaseInterface::singleton(); 
}

stringset DataSet::findUsedColumnNames(std::string searchThis)
{
	stringset columnsFound, columnsWithTypeFound;

	//Text scanning encodes through the shown filter's VIEW (the canonical itself never mints
	//full strings); which view it is cannot matter for the result set because the
	//encode->decode roundtrip below drops the namespace again.
	ColumnEncoder * view = shownEncoder();

	if(!view)
		return columnsFound;

	view->encodeRScript(searchThis, &columnsWithTypeFound);

	//The found columns now also include the type, but we dont really care about that right now.
	//Instead we'll make use of the encode->decode not being symmetrical (for the results to be less ugly) and dropping the type

	for(const std::string & colPlusType : columnsWithTypeFound)
	{
		const std::string colName = ColumnEncoder::decode(view->encode(colPlusType));

		//An empty name is a transient mint entry (columns are inserted before they are named),
		//never a column reference; letting it into the used-columns set makes a later reload
		//report "" as removed, which rewrites filter code around an empty name.
		if(!colName.empty())
			columnsFound.insert(colName);
	}

	return columnsFound;
}

Json::Value DataSet::jsonForCompare() const
{
	Json::Value json(Json::objectValue);

	//json["description"]			= _description; //Contains datetime...
	json["customEmptyValues"]	= _emptyValues->toJson();
	json["columns"]				= Json::arrayValue;

	for(Column * column : _columns)
		json["columns"].append(column->jsonForCompare());

	//std::cerr << json.toStyledString() << std::endl;

	return json;
}

int DataSet::columnsLabelFilteredCount() const
{
	int colsFiltered = 0;

	for(Column * col : columns())
		if(col->hasLabelFilter())
			colsFiltered++;

	return colsFiltered;
}

int DataSet::rowCount(const QModelIndex &) const
{
	return _rowCount;
}

int DataSet::columnCount(const QModelIndex &) const
{
	return _columns.size();
}

QVariant DataSet::data(const QModelIndex &index, int role) const
{
	if(!index.isValid())
		return QVariant();
	
	
	if(index.row() >= rowCount() || index.column() >= columnCount())
		return QVariant(); // if there is no data then it doesn't matter what role we play
	
	JASPTIMER_SCOPE(DataSet::data);
	
	Column * column = columns()[index.column()];

	switch(role)
	{
	case Qt::DisplayRole:									return tq(column->getDisplay(index.row(), true, true));
	case int(dataPkgRoles::noSepaDisplay):					return tq(column->getDisplay(index.row(), false, false));
	case int(dataPkgRoles::label):							return tq(column->getLabel(index.row(), false, true));
	case int(dataPkgRoles::value):							return tq(column->getValue(index.row()));
	case int(dataPkgRoles::name):							return tq(column->name());
	case int(dataPkgRoles::title):							return tq(column->title());
	case int(dataPkgRoles::filter):							return getRowFilter(index.row());
	case int(dataPkgRoles::columnType):						return int(column->type());
	case int(dataPkgRoles::columnCurrencySymbol):			return tq(column->type() == columnType::currency ? ColumnUtils::currencySymbolForCode(column->currencyCode()) : "");
	case int(dataPkgRoles::description):					return tq(column->description());
	case int(dataPkgRoles::inEasyFilter):					return getColumnInDragNDropShownFilter(column);
	case int(dataPkgRoles::shadowDisplay):					return tq(column->getShadow(index.row()));
	case int(dataPkgRoles::valuesDblList):					return column->getColumnValuesAsDoubleList();
	case int(dataPkgRoles::nonFilteredNumericValuesCount):	return column->nonFilteredNumericsCount();
	case int(dataPkgRoles::nonFilteredLevels):				return tq(column->nonFilteredLevels());
	case int(dataPkgRoles::computedColumnType):				return int(column->codeType());
	case int(dataPkgRoles::columnPkgIndex):					return index.column();
	case int(dataPkgRoles::lines):
	{
		bool	iAmActive		= getRowFilter(index.row()),
				belowMeIsActive = index.row() < column->rowCount() - 1	&& getRowFilter(index.row() + 1);

		return getDataSetViewLines(
			iAmActive,
			iAmActive,
			iAmActive && !belowMeIsActive,
			iAmActive //&& index.column() == columnCount() - 1 //always draw left line and right line only if last col
		);
	}
	}
	
	return QVariant();
}

bool DataSet::setData(const QModelIndex &index, const QVariant &value, int role)
{
	JASPTIMER_SCOPE(DataSet::setData);
		
	if(!index.isValid() || index.column() < 0 || index.column() >= columnCount()) 
		return false;

	Column	* column	= static_cast<Column*>(columns()[index.column()]);
	
	if(role == Qt::DisplayRole || role == Qt::EditRole || role == int(dataPkgRoles::value) || role == int(dataPkgRoles::valueLabelPair) || role == int(dataPkgRoles::valuesStrList))
	{				
		bool				isPair	= role == int(dataPkgRoles::valueLabelPair),
							isVals	= role == int(dataPkgRoles::valuesStrList);
		QVariantList		listVar	= isPair || isVals ? value.toList()	: QVariantList{ value };
		bool				aChange = false;

		//Snapshot what a *structural* edit would change, so the edit can be classified once it is in:
		//setStringValue can flip an empty column's type on its first value. A label being added (a new
		//distinct value in a labeled column) or orphan-removed below is NOT structural: no grid cell
		//other than the edited one changes display, the labels editor never lived off the DataSet reset
		//(it reads the column through ColumnModel, which does not reset on value edits either way), and
		//the variables-list previews refresh on the dataChanged/datasetChanged that go out for either path.
		const columnType	typeBefore		= column->type();
		
		if(!isVals)
		{
			const std::string	val		= fq(listVar[0].toString()),
								label	= fq(isPair ? listVar[1].toString() : "");
								aChange	= !isPair	
										? column->setStringValue(index.row(), val == EmptyValues::displayString() ? "" : val)
										: column->setValue(index.row(), val, label);
		}
		else //Its a list of values, for instance "intial values"
		{
			int r=0;
			for(const QVariant & val : listVar)
				if(column->setStringValue(index.row() + r++, fq(val.toString() == tq(EmptyValues::displayString()) ? "" : val.toString())))
					aChange = true;
		}
		
		if(aChange)
		{
			JASPTIMER_SCOPE(Column::setData reset model);

			emit manualEditMade();
			
			column->labelsRemoveOrphans();
			column->nonFilteredCountersReset();
			column->labelsHandleAutoSort();

			//A *structural* edit (type flip, or a column with an active label filter - the row mask may
			//change) keeps the full reset. Every other edit is announced as a scoped dataChanged instead:
			//the view updates the one cell in place (DataSetViewBase::modelDataChanged) and the selection
			//survives, like a spreadsheet's. This choice is invisible to the engine: it reads data through
			//the database revisions whenever a run happens, and the encoder is (re)asserted in
			//handleDataSetChanged - both run for either path, because they ride what DataSet and Column do,
			//not what the qt model signals do.
			if(column->type() != typeBefore || column->hasLabelFilter())
			{
				refresh();
				handleColumnChanged(column);
				handleLabelsReordered(column);
				
				//Probably the labelfilter thing and the constructor thing should
				if(column->hasLabelFilter())
				{
					emit labelFilterChanged();
					runFilters(tq(column->name()));
				}
			}
			else
			{
				//Only this range of cells changed: announce exactly that (through
				//announceCellsChanged, the shared display-role bundle). The row mask did not
				//change, so no filter/lines roles go out (those would needlessly push the view
				//into a full rebuild).
				const int	lastRow = std::min(int(index.row()) + int(listVar.size()) - 1, rowCount() - 1);

				announceCellsChanged(index, index.sibling(lastRow, index.column()));

				handleColumnChanged(column);
				handleLabelsReordered(column);
			}
		}
		
		return true;
	}
	else
	{
		bool aChange = false;

		switch(role)
		{
		case int(dataPkgRoles::description):
			column->setDescription(value.toString().toStdString());
			aChange = true;
			break;

		case int(dataPkgRoles::title):
			column->setTitle(value.toString().toStdString());
			aChange = true;
			break;

		case int(dataPkgRoles::columnType):
			if(columnTypeValid(value.toInt()))
			{
				columnType converted = static_cast<columnType>(value.toInt());
				if(converted != column->type())
				{
					if(column->changeType(converted) == columnTypeChangeResult::generatedFromAnalysis)
						emit showWarning(tr("Changing column type failed"), tr("The column '%1' is generated by an analysis and its type is fixed.").arg(tq(column->name())));
					else
						aChange = true;
				}
			}
			break;
		}

		if(aChange)
			emit manualEditMade();

		return true;
	}	
}

QVariant DataSet::headerData(int section, Qt::Orientation orientation, int role) const
{
	if (section < 0 || section >= (orientation == Qt::Horizontal ? columnCount() : rowCount()))
			return QVariant();
		
	JASPTIMER_SCOPE(DataSet::headerData);
	
	if(orientation == Qt::Vertical)
		switch(role)
		{
		default:
			return QVariant();

		case int(dataPkgRoles::maxRowHeaderString):
			return QString::number(rowCount()) + "XXX";

		case Qt::DisplayRole:
			return QVariant(section + 1);
			
		case int(dataPkgRoles::filter):
			//The mask can lag the row count (rows added before the filter reply lands): a
			//section beyond the stored mask counts as accepted, like everywhere else.
			return section < 0 || section >= int(shownFilter()->filtered().size()) || shownFilter()->filtered()[section];
		}
	else
	{
		Column * col = columns()[section];
				
		switch(role)
		{
		case int(dataPkgRoles::maxColString):
		{
			//calculate some kind of maximum string to give views an expectation of the width needed for a column
			bool		hasFilter	= col && (col->hasLabelFilter() || getColumnInDragNDropShownFilter(col));
			QString		dummyText	= headerData(section, orientation, int(dataPkgRoles::maxColumnHeaderString)).toString() + (col->isComputed() ? "XXX" : "") + (hasFilter ? "XXX" : ""); //Bit of padding for hamburger, filtersymbol and columnIcon
			qsizetype	colWidth	= getMaximumColumnWidthInCharacters(section);

			while(colWidth > dummyText.length())
				dummyText += "X";

			return dummyText;
		}
		case int(dataPkgRoles::maxColumnHeaderString):			return headerData(section, orientation, Qt::DisplayRole).toString() + "XXX";
		case int(dataPkgRoles::maxRowHeaderString):				return QString::number(rowCount())		+ "XXX";
		case int(dataPkgRoles::columnWidthOverride):			return		!col || col->displayWidth() <= 0	? QVariant()	: col->displayWidth();
		case Qt::TextAlignmentRole:								return QVariant(Qt::AlignCenter);
		case int(dataPkgRoles::filter):							return		!col ? false							: col->hasLabelFilter() || getColumnInDragNDropShownFilter(col);
		case Qt::DisplayRole:									[[fallthrough]];
		case int(dataPkgRoles::name):							return tq(	!col ? "?"								: col->name());
		case int(dataPkgRoles::labelsHasFilter):				return		!col ? false							: col->hasLabelFilter();
		case int(dataPkgRoles::columnIsComputed):				return		!col ? false							: col->isComputed() && col->codeType() != computedColumnType::analysisNotComputed;
		case int(dataPkgRoles::computedColumnError):			return tq(	!col ? "?"								: col->error());
		case int(dataPkgRoles::computedColumnIsInvalidated):	return		!col ? false							: col->invalidated();
		case int(dataPkgRoles::columnType):						return int(	!col ? columnType::unknown				: col->type());
		//The data-editor header shows the actual symbol as the glyph of a currency column. The role
		//must stay served as "" for every other column: the header QML's `!== ""` check also turns
		//the glyph on for an undefined QVariant, which would render an empty symbol text.
		case int(dataPkgRoles::columnCurrencySymbol):			return tq(	!col ? ""								: col->type() == columnType::currency ? ColumnUtils::currencySymbolForCode(col->currencyCode()) : "");
		case int(dataPkgRoles::computedColumnType):				return int(	!col ? computedColumnType::notComputed	: col->codeType());
		case int(dataPkgRoles::description):					return tq(	!col ? "?"								: col->description());
		case int(dataPkgRoles::title):							return tq(	!col ? "?"								: col->title());
		case int(dataPkgRoles::previewScale):
		case int(dataPkgRoles::previewOrdinal):					
		case int(dataPkgRoles::previewNominal):					
		case int(dataPkgRoles::previewCurrency):
		case int(dataPkgRoles::previewDate):
		case int(dataPkgRoles::previewDatetime):
		{
			columnType colTypeWanted = 
					role == int(dataPkgRoles::previewNominal)	? columnType::nominal
					: role == int(dataPkgRoles::previewOrdinal)	? columnType::ordinal
					: role == int(dataPkgRoles::previewCurrency)? columnType::currency
					: role == int(dataPkgRoles::previewDate)	? columnType::date
					: role == int(dataPkgRoles::previewDatetime)? columnType::datetime
					: columnType::scale;
			
			stringvec preview = !col ? stringvec() : col->previewTransform(colTypeWanted);
			
			if(preview.size() != 5)
				return QVariant();
			
			QString	levelsTotal		= tq(preview[0]),
					levelsNums		= tq(preview[1]),
					vals			= tq(preview[2]),
					empties			= tq(preview[3]),
					parseFailures	= tq(preview[4]);
			
			if(colTypeWanted == columnType::scale)
				return	tr("There are %1 total levels, of which %2 have a numeric value.\nAs a '%3' it looks like: %4\n%5")
						.arg(levelsTotal)
						.arg(levelsNums)
						.arg(QColumnUtils::getTypeFriendly(colTypeWanted))
						.arg(vals)
						.arg(
							empties == "" 
							? "" 
							: tr("Implicit missing values: %1").arg(empties)
						);
			else if(colTypeWanted == columnType::ordinal || colTypeWanted == columnType::nominal)
				return tr("There are %1 total levels.\nAs a '%2' it looks like: %3")
					.arg(levelsTotal)
					.arg(QColumnUtils::getTypeFriendly(colTypeWanted))
					.arg(vals);
			else
				//currency/date/datetime: the same shape as scale, but the tail reports what the
				//conversion to the wanted type would do (parse failures) or nothing (reinterprets).
				return	tr("There are %1 total levels, of which %2 have a numeric value.\nAs a '%3' it looks like: %4\n%5")
						.arg(levelsTotal)
						.arg(levelsNums)
						.arg(QColumnUtils::getTypeFriendly(colTypeWanted))
						.arg(vals)
						.arg(parseFailures);
		}
		}
	}
	
	return QVariant();
}

Qt::ItemFlags DataSet::flags(const QModelIndex &index) const
{
	bool	isEditable	= _workspace && _workspace->dataMode() && index.column() >= 0 && index.column() < columnCount() && !columns()[index.column()]->isComputed();

	return Qt::ItemIsSelectable | Qt::ItemIsEnabled | (isEditable ? Qt::ItemIsEditable : Qt::NoItemFlags);
}

bool DataSet::insertRows(int row, int count, const QModelIndex &)
{
	if(row > rowCount())
			row = rowCount();
	
	emit manualEditMade();
	
	beginInsertRows(QModelIndex(), row, row + count - 1);

	stringvec changed;

	beginBatchedToDB();
	for(int c=0; c<columnCount(); c++)
	{
		changed.push_back(column(c)->name());

		for(int r=row; r<row+count; r++)
			column(c)->rowInsertEmptyVal(r);
	}

	setRowCount(rowCount() + count);
	incRevision();
	endBatchedToDB();
	
	endInsertRows();

	strstrmap		changeNameColumns;
	stringvec		missingColumns;

	emit datasetChanged(_dataSetId, tq(changed), tq(missingColumns), tq(changeNameColumns), true, false);

	return true;
}

bool DataSet::removeRows(int row, int count, const QModelIndex &)
{
	//Out-of-range arguments would erase past the column vectors and announce a removal
	//range outside the model: clamp here, like RemoveColumnsCommand::redo does.
	if(row < 0 || count <= 0 || size_t(row + count) > rowCount())
		return false;

	emit manualEditMade();
	
	beginRemoveRows(QModelIndex(), row, row + count - 1);

	stringvec changed;

	beginBatchedToDB();
	
	for(Column * column : columns())
	{
		changed.push_back(column->name());
		
		for(int r=row+count; r>row; r--)
			column->rowDelete(r-1);
	}

	setRowCount(rowCount() - count);
	incRevision();
	endBatchedToDB();

	strstrmap		changeNameColumns;
	stringvec		missingColumns;

	endRemoveRows();

	emit datasetChanged(_dataSetId, tq(changed), tq(missingColumns), tq(changeNameColumns), true, false);

	return true;
}

bool DataSet::isColumnNameFree(const std::string & name) const
{
	return getColumnIndex(name) == -1;	
}

std::string DataSet::freeNewColumnName(size_t startAfterThis) const
{
	const QString nameBase = tr("Column %1");

	while(true)
	{
		const std::string & newColName = fq(nameBase.arg(++startAfterThis));
		if(isColumnNameFree(newColName))
			return newColName;
	}
}

bool DataSet::insertColumns(int column, int count, const QModelIndex &)
{
	if(column > columnCount())
			column = columnCount(); //the column will be created if necessary but only if it is in a logical place. So the end of the vector
	
	emit manualEditMade();
	
	beginInsertColumns(QModelIndex(), column, column + count - 1);
	
	stringvec changed;

	for(int c = column; c<column+count; c++)
	{
		const std::string & name = freeNewColumnName(c);
		
		DataSet::insertColumn(c);
		DataSet::column(c)->setName(name);
		DataSet::column(c)->setDefaultValues(columnType::scale);

		changed.push_back(name);
	}

	endInsertColumns();

	strstrmap		changeNameColumns;
	stringvec		missingColumns;

	emit datasetChanged(_dataSetId, tq(changed), tq(missingColumns), tq(changeNameColumns), false, true);

	// typed re-mint - the new columns carry a type (scale default above), and a
	//names-only mint here would downgrade every existing column's triple to a single slot.
	_encoder->setCurrentNames(getColumnTypesMap());

	return true;
}

bool DataSet::removeColumns(int column, int count, const QModelIndex &)
{
	if(column < 0 || count <= 0 || size_t(column + count) > columnCount())
		return false;

	emit manualEditMade();
	
	beginRemoveColumns(QModelIndex(), column, column + count - 1);

	stringvec	changed;
	strstrmap	changeNameColumns;
	stringvec	missingColumns;

	for(int c = column + count; c>column; c--)
	{
		missingColumns.push_back(columns()[c - 1]->name());
		DataSet::removeColumn(c - 1);
	}

	endRemoveColumns();

	emit datasetChanged(_dataSetId, tq(changed), tq(missingColumns), tq(changeNameColumns), false, false);

	// the SURVIVING columns keep their types - a names-only re-mint here would
	//downgrade their triples to single slots (same zoo-driven bug class as endBatchedToDB).
	_encoder->setCurrentNames(getColumnTypesMap());

	return true;
}

void DataSet::handleColumnChanged(const Column * column)
{
	//No manualEditMade here: this runs for label edits and filter resets (through Column::columnChanged)
	//as well, and those are not changes of the *data*, so they must not switch the external synching off.
	//The one caller that *is* a data change, DataSet::setData, announces the manual edit itself.
	emit datasetChanged(_dataSetId, tq(stringvec({column->name()})), {}, {}, false, false);
}

void DataSet::handleLabelsReordered(const Column *column)
{
	emit labelsReordered(tq(column->name()));
}


void DataSet::handleDataSetChanged( int						dataSetID,
									QStringList				changedColumns,
									QStringList				missingColumns,
									QMap<QString, QString>	changeNameColumns,
									bool					rowCountChanged,
									bool					hasNewColumns)
{
	assert(_dataSetId == dataSetID);

	std::string concatenatedMissings = fq(missingColumns.join(", "));

	for(Column * col : computedColumns())
	{
		if(rowCountChanged)
			col->invalidate();

		for(const QString & changed : changedColumns)
			if(col->dependsOn(fq(changed), false))
				col->invalidate();

		bool containsAChangedName = false;
		for(const auto & changedNames : changeNameColumns.keys())
			if(col->dependsOn(fq(changedNames), false))
			{
				containsAChangedName = true;
				break;
			}

		if(containsAChangedName)
		{
			auto stdChangeNameCols = fq(changeNameColumns);
			col->setRCode(ColumnEncoder::replaceColumnNamesInRScript(col->rCode(), stdChangeNameCols));
			col->setConstructorJson(JsonUtilities::replaceColumnNamesInDragNDropFilterJSON(col->constructorJson(), stdChangeNameCols));
			col->invalidate();
		}

		if(col->codeType() == computedColumnType::constructorCode)
		{
			if(col->setConstructorJson(JsonUtilities::removeColumnsFromDragNDropFilterJSON(col->constructorJson(), fq(missingColumns))))
			{
				//So some column was removed from the json

				col->setRCode("stop('Certain columns where removed from the definition of this computed column.\nColumns that could`ve been here are: " + concatenatedMissings + "')");
				col->invalidate();
			}
		}
		else if(col->codeType() == computedColumnType::rCode &&	col->setRCode(ColumnEncoder::removeColumnNamesFromRScript(col->rCode(), fq(missingColumns))))
				col->invalidate();

	}

	//Cross-dataset patching: computed datasets, filters and computed columns in OTHER datasets
	//may reference this dataset's columns - bare via their input filter (a computed dataset's
	//constructor tree), or stamped qualified refs in their constructor trees. Keep those trees
	//in sync; rCode texts are deliberately NOT text-patched (the engine fails those loudly).
	if(_workspace && (changeNameColumns.size() || missingColumns.size()))
		_workspace->patchConstructorJsonsForColumnChurn(this, fq(changeNameColumns), fq(missingColumns));

	_encoder->setCurrentNames(	getColumnTypesMap());

	for(Column * col : computedColumns())
	{
		col->findDependencies(); //columnNames might have changed right? so check it again
	

		if(col->iShouldBeSentAgain())
			col->tryAndRunComputedColumn();
	}

	//Computed datasets that read from this dataset must be recomputed too.
	if(
		changedColumns.size()		||
		missingColumns.size()		||
		changeNameColumns.size()	||
		rowCountChanged				||
		hasNewColumns
	)
	{
		checkForDependentDatasetsToBeSent();

		//Cross-dataset churn: computed columns and filters in OTHER datasets reading this
		//dataset's columns through qualified chains are stale now (a rename/removal even
		//breaks their reference, which then fails loudly on the run). A row-count change
		//touches every column, so the whole dataset counts as churned then.
		if(_workspace)
		{
			stringset churned;

			if(rowCountChanged)
			{
				for(Column * col : _columns)
					if(!col->name().empty())
						churned.insert(col->name());
			}
			else
			{
				for(const QString & changed : changedColumns)
					churned.insert(fq(changed));

				for(const QString & missing : missingColumns)
					churned.insert(fq(missing));

				for(auto it = changeNameColumns.begin(); it != changeNameColumns.end(); ++it)
					churned.insert(fq(it.key()));
			}

			_workspace->propagateColumnChurnToOtherDataSets(this, churned);
		}
	}

}





bool DataSet::getRowFilter(int row) const
{
	const Filter * filter = shownFilter();
	if(!filter)
		return true;

	const std::vector<bool> & filtered = filter->filtered();
	return filtered.empty() || (row >= 0 && static_cast<size_t>(row) < filtered.size() && filtered[row]);
}

QVariant DataSet::getDataSetViewLines(bool up, bool left, bool down, bool right)
{
	return			(left ?		1 : 0) +
					(right ?	2 : 0) +
					(up ?		4 : 0) +
					(down ?		8 : 0);
}

bool DataSet::getColumnInDragNDropShownFilter(int columnIndex) const
{
	if(columnIndex < 0 || columnIndex >= columnCount()) 
		return false;
	
	return getColumnInDragNDropShownFilter(columns()[columnIndex]);
}

bool DataSet::getColumnInDragNDropShownFilter(Column * column) const
{
	return shownFilter()->columnsUsedInConstructor().count(column->name());
}

QString DataSet::descriptionQ() const
{
	return tq(description());
}

void DataSet::setDescriptionQ(const QString & newDescription)
{
	setDescription(fq(newDescription));
}

QString DataSet::dataFileQ() const
{
	return tq(dataFilePath());
}

void DataSet::setDataFileQ(const QString &newDataFile)
{
	setDataFile(fq(newDataFile));
}

void DataSet::setTitle(const QString &title)
{
	QString uniqueTitle = _workspace ? _workspace->makeDataSetTitleUnique(title, this) : title;

	if(_title == fq(uniqueTitle))
		return;

	const std::string oldTitle = _title;
	_title = fq(uniqueTitle);

	emit titleChanged();

	if(_workspace)
	{
		emit _workspace->dataSetTitleChanged(id());

		//stamped constructor nodes carry the dataset's TITLE: rewrite them everywhere.
		_workspace->patchConstructorJsonsForDataSetRetitle(this, oldTitle);
	}

	dbUpdate();
}

bool DataSet::dataFileCanHaveLabels() const
{
	return !tq(dataFilePath()).endsWith(".csv", Qt::CaseInsensitive);
}

void DataSet::resetAllFilters()
{
	for(Column * col : columns())
		col->resetFilter();

	resetFilterCounters();

	emit allFiltersReset();
	emit columnsLabelFilteredCountChanged();
	//this is only used in conjunction with a reset so dont do: emit headerDataChanged(Qt::Horizontal, 0, columnCount());
}

void DataSet::resetFilterCounters()
{
	for(Column * col : columns())
		col->nonFilteredCountersReset();
}


bool DataSet::setColumnTypes(stringset columnIndexes, columnType newColumnType)
{
	bool somethingChanged = false;

	for(const std::string & columnIndex : columnIndexes)
	{
		Column *col = column(columnIndex);

		if (col->type() == newColumnType)
			continue;


		//the only possible "fail" is when an analysis made the column and thus decides the type
		//the user might bet
		if(col->changeType(newColumnType) == columnTypeChangeResult::generatedFromAnalysis)
		{
			emit showWarning(tr("Changing column type failed"), tr("The column '%1' is generated by an analysis and its type is fixed.").arg(tq(col->name())));
			continue;
		}

		somethingChanged = true;
	}

	if(somethingChanged)
		refresh();

	return somethingChanged;
}

void DataSet::filterByNameDone(int dataSetID, const QString &name, const QString &error)
{
	//Every DataSet is connected to the shared Workspace::filterByNameDone; only act on completions
	//that target this dataset, otherwise a same-named filter in another dataset would be reloaded.
	if(dataSetID != id())
		return;

	Filter * f = filter(fq(name));

	if(!f)
		return;

	//The reply that reaches us is guaranteed to be for the most recently dispatched request
	//(EngineRepresentation drops superseded ones), so after loading the results the filter is
	//fresh: its cached state now matches its inputs, regardless of whether the values changed.
	bool changed = f->dbLoadResultAndError();

	f->setInvalidated(false);

	if(changed)
	{
		emit f->refreshAllAnalyses(f);

		if(shownFilter() == f)
			refresh();
	}
}


void DataSet::resetVariableTypes(int thresholdScale)
{
	for (Column * col : columns())
	{
		columnType guessedType = col->resetValues(thresholdScale);

		if(guessedType != col->type() && col->changeType(guessedType) == columnTypeChangeResult::changed)
			refresh();
	}
}

void DataSet::emitColumnChanged(const QString & colName)
{
	if(_modelAnnouncementDeferred.load(std::memory_order_relaxed))
	{
		_modelAnnouncementDirty.store(true, std::memory_order_relaxed);
		return;
	}

	emit datasetChanged(_dataSetId, {colName}, {}, {}, false, false);
	
	int colIndex = columnIndex(column(fq(colName)));
	if(colIndex >= 0)
		emit headerDataChanged(Qt::Horizontal, colIndex, colIndex);
}

void DataSet::pasteSpreadsheet(size_t row, size_t col, const std::vector<std::vector<QString>> & values, const std::vector<std::vector<QString>> &  labels, const intvec & coltypes, const QStringList & colNames, const std::vector<boolvec> & selected)
{
	JASPTIMER_SCOPE(DataSet::pasteSpreadsheet);

	int		rowMax			= ( values.size() > 0 ? values[0].size() : 0), 
			colMax			= values.size();
	bool	rowCountChanged = int(row + rowMax) > rowCount()	,
			colCountChanged = int(col + colMax) > columnCount()	;
	
	auto isSelected = [&selected](int row, int col)
	{
		return selected.size() == 0 || 	selected[col][row];
	};

	beginBatchedToDB();

	size_t oldColCount = columnCount();
	
	if(colCountChanged)
		setColumnCount(std::max(size_t(columnCount()), colMax + col));
	
	if(rowCountChanged)
		setRowCount(std::max(size_t(rowCount()), rowMax + row));
	
	stringvec changed;
	strstrmap changeNameColumns;

	for(int c=0; c<colMax; c++)
	{
		Column	*	dataColumn	= column(c + col);

		//Computed columns are read-only to the user (DataSet::flags leaves out ItemIsEditable, so
		//typing and Replace respect that): paste/fill/clear funnel through here and used to
		//bypass it. Skip such columns silently, Excel-like: they belong to their compute filter.
		if(dataColumn->isComputed())
			continue;

		columnType	desiredType	= coltypes.size() > c								? columnType(coltypes[c])	: dataColumn->type();
					desiredType = desiredType == columnType::unknown				? columnType::scale			: desiredType;
		std::string colName		= (colNames.size() > c && !colNames[c].isEmpty())	? fq(colNames[c])			: dataColumn->name();
		
		// A column that only came into existence to hold the pasted data must get a default name.
		if (colName.empty() && size_t(c + col) >= oldColCount)
			colName = freeNewColumnName(c + col);
		
		dataColumn->setType(desiredType);

		bool aChange = false;
		for(int r=0; r<rowMax; r++)
			if(isSelected(r, c))
				aChange = dataColumn->setStringValue(r+row, fq(values[c][r]), labels.size() <= c || labels[c].size() <= r ? "" : fq(labels[c][r])) || aChange;
			
		aChange = aChange || colName != dataColumn->name() || desiredType != dataColumn->type();
		
		if(colName != dataColumn->name())
			changeNameColumns[dataColumn->name()] = colName;
		
		dataColumn->setName(colName);

		if(aChange)
		{
			changed.push_back(colName);
			dataColumn->nonFilteredCountersReset();
		}
	}

	endBatchedToDB();
	
	stringvec		missingColumns;

	emit datasetChanged(_dataSetId, tq(changed), tq(missingColumns), tq(changeNameColumns), rowCountChanged, colCountChanged);

	if(!changed.empty() || rowCountChanged || colCountChanged)
		emit manualEditMade(); //Otherwise the next change of the data file replaces it

	//Announce the pasted values to the views like any other edit (see DataSet::setData): a column
	//with an active label filter can have its row mask changed by the paste -> full reset + filter
	//re-run; otherwise one scoped dataChanged covers the pasted rectangle, so the view updates the
	//cells in place and the selection survives. The structural parts already announced themselves
	//on the way here: growth reset via setRowCount, new columns via setColumnCount/insertColumns,
	//and a type flip via Column::setType. Note the growth reset happens BEFORE the values are
	//written (setRowCount is called first), so the post-write announcement below is what makes the
	//new values visible at all.
	bool anyLabelFilter = false;
	for(const std::string & changedName : changed)
		if(Column * changedCol = column(changedName); changedCol && changedCol->hasLabelFilter())
			anyLabelFilter = true;

	if(anyLabelFilter)
	{
		emit labelFilterChanged();
		refresh();
		//The filters re-run through the datasetChanged emitted above: Filter::datasetChanged
		//invalidates every filter that uses ANY of the changed columns (and reacts to the row
		//count change), so a per-column runFilters here would only be narrower.
	}
	else if(rowMax > 0 && colMax > 0)
	{
		const int	lastCol	= std::min(int(col + colMax) - 1, int(columnCount()) - 1);

		//One dataChanged per changed column: a column that received LABELS must announce its whole
		//height, because a pasted label (re)defines the display of every row that shares its value -
		//not just the pasted cells. Columns that only got values announce exactly the pasted rows.
		for(int c = 0; c < colMax && int(col) + c < columnCount(); c++)
		{
			const bool	gotLabels	= labels.size() > size_t(c) && std::any_of(labels[c].begin(), labels[c].end(), [](const QString & l){ return !l.isEmpty(); });
			const int	firstRow	= gotLabels ? 0 : int(row),
						lastRow		= gotLabels ? int(rowCount()) - 1 : std::min(int(row + rowMax) - 1, int(rowCount()) - 1);

			announceCellsChanged(index(firstRow, int(col) + c), index(lastRow, int(col) + c));
		}

		//Columns that (re)named themselves during the paste must restyle the headers too (the header
		//items are styled from headerData at creation time).
		if(changeNameColumns.size() > 0)
			emit headerDataChanged(Qt::Horizontal, int(col), lastCol);
	}
}


void DataSet::columnsApply(intset columnIndexes, std::function<bool(Column * column, int col)> applyThis)
{
	QStringList changedCols;

	for(int columnIndex : columnIndexes)
	{
		Column* dataColumn = column(columnIndex);
	
		if(dataColumn && applyThis(dataColumn, columnIndex))
				changedCols << dataColumn->nameQ();
	}
	
	if(changedCols.size() > 0)
	{
		refresh();
		emit datasetChanged(_dataSetId, changedCols, {}, {}, false, false);
	}
}

void DataSet::columnsApply(intset columnIndexes, std::function<bool(Column * column)> applyThis)
{
	columnsApply(columnIndexes, [&](Column * column, int){ return applyThis(column); });
}

void DataSet::columnsApply(stringset columnNames, std::function<bool(Column * column)> applyThis)
{
	intset columnIndexes;
	
	for(auto & n : columnNames)
		columnIndexes.insert(getColumnIndex(n));
	
	columnsApply(columnIndexes, [&](Column * column, int){ return applyThis(column); });
}

void DataSet::columnsApply(stringset columnNames, std::function<bool(Column * column, int colIndex)> applyThis)
{
	intset columnIndexes;
	
	for(auto & n : columnNames)
		columnIndexes.insert(getColumnIndex(n));
	
	columnsApply(columnIndexes, applyThis);
}

void DataSet::columnsReverseValues(stringset columnIndexes)
{
	columnsApply(columnIndexes, [&](Column * column)
	{
		//Computed columns are read-only to the user (see DataSet::pasteSpreadsheet): reversing
		//their values is left to their compute filter, so skip them silently.
		if(column->isComputed())
			return false;

		if(column->valuesNumericOrdered().size() < 2)
			return false; //There is nothing to reverse

		column->valuesReverse();
		emit manualEditMade();
		return true;
	});
}

void DataSet::columnsSetAutoSortForColumns(std::map<std::string,bool> sortPerColumn)
{
	stringset cols;
	for(auto & colSort : sortPerColumn)
		cols.insert(colSort.first);
	
	columnsApply(cols, [&](Column * column, int colIdx) 
	{ 
		column->setAutoSortByValue(sortPerColumn[column->name()]);
		
		if(cols.size() == 1)
			workspace()->setShownColumn(column);
		
		return true;
	});
}

Column * DataSet::createComputedColumn(const std::string & name, columnType type, computedColumnType desiredType, int analysisId)
{
	Column	* newComputedColumn = createColumn(name, type);

	newComputedColumn->setAnalysisId(analysisId);
	newComputedColumn->setCodeType(desiredType);

	refresh();

	return newComputedColumn;
}


Column *DataSet::shownColumn() const
{
	return _shownColumn;
}

void DataSet::setShownColumn(Column *newShownColumn)
{
	if (_shownColumn == newShownColumn)
		return;
	
	_workspace->setShownDataSet(this);
	
	_shownColumn = newShownColumn;
	emit shownColumnChanged();
}


void DataSet::writeToOStream(std::ostream & out, bool includeComputed)
{
	std::vector<const Column*> cols;

	//Add a UTF-8 BOM
	out.put(0xEF);
	out.put(0xBB);
	out.put(0xBF);


	for (Column		*	column : columns())
		if(!column->isComputed() || includeComputed)
			cols.push_back(column);
	

	for (size_t i = 0; i < cols.size(); i++)
	{
		const Column *	column	= cols[i];
		std::string		name	= column->name();

		if (stringUtils::escapeValue(name))	out << '"' << name << '"';
		else								out << name;

		if (i < cols.size()-1)	out << ",";
		else					out << "\n";

	}

	size_t		rows = rowCount();
	std::string value;

	for (size_t r = 0; r < rows; r++)
		for (size_t i = 0; i < cols.size(); i++)
		{
			const Column * column = cols[i];

			value = column->getValue(r);
			
			if (value != "")
			{
				if (stringUtils::escapeValue(value))	out << '"' << value << '"';
				else									out << value;
			}

			if (i < cols.size()-1)		out << ",";
			else if (r != rows-1)		out << "\n";
		}
}
