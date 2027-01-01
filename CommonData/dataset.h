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
#ifndef DATASET_H
#define DATASET_H

#include <atomic>
#include <QMutex>
#include "databaseconnectioninfo.h"
#include "datasetbasenode.h"
#include "emptyvalues.h"
#include "column.h"
#include "filter.h"
#include "version.h"
#include "columnencoder.h"
#include "datasetsyncer.h"
#include "qutils.h"

class Workspace;
class UndoStack;

class DataSet : public DataSetBaseNode
{
	Q_OBJECT
	
	//Would be nice to have EmptyValuesQ also and make it available as a property here
	Q_PROPERTY(QString				description					READ descriptionQ				WRITE setDescriptionQ			NOTIFY descriptionChanged				)
	Q_PROPERTY(QString				dataFile					READ dataFileQ					WRITE setDataFileQ				NOTIFY dataFileChanged					)
	//Q_PROPERTY(QJsonValue			databaseJson				READ databaseJsonQ				WRITE setDatabaseJsonQ			NOTIFY databaseJsonChanged				)
	Q_PROPERTY(bool					dataFileSynch				READ dataFileSynch				WRITE setDataFileSynch			NOTIFY dataFileSynchChanged				)
	Q_PROPERTY(bool					manualEdits					READ manualEdits				WRITE setManualEdits			NOTIFY manualEditsChanged				) ///< Was the data changed by hand, so that the data file no longer describes it?
	Q_PROPERTY(long					dataFileTimestamp			READ dataFileTimestamp			WRITE setDataTimestamp			NOTIFY dataTimestampChanged				)
	Q_PROPERTY(int					columnsLabelFilteredCount	READ columnsLabelFilteredCount									NOTIFY columnsLabelFilteredCountChanged	)
	Q_PROPERTY(Filter	*			shownFilter					READ shownFilter												NOTIFY shownFilterChanged				)
	Q_PROPERTY(Column	*			shownColumn					READ shownColumn				WRITE setShownColumn			NOTIFY shownColumnChanged				)
	Q_PROPERTY(QString				name						READ name														CONSTANT								)
	Q_PROPERTY(QString				title						READ title						WRITE setTitle					NOTIFY titleChanged						)
	Q_PROPERTY(QString				rCode						READ rCodeQ						WRITE setRCodeQ					NOTIFY rCodeChanged						)
	Q_PROPERTY(computedDataSetType	dataSetType					READ dataSetType				WRITE setDataSetType			NOTIFY dataSetTypeChanged				)
	Q_PROPERTY(QString				constructorJson				READ constructorJsonQ			WRITE setConstructorJsonQ		NOTIFY constructorJsonChanged			)
	Q_PROPERTY(bool					invalidated					READ invalidated												NOTIFY invalidatedChanged				)
	Q_PROPERTY(QString				error						READ errorQ						WRITE setErrorQ					NOTIFY errorChanged						)
	Q_PROPERTY(int					defaultInputFilterId		READ defaultInputFilterId		WRITE setDefaultInputFilterId	NOTIFY defaultInputFilterChanged		)
	// Emit signals also in refresh
	
	friend Column;
	
public:
	typedef 	std::map<std::string,columnType>	colTypeMap;
	typedef		DatabaseInterface					DBIF;
	typedef		DatabaseConnectionInfo				DBCIF;
	
							DataSet(Workspace * workspace, int index = -1); ///< index==-1: create a new dataSet, >0: load that dataSet, 0: do nothing
							~DataSet();
	
			Workspace	*	workspace()			const		{ return	_workspace; }
			Filter		*	defaultFilter()		const 		{ return	_defaultFilter;	}
			Filter		*	shownFilter()		const 		{ return	!_shownFilter ? _defaultFilter : _shownFilter;	}
	const	Filters		&	filters()			const		{ return	_filters;		}
			void			deleteShownFilter();
			void			addFilter();
			void			showFilter(Filter * filter);
			Filter *		showFilter(const std::string & filterName);
			Filter *		showFilter(const QString & filterName);
			///< Attach to an existing db filter row that has no live object yet (a reopened .jasp
			///< materialises only default filters). Returns the filter, or nullptr when the row
			///< is gone or it is the default filter (which is always live).
			Filter *		loadStoredFilter(const std::string & name);
			Columns		&	columns()			const		{ return	const_cast<Columns&>(_columns);	}
    const	EmptyValues *	emptyValues()       const		{ return	_emptyValues; }
			EmptyValues *	emptyValues()					{ return	_emptyValues; }
			QString			name()				const;
			QString			title()				const;

			Column		*	column(		const std::string & name);
			Column		*	column(		const char * name) { return column(std::string(name));}
			Column		*	column(		const QString & name);
			Column		*	column(		int					columnIndex);

			Column		*	operator[](	size_t				columnIndex)	{ return column(columnIndex); }
			Column		*	operator[](	const std::string &	columnName)		{ return column(columnName); }
	
			int				id()					const { return _dataSetId;				}
			bool			dataFileSynch()			const { return _dataFileSynch;			}
			///Was *this* dataset changed by hand, so that its data file no longer describes it? Per dataset, because another one can be shown, and edited, in the meantime.
			bool			manualEdits()									const	{ return _manualEdits;							}
			///Was the synching switched off because *this* dataset was edited by hand? Only then may undoing those edits switch it back on again.
			bool			synchTurnedOffByManualEdits()					const	{ return _synchTurnedOffByManualEdits;			}
			
	const	std::string &	dataFilePath()			const { return _dataFilePath;			}
			bool			dataFileCanHaveLabels() const;
			qint64			dataFileTimestamp()		const { return _dataFileTimestamp;		}
	const	Json::Value &	databaseJson()			const { return _database;				}
			bool			writeBatchedToDB()		const { return _writeBatchedToDBDepth;		}
			bool			filterExists(const std::string & name) { return filter(name); }
			Filter *		filter(const std::string & name);
			Filter *		filter(int id);
			void			batchColumnHadChange(Column *col);
			
			int				rowCount(		const QModelIndex &parent = QModelIndex())										const	override;
			int				columnCount(	const QModelIndex &parent = QModelIndex())										const	override;
			QVariant		data(			const QModelIndex &index, int role = Qt::DisplayRole)							const	override;
			bool			setData(		const QModelIndex &index, const QVariant &value, int role)								override;
			QVariant		headerData(		int section, Qt::Orientation orientation, int role = Qt::DisplayRole )			const	override;
			Qt::ItemFlags	flags(			const QModelIndex &index)														const	override;
			
			bool			insertRows(		int row,		int count, const QModelIndex & aparent = QModelIndex())					override;
			bool			insertColumns(	int column,		int count, const QModelIndex & aparent = QModelIndex())					override;
			bool			removeRows(		int row,		int count, const QModelIndex & aparent = QModelIndex())					override;
			bool			removeColumns(	int column,		int count, const QModelIndex & aparent = QModelIndex())					override;

			int				columnsLabelFilteredCount()	const;

			void			dbCreate();
			void			dbUpdate();
			void			dbLoad(int id = -1, std::function<void(float)> progressCallback = [](float){}, Version doUpgradeFrom = Version());
			void			dbDelete();

			///< Opens a db-write batch. `deferModelAnnouncements` (the importer's load/sync):
			///  while the batch is open, refresh() skips its modelReset and the batch end emits
			///  exactly ONE covering the whole burst - an N-column import then costs one
			///  viewport rebuild instead of 2N (createColumn's own refresh() plus SortedData's
			///  forwarded reset, one pair per column). Editing batches keep the default: their
			///  resets must stay synchronous (the editing suite reads the view right after).
			void			beginBatchedToDB(bool deferModelAnnouncements = false);
			void			endBatchedToDB(std::function<void(float)> progressCallback = [](float){}, Columns columns={});
			void			endBatchedToDB(Columns columns) { endBatchedToDB([](float){}, columns); }
			///< True while a batch that deferred model announcements is open: SortedData skips
			///  forwarding the per-event resets (the batch end's single reset supersedes them).
			bool			modelAnnouncementsDeferred()	const { return _modelAnnouncementDeferred.load(std::memory_order_relaxed);	}
			void			markModelAnnouncementDirty()		  { _modelAnnouncementDirty.store(true, std::memory_order_relaxed);			}
			void			markColumnTypeChanged(const QString & columnName);
			
			void			removeColumn(	const	std::string &	name	);
			void			removeColumn(			size_t			index	);
			void			removeColumnById(		size_t			id		);
			void			insertColumns(			size_t			index,	size_t count, bool alterDataSetTable = true);
			void			insertColumn(			size_t			index,	bool alterDataSetTable = true);
			Column		*	createColumn(			const std::string &	name, columnType columnType = columnType::unknown);
			Column		*	createComputedColumn(	const std::string & name, columnType type		= columnType::unknown, computedColumnType desiredType = computedColumnType::analysis, int analysisId = -1);
			///< The canonical mint of this dataset: bookkeeping only
			///< (setCurrentNames/updateColumnTypesOnly/currentNames). It answers no full-string
			///< encode/decode - encode through a filter view (shownEncoder()/Filter::columnEncoder()),
			///< decode through the context-free global table (ColumnEncoder::decode())..
			ColumnEncoder	&	encoder()			{ return *_encoder; }
	const	ColumnEncoder	&	encoder()	const	{ return *_encoder; }
			///< Compat shim (the old "the dataset's encoder"): the VIEW of this dataset's shown
			///< filter - the namespace in which its column names are minted for the current
			///< request/UI context. nullptr only when no filter (and no default) exists yet.
			ColumnEncoder	*	shownEncoder();
			DataSetSyncer	&	syncer()			{ return *_syncer; }
	const	DataSetSyncer	&	syncer()	const	{ return *_syncer; }
			int				getColumnIndex(	const	std::string &	name	) const;
			int				columnIndex(	const	Column		*	col		) const;
			void			columnsReorder(			stringvec		order	); ///< Expects a sane order vector, with or without computed columns
			void			columnRefreshed(Column * column);
			void			columnsSetAutoSortForColumns(std::map<std::string,bool> sortPerColumn);
			void			columnsReverseValues(stringset columnIndexes);

			bool			allColumnsPassFilter()					const;
			
			std::string		freeNewColumnName(size_t startHere)																const;
			bool			isColumnNameFree(const std::string & name)														const;
			
			QString			dataFileQ()			const;
			QString			descriptionQ()		const;
			long			dataTimestamp()		const;
			bool			isDatabase()						const	{ return _database != Json::nullValue;				}
			
			Column		*	shownColumn() const;
			void			setShownColumn(Column *newShownColumn);
			
			
			void			setTitle(				const QString & title);
			void			setDataFileQ(			const QString &	newDataFile);
			void			setDescriptionQ(		const QString &	newDescription);
			//void			setDatabaseJsonQ(		const QString &	newDatabaseJson);
			void			setDataFileAndTimeStamp(const std::string &dataFilePath, long timestamp);
			
			void			resetAllFilters();
			void			resetFilterCounters();
			void			resetVariableTypes(int thresholdScale);
			

			size_t			getMaximumColumnWidthInCharacters(size_t columnIndex) const;
			stringvec		getColumnNames();
			colTypeMap		getColumnTypesMap();
			

			void			setDataFile(		const std::string & dataFilePath);
			void			setDataTimestamp(	long timestamp);
			void			setDatabaseJson(	const Json::Value & databaseJson);
			void			setDataFileSynch(	bool synchronizing);
			void			setManualEdits(		bool manualEdits);
			bool			synchingData()		const { return _synchingDataNow; }
			///While this is on the data is being replaced by the contents of the data file, so the changes that causes are not edits by the user.
			void			setSynchingData(	bool synching)	{ _synchingDataNow = synching; }
			
			void			emitColumnChanged(		const QString		& name);

			void			setDataFile( const std::string & dataFilePath, long timestamp)	{ _dataFilePath	= dataFilePath;	_dataFileTimestamp = timestamp; dbUpdate(); }
			void			setDatabaseJson(	const std::string & databaseJson)	{ Json::Reader().parse(databaseJson, _database); dbUpdate(); }
			///What the csv preview chose for dataFilePath (see CsvPreviewModel), so that synchronising it reads it the same way again:
			///its delimiter ('\0' detects it) and the BCP 47 name of the locale its numbers are written in ("" reads them like the
			///interface does). Column types need no such memory: the importer detects them from the file itself, and a column keeps
			///whatever type the user gave it.
			char			csvDelimiter()		const								{ return _csvDelimiter; }
	const	std::string	&	importLocale()		const								{ return _importLocale; }
			void			setCsvChoices(		char delimiter, const std::string & importLocale)
							{
								_csvDelimiter		= delimiter;
								_importLocale		= importLocale;
								dbUpdate();
							}

			void			setColumnCount(	size_t colCount);
			void			setRowCount(	size_t rowCount, bool alsoLoadData = true);

			void			incRevision() override;
			bool			checkForUpdates(std::function<void(float)> progressCallback = [](float){});
			void			runComputedColumn(QString columnName, QString code, enum columnType columnType);
			void			runComputedDataset(QString code, int defaultInputFilterId);

			Columns				computedColumns() const;

			//Computed-dataset state (a whole DataSet generated from R code), mirroring the per-column state.
			bool					isComputed()				const	{ return _dataSetType != computedDataSetType::notComputed;								}
			bool					isComputedRCode()			const	{ return _dataSetType == computedDataSetType::rCode;								}
			computedDataSetType		dataSetType()				const	{ return _dataSetType;														}
			bool					invalidated()				const	{ return _invalidated;														}
			void					invalidate()						{ setInvalidated(true);														}
			void					validate()							{ setInvalidated(false);													}
			std::string				rCode()						const	{ return _rCode;															}
			QString					rCodeQ()					const	{ return tq(_rCode);														}
			std::string				rCodeStripped()				const;
			QString					errorQ()					const	{ return tq(_error);														}
			std::string				error()						const	{ return _error;															}
			int						defaultInputFilterId()		const	{ return _defaultInputFilterId;											}
			Filter				*	defaultInputFilter()		const;
			DataSet				*	defaultInputDataSet()		const;
			bool					setRCode(				const std::string	& rCode);
			bool					setRCodeQ(				const QString		& rCode)	{ return setRCode(fq(rCode));						}
			void					setDataSetType(			computedDataSetType dataSetType);
			void					setInvalidated(			bool invalidated);
			bool					setError(				const std::string	& error);
			bool					setErrorQ(				const QString		& error)				{ return setError(fq(error));			}
			bool					setDefaultInputFilterId(int defaultInputFilterId);
			bool					tryAndRunComputedDataset();
			///< `ignoreFilterId`: a filter being removed right now (Workspace::onFilterRemoved)
			///  stops counting as a pending input for this one check.
			bool					iShouldBeSentAgain(int ignoreFilterId = -1);
			void					checkForDependentDatasetsToBeSent(bool refreshMe = false);
			void					dbUpdateComputedDatasetStuff();

			///< All filter ids this computed dataset reads: the persisted default input plus the
			///< qualified references in its rCode (the live list - the code is the only place
			///< those inputs are stored). Unresolvable references contribute nothing (the engine
			///  fails the run loudly for those).
			std::set<int>			allInputFilterIds()			const;
			///< True when `other`'s data feeds this computed dataset: one of its filters appears
			///  in allInputFilterIds().
			bool					dependsOnDataSet(			DataSet * other)	const;

			//The easy constructor's formula tree (JSON), mirroring Filter/Column::constructorJson.
			//Persisted alongside rCode; setting it does not invalidate (the rCode set that
			//accompanies an apply does).
			std::string				constructorJson()			const	{ return _constructorJson;												}
			QString					constructorJsonQ()			const	{ return tq(_constructorJson);											}
			bool					setConstructorJson(		const std::string	& constructorJson);
			bool					setConstructorJsonQ(	const QString		& constructorJson)	{ return setConstructorJson(fq(constructorJson));	}

			///What was filled in for its recipe but not applied yet, like constructorJson or empty if there is nothing (see Workspace::syncRecipeParams)
			const std::string	&	unappliedRecipe()			const	{ return _unappliedRecipe;												}
			void					setUnappliedRecipe(const std::string & recipe)			{ _unappliedRecipe = recipe;							}
			
			void			loadOldComputedColumnsJson(const Json::Value & json); ///< Should act the same as the old ComputedColumns::fromJson() to allow loading "older jaspfiles"
			stringset		findUsedColumnNames(std::string searchThis);

			DBIF		&	db();
	const	DBIF		&	db() const;
	
			void			setEmptyValuesJson(			const Json::Value & emptyValues, bool updateDB = true);
			
	const	std::string	&	description()																	const	{ return _description; }
	const	stringset	&	emptyValuesAsStrings()															const	{ return _emptyValues->emptyStrings();		}
			void			setEmptyValuesFromStrings(	const stringset& values);
			void			setDescription(				const std::string& desc);
			Json::Value		jsonForCompare() const;
			void			writeToOStream(std::ostream & out, bool includeComputed);

signals:
			void			manualEditMade(); 
			void			datasetChanged(				int						dataSetId,
															QStringList				changedColumns,
															QStringList				missingColumns,
															QMap<QString, QString>	changeNameColumns,
															bool					rowCountChanged,
															bool					hasNewColumns); 
			void			labelsReordered(			QString columnName);
			void			labelFilterChanged();
			
			void			allFiltersReset();
			void			showWarning(						QString title, QString msg);
			void			descriptionChanged();
			void			titleChanged();
			void			dataFileChanged();
			void			databaseJsonChanged();
			void			dataFileSynchChanged();
			void			manualEditsChanged();
			void			dataTimestampChanged();
			void			columnsLabelFilteredCountChanged();
			void			refreshAllAnalyses(Filter * f);
			void			refreshAllCompCols(Filter * f);
			void			synchingIntervalPassed();
			void			columnTypeChanged(QString name);
			void			sendFilter(int dataSetID, const QString & generatedFilter, const QString & filter);
			void			sendFilterByName(int dataSetID, const QString & name, const QString & module = "*");
			void			filtersCountChanged();
			void			shownFilterChanged(DataSet * data);
			void			filterRemoved(Filter * f);
			void			syncRequired(DataSet * dataSet, QString locator, QString extension, QString databaseJson);
			void			labelChanged(		const Column * column, QString originalLabel, QString newLabel);
			QString			askPassword(	QString title, QString message);
			bool			showYesNo(		QString title, QString message);
			void			shownColumnChanged();
			void			emptyValuesChanged();
			void			rCodeChanged();
			void			dataSetTypeChanged();
			void			constructorJsonChanged();
			void			invalidatedChanged();
			void			errorChanged();
			void			defaultInputFilterChanged();
			
public slots:
			void			refresh(bool doColumnsToo = true);
			void			runFilters(const QString & editedColumn = QString());
			void			handleColumnChanged(		const Column * column);
			void			handleLabelsReordered(		const Column * column);
			bool			setColumnTypes(stringset columnIndexes, columnType newColumnType);
			void			filterByNameDone(int dataSetID, const QString & name, const QString & error);
			

public:
			Filter		*	createFilter(const std::string & name, bool createIfMissing = true) { return new Filter(this, name, createIfMissing); }
			void			registerFilter(Filter * f);
			void			removeFilter(Filter * f);
			
private:
			void			upgradeEmptyValsFrom018To019(const Json::Value & emptyVals);
			void			setEmptyValuesJsonOldStuff(	const Json::Value & emptyValues);
			///< Announce a changed cell rectangle with exactly the roles a cell's display is built
			///  from - no filter/lines roles, those would needlessly push the view into a full
			///  rebuild. Used by every scoped edit announcement (setData, pasteSpreadsheet).
			void			announceCellsChanged(const QModelIndex & topLeft, const QModelIndex & bottomRight);
			void			columnsApply(intset		columnIndxs, std::function<bool (Column *)>			applyThis);
			void			columnsApply(stringset	columnNames, std::function<bool (Column *)>			applyThis);
			void			columnsApply(intset		columnIndxs, std::function<bool (Column *, int)>	applyThis);
			void			columnsApply(stringset	columnNames, std::function<bool (Column *, int)>	applyThis);

			
private slots:
			void			handleDataSetChanged(	int						dataSetID,
													QStringList				changedColumns,
													QStringList				missingColumns,
													QMap<QString, QString>	changeNameColumns,
													bool					rowCountChanged,
													bool					hasNewColumns);
			void			handleUndoCleanChanged(	bool clean);		///< Undone all the way back to the point where the data matched its data file? Then the synching can go back on.

public:
	static QVariant			getDataSetViewLines(bool up, bool left, bool down, bool right)									;
			
	
	UndoStack			*	undoStack()				const	{ return _undoStack; }
	QString					insertColumnSpecial(int columnIndex, const QMap<QString, QVariant> &props);
	void					pasteSpreadsheet(size_t row, size_t col, const std::vector<std::vector<QString>> & values, const std::vector<std::vector<QString>> &  labels, const intvec & coltypes = std::vector<int>(), const QStringList & colNames = {}, const std::vector<boolvec> & selected = {});
	
protected:
	bool					getRowFilter(int row)																			const;
	bool					getColumnInDragNDropShownFilter(int columnIndex)												const;
	bool					getColumnInDragNDropShownFilter(Column * column)												const;
		
private:
	Workspace			*	_workspace				= nullptr;
	Columns					_columns;
	Column				*	_shownColumn			= nullptr;
	ColumnEncoder		*	_encoder				= nullptr;
	DataSetSyncer		*	_syncer					= nullptr;
	Filter				*	_defaultFilter			= nullptr,
						*	_shownFilter			= nullptr;
	Filters					_filters;
	EmptyValues			*	_emptyValues			= nullptr;
	int						_dataSetId				= -1,
							_rowCount				= -1,
							_writeBatchedToDBDepth	= 0;
	std::atomic<bool>		_modelAnnouncementDeferred	{false},
							_modelAnnouncementDirty		{false};
	QMutex					_batchChangedMutex;
	ColumnSet				_changedDuringBatch		= {};
	QStringList				_deferredColumnTypeChanges;
	long					_dataFileTimestamp		= 0;
	std::string				_dataFilePath,
							_title;
	bool					_dataFileSynch			= false,
							_synchingDataNow		= false,
							//Neither of these is stored in the database: they describe this session's editing,
							//and the second one only means anything together with this session's undo stack.
							_manualEdits			= false,
							_synchTurnedOffByManualEdits = false;
	char					_csvDelimiter			= '\0';
	std::string				_importLocale			= "";
	Json::Value				_database				= Json::nullValue;
	static stringset		_defaultEmptyvalues;	// Default empty values if workspace do not have its own empty values (used for backward compatibility)
	std::string				_description;
	UndoStack			*	_undoStack				= nullptr;
	computedDataSetType		_dataSetType			= computedDataSetType::notComputed;
	bool					_invalidated			= false;
	int						_defaultInputFilterId	= -1;
	std::string				_rCode,
							_error,
							_constructorJson		= DEFAULT_FILTER_JSON,
							_unappliedRecipe;
};

typedef std::vector<DataSet*> DataSets;

#endif // DATASET_H
