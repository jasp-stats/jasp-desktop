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
#ifndef DATABASEINTERFACE_H
#define DATABASEINTERFACE_H

#include "columntype.h"
#include <string>
#include "utils.h"
#include <json/json.h>
#include "version.h"
#include <functional>
#include <atomic>
#include <mutex>
#include <thread>

class DataSet;
class Column;
typedef std::vector<Column*> Columns;
class DatabaseInterface;
struct sqlite3_stmt;
struct sqlite3;

class dbMalformedException : public std::runtime_error
{
public:
	dbMalformedException() : std::runtime_error("Database file is malformed!") {}
	~dbMalformedException() {}
};

/// Single point of interaction with sqlite, can later be turned into an interface for supporting other sql backends.
///
/// This class represents the abstraction layer between DataSetPackage and the SQLite backend.
/// Originally the intent was to also write it agnostic towards the actual data representation
/// (only basic datatypes for interaction), but performance considerations changed that equation:
/// to make bulk datatransfer possible DataSet and Column are used directly. This could later also
/// be done with other models of course.
///
/// The initial structure of a fresh database can be found in _dbConstructionSql and contains some
/// general tables (see also internalDbDefinition.sql):
///   Workspace  - a single row of workspace-wide state (showRSyntax ...)
///   DataSets   - one row per dataset; carries rowCount and a revision
///   Filters    - one row per filter (revision, sort spec ...)
///   Columns    - one row per column (columnType incl. currency/date/datetime, hasLabels, revision ...)
///   Labels     - one row per label of a labelled column (ordering, filterAllows, marker ...)
///
/// Whenever a dataset is created it gets its own entry in DataSets describing it, plus its own
/// storage tables (see below). Columns are added to the Columns table, filters to Filters.
///
/// Per-dataset storage is columnar (columnar block architecture):
///
///   DataSet_<id>_ColumnBlocks (columnId INTEGER NOT NULL, blockNo INTEGER NOT NULL, n INTEGER NOT NULL,
///                              dbls BLOB, ints BLOB, strs BLOB, marks BLOB,
///                              PRIMARY KEY (columnId, blockNo)) WITHOUT ROWID
///   DataSet_<id>_FilterBlocks (filterId INTEGER NOT NULL, blockNo INTEGER NOT NULL, n INTEGER NOT NULL,
///                              bits BLOB, PRIMARY KEY (filterId, blockNo)) WITHOUT ROWID
///
/// Each column (and each filter) is cut into fixed-size row blocks of BLOCK_ROWS (1024) rows, so a
/// dataset needs one row in ColumnBlocks per column per block. Block contents:
///   n     - number of live rows in this block (<= BLOCK_ROWS; only the last block is shorter)
///   dbls  - n * sizeof(double) raw IEEE-754 doubles (NaN = missing value, +/-Inf as-is). NULL when
///           the block has no numeric data at all (text-only or all-missing double column);
///           storage-v2 unit markers (Days/Seconds) are NOT encoded in the doubles.
///   ints  - n * sizeof(int) label value ids (intsIds) for labelled columns; NULL otherwise.
///   strs  - n length-prefixed UTF-8 strings: uint32 little-endian length + bytes, concatenated.
///           Present only when the column has text (nominalText, or text rows in a numeric column).
///   marks - n bytes, one ValueMarker per row (storage v2: Plain=0, Days=1, Seconds=2), parallel
///           to dbls. NULL when every row is Plain (the common case; no space cost).
///   bits  - filter values, bit-packed LSB-first, one bit per row; blocks that filter nothing
///           (all true = default) are not stored at all.
///
/// Storage is self-describing per row: the block columns separate numbers, label ids and text, so
/// unlike the old formats no quoting is needed to tell a text cell from a number or marker. Bulk
/// reads/writes touch one statement per block instead of one per row (all rows of a block are
/// read/written as contiguous little arrays), single-cell edits rewrite one block, truncating rows
/// only touches the boundary block and deleting a column only deletes its block rows. The number of
/// columns is not bounded by SQLITE_MAX_COLUMN (the old 'very wide' DataSet_<id> table hit that
/// limit at ~2000 columns).
///
/// DataSets.rowCount is authoritative for the number of live rows. Readers only consume row numbers
/// < rowCount (base = blockNo * BLOCK_ROWS, rows beyond rowCount ignored), and writers raise
/// rowCount before writing a row beyond it (see _ensureRowCountAtLeast / dataSetSetRowCount);
/// shrinking rows physically deletes/cuts blocks via _truncateBlocks.
///
/// Legacy layouts are still readable and are migrated on load; both are migration-only and are
/// removed once the data lives in the blocks, so the next save (.jasp export of this sqlite file)
/// contains only the block tables:
///   - DataSet_<id>_Values / DataSet_<id>_FilterValues: the older value-table (EAV) schema,
///     keyed by (columnId, rowNumber) / (filterId, rowNumber). _migrateToValueSchema() converts
///     the pre-value-schema wide table into it and _migrateToColumnBlocks() converts it into
///     blocks; _migrateToColumnBlocks() then DROPS both value tables (they are not kept around),
///     and new datasets do not create them at all (dataSetInsert only creates the block tables).
///   - DataSet_<id>: the pre-value-schema 'very wide' table, one column per data column plus one
///     per filter (incl. the pre-0.19 split Column_<id>_INT/_DBL layout). Read by the legacy
///     loaders (dataSetHasSplitColumns) and dropped once migrated (dropLegacyWideTable).
///
/// Storage v2 (ValueMarker): stored cells carry their semantic unit. In the legacy value/wide
/// tables this is spelled inside the cell text (##N## for days since 1970-01-01, #N# for epoch
/// seconds UTC, quoted strings for text) and read/parsed by _doubleTroubleReader; in blocks the
/// unit lives in the marks column next to the double. A database written before storage v2 is
/// flagged by PRAGMA user_version < 2 (cellsAreLegacy()) and its cells are read without marker
/// interpretation until Workspace::dbLoad performs the one-time re-encode and calls
/// storageCellsUpgraded().
///
/// Revisions: DataSets, Filters and Columns all have a 'revision' field which is incremented
/// whenever a change is made: a single value change bumps its Column's revision, adding/removing
/// a column bumps its DataSet's revision, and similarly for Filters. Each side (Desktop and
/// Engine) has data structures mapping to these tables with a revision field, and both regularly
/// compare revisions to synchronise their loaded data.
///
/// General table structure (single dataset, single filter):
///
///   DataSets [ id, info..., rowCount, revision ] --> DataSet_<id>_ColumnBlocks [ columnId, blockNo, n, dbls, ints, strs, marks ]
///       |  |---------------------------------------> DataSet_<id>_FilterBlocks [ filterId, blockNo, n, bits ]
///       |-----------------------------------------> Filters [ id, dataSet, name, revision, ... ]
///       |-----------------------------------------> Columns [ id, dataSet, colIdx, columnType, hasLabels, revision, ... ]
///       |                                                 |------------------> Labels [ id, columnId, value, label, ordering, marker, ... ]
///       |-------------------------------------------------> (legacy, deleted after migration) DataSet_<id>_Values      [ columnId, rowNumber, value ]
///       |-------------------------------------------------> (legacy, deleted after migration) DataSet_<id>_FilterValues [ filterId, rowNumber, value ]
///       |-------------------------------------------------> (legacy, deleted after migration) DataSet_<id> [ rowNumber, Filter_<id>, Column_<id>, ... ]
///
class DatabaseInterface
{
public:
	typedef std::function<void(sqlite3_stmt *stmt)> bindParametersType;

				DatabaseInterface(bool create = false, bool inMemory = false);									///< Creates or loads a sqlite database based on the argument
				~DatabaseInterface();

	std::string dbFile(bool onlyPostfix = false) const;									///< Convenience function for getting the filename where sqlite db should be

	static		DatabaseInterface * singleton();					///< There can be only one! https://www.youtube.com/watch?v=sqcLjcSloXs
	static		DatabaseInterface * singletonOrNull()	{ return _singleton; }	///< Like singleton() but *without* creating one when there is none, for code that must know whether somebody else already made it before claiming ownership.
	static		void				closeInterfaces();

	bool		hasConnection() { return _db(); }
	void		upgradeDBFromVersion(Version originalVersion);							///< Ensures that the database has all the fields configured as required for the current JASP version, useful when loading older sqlite-containing jasp-files

	bool		cellsAreLegacy()						const	{ return _legacyCellReading; }			///< This database predates the self-describing cells (storage v2): its text cells are plain strings, so value reads ignore markers until the one-time re-encode has run.
	void		storageCellsUpgraded();																	///< The one-time re-encode of a legacy database is done: stamp the database as storage-v2 (PRAGMA user_version) and read markers normally from now on.

	void		runQuery(			const std::string & query,		std::function<void(sqlite3_stmt *stmt)>		bindParameters,				std::function<void(size_t row, sqlite3_stmt *stmt)>		processRow);	///< Runs a single query and then goes through the resultrows while calling processRow for each.
	void		runStatements(		const std::string & statements, bool ignoreFails=false);																																				///< Runs several sql statements without looking at the results.
	int			runStatementsId(	const std::string & statements, bool ignoreFails=false);																																				///< Runs several sql statements only looking for a single returned value from the results.
	intset		runStatementsIds(	const std::string & statements, bool ignoreFails=false);
	void		runStatements(		const std::string & statements, std::function<void(sqlite3_stmt *stmt)>	bindParameters, bool ignoreFails=false);																						///< Runs several sql statements without looking at the results. Arguments can be set by supplying bindParameters.
	int			runStatementsId(	const std::string & statements, std::function<void(sqlite3_stmt *stmt)>	bindParameters, bool ignoreFails=false);																						///< Runs (several) sql statements and only looks for a single value, this would usually be a id resulting from an insert
	intset		runStatementsIds(	const std::string & statements, std::function<void(sqlite3_stmt *stmt)>	bindParameters, bool ignoreFails=false);
	void		runStatements(		const std::string & statements, std::function<void(sqlite3_stmt *stmt)>	bindParameters,	std::function<void(size_t row, sqlite3_stmt *stmt)>	processRow, bool ignoreFails=false);						///< Runs several sql statements. Arguments can be set by supplying bindParameters and use processRow to read from the results.

	//Workspaces
	void		workspaceUpdate(		bool showRSyntax);	
	void		workspaceLoad(			bool & showRSyntax);
	
	//DataSets
	int			dataSetCount();
	intset		dataSetIds();
	bool		dataSetExists(			int dataSetId);
	void		dataSetDelete(			int dataSetId);
	int			dataSetInsert(							const std::string & dataFilePath = "", long dataFileTimestamp = 0, const std::string & description = "", const std::string & databaseJson = "", const std::string & emptyValuesJson = "", bool dataSynch = false, char csvDelimiter = '\0', const std::string & importLocale = "");		///< Inserts a new DataSet row into DataSets and creates an empty DataSet_#id. returns id
	void		dataSetUpdate(			int dataSetId,	const std::string & title = "", const std::string & dataFilePath = "", long dataFileTimestamp = 0, const std::string & description = "", const std::string & databaseJson = "", const std::string & emptyValuesJson = "", bool dataSynch = false, char csvDelimiter = '\0', const std::string & importLocale = "");		///< Updates an existing DataSet row in DataSets
	void		dataSetLoad(			int dataSetId,		  std::string & title,		  std::string & dataFilePath,		long & dataFileTimestamp,		 std::string & description,			   std::string & databaseJson,			   std::string & emptyValuesJson, int & revision, bool & dataSynch, char & csvDelimiter, std::string & importLocale);	///< Loads an existing DataSet row into arguments
	void		dataSetSetComputedInfo(	int dataSetId, bool invalidated, computedDataSetType dataSetType, const std::string & rCode, const std::string & error, int defaultInputFilter, const std::string & constructorJson);
	void		dataSetGetComputedInfo(	int dataSetId, bool & invalidated, computedDataSetType & dataSetType, std::string & rCode, std::string & error, int & defaultInputFilter, std::string & constructorJson);
	static int	dataSetColCount(		int dataSetId);
	static int	dataSetRowCount(		int dataSetId);
	void		dataSetSetRowCount(		int dataSetId, size_t rowCount);
	std::string dataSetName(			int dataSetId) const;
	int			dataSetIncRevision(		int dataSetId);
	int			dataSetGetRevision(		int dataSetId);
	intset		dataSetGetFilters(		int dataSetId);
	int			dataSetGetDefaultFilter(int dataSetId);
	void		dataSetInsertEmptyRow(	int dataSetId, size_t row);
	stringset	dataSetFilterNames(		int dataSetId);
	void		dataSetCreateTable(		DataSet * dataSet); ///< Assumes you are importing fresh data and havent created any DataSet_? table yet
	void		dropLegacyWideTable(		int dataSetId); ///< Drops the pre-value-schema DataSet_<id> table if it still exists (idempotent)
	bool		dataSetHasSplitColumns(	int dataSetId); ///< True for the pre-0.19 Column_<id>_INT/_DBL wide layout

	void		dataSetBatchedValuesUpdate(DataSet * data, Columns columns, std::function<void(float)> progressCallback = [](float){});
	void		dataSetBatchedValuesUpdate(DataSet * data, std::function<void(float)> progressCallback = [](float){});

	//Filters
	std::string filterTableName(		int filterId) const;
	int			filterGetId(			int dataSetId);
	int			filterGetId(			int dataSetId,		const std::string & name);
	bool		filterSelect(			int filterId,				  boolvec & bools);																	///< Loads result and errorMsg and returns whether there was a change in either of those.
	void		filterWrite(			int filterId,		const	  boolvec & values);																	///< Overwrites the current filter values, no checks are done on the size. If too few the rest is TRUE nd superfluous bools are ignored.
	int			filterInsert(			int dataSetId,		const std::string & rFilter = "", const std::string & generatedFilter = "", const std::string & constructorJson = "", const std::string & constructorR = "", const std::string & name = "");		///< Inserts a new Filter row into Filters and creates an empty FilterValues_#id. It returns id
	void		filterUpdate(			int filterId,		const std::string & rFilter = "", const std::string & generatedFilter = "", const std::string & constructorJson = "", const std::string & constructorR = "", const std::string & name = "", bool   invalidated = false);		///< Updates an existing Filter row in Filters
	void		filterLoad(				int filterId,			  std::string & rFilter,			std::string & generatedFilter,			  std::string & constructorJson,			std::string & constructorR, int & revision, std::string & name, bool & invalidated, std::string & sortColumn, bool & sortDescending);			///< Loads an existing Filter row into arguments
	void		filterSetSort(			int filterId,		const	  std::string & sortColumn, bool sortDescending);																															///< Stores the row sort of the filter (empty name = no sort, stored as NULL)
	void		filterClear(			int filterId);																					///< Clears all values in Filter
	void		filterDelete(			int filterId);
	int			filterGetDataSetId(		int filterId);
	std::string	filterGetName(			int filterId);
	std::string	filterLoadErrorMsg(		int filterId);
	void		filterUpdateErrorMsg(	int filterId,		const std::string & errorMsg);
	int			filterIncRevision(		int filterId);
	int			filterGetRevision(		int filterId);

	//Columns & Data/Values
	//Index stuff:
	int			columnInsert(			int dataSetId, int index = -1, const std::string & name = "", columnType colType = columnType::unknown, bool alterTable=true);	///< Insert a row into Columns and create the corresponding columns in DataSet_? Also makes sure the indices are correct
	intvec		columnsInsert(			int dataSetId, int count, int index, const std::string &name, columnType colType, bool alterTable);
	int			columnLastFreeIndex(	int dataSetId);
	void		columnIndexIncrements(	int dataSetId, int index, int count);																			///< If index already is in use that column and all after are incremented by 1
	void		columnIndexDecrements(	int dataSetId, int index);																			///< Indices bigger than index are decremented, assumption is that the previous one using it has been removed already
	int			columnIdForIndex(		int dataSetId, int index);
	int			columnIndexForId(		int columnId);
	void		columnSetIndex(			int columnId, int index);		///< If this is used by JASP and changes the index the assumption is all will be brought in order. By setting the indices correct for all columns.
	int			columnIncRevision(		int columnId);
	int			columnGetRevision(		int columnId);

	//id stuff:
	int			columnGetDataSetId(			int columnId);
	void		columnDelete(				int columnId, bool					cleanUpRest = true);			///< Also makes sure indices stay as contiguous and correct as before. disable cleanUpRest to just clear from Columns
	void		columnSetType(				int columnId, columnType			colType);
	void		columnSetInvalidated(		int columnId, bool					invalidated);
	void		columnSetAutoSort(			int columnId, bool					sort);
	void		columnSetHasLabels(			int columnId, bool					hasLabels);
	void		columnSetDropLevels(		int columnId, int					dropLevels);
	void		columnSetName(				int columnId, const std::string &	name);
	void		columnSetTitle(				int columnId, const std::string &	title);
	void		columnSetEmptyVals(			int columnId, const std::string &	emptyValsJson);
	void		columnSetDescription(		int columnId, const std::string &	description);
	void		columnSetDisplayWidth(		int columnId, int					displayWidth);
	void		columnSetComputeFilter(		int columnId, const std::string &	computeFilter);
	void		columnSetCurrencyCode(		int columnId, const std::string &	currencyCode);		///< ISO 4217 code for currency columns, "" to clear
	void		columnSetTimezone(			int columnId, const std::string &	timezone);			///< IANA timezone id for datetime columns, "" to clear
	void		columnGetBasicInfo(			int columnId,		std::string &	name, std::string & title, std::string & description, columnType & colType, int & revision, Json::Value & emptyValuesJson, bool & autoSort, int & dropLevels, bool & hasLabels, int & displayWidth, std::string & currencyCode, std::string & timezone);
	void		columnSetComputedInfo(		int columnId, int analysisId,  bool   invalidated, computedColumnType   codeType, const	std::string & rCode, const	std::string & error, const	std::string & constructorJson, const std::string & computeFilter);
	void		columnGetComputedInfo(		int columnId, int &analysisId, bool & invalidated, computedColumnType & codeType,		std::string & rCode,		std::string & error,		Json::Value & constructorJson, std::string & computeFilter);
	void		columnSetValues(			int columnId, const intvec	  & ints);
	void		columnSetValues(			int columnId, const doublevec & dbls, const stringvec & strs, const std::vector<ValueMarker> & markers = {});
	void		columnSetValue(				int columnId, size_t row, int valueInt);
	void		columnSetValue(				int columnId, size_t row, double dbl, const std::string & str, ValueMarker marker = ValueMarker::Plain);
	size_t		columnGetLabelCount(		int columnId);
	void		columnGetValues(			int columnId,	intvec		& ints,						const std::string & postFix = "");
	void		columnGetValues(			int columnId,	doublevec	& dbls, stringvec & strs,	const std::string & postFix = "");
	void		columnGetValues(			int columnId,	doublevec	& dbls, stringvec & strs, std::vector<ValueMarker> & markers, const std::string & postFix = "");
	std::string columnBaseName(				int columnId,	const std::string & postFix = "") const;
	
	void		dataSetBatchedValuesLoad(	DataSet * data, std::function<void(float)> progressCallback = [](float){});
	void		dataSetBatchedLabelsLoad(	DataSet * data, std::function<void(float)> progressCallback = [](float){});

	//Labels
	void		labelsClear(			int columnId);
	int			labelAdd(				int columnId,	int value, const std::string & label, bool filterAllows, const	std::string & description = "", const	std::string & originalValueJson = "", int marker = 0);
	void		labelSet(		int id,	int columnId,	int value, const std::string & label, bool filterAllows, const	std::string & description = "", const	std::string & originalValueJson = "", bool userAdded = false, int marker = 0);
	void		labelDelete(	int id);
	void		labelLoad(		int id,	int & columnId,	int & value,	 std::string & label, bool & filterAllows,		std::string & description,				std::string & originalValueJson,	int & order, bool & userAdded, int & marker);
	void		labelSetOrder(	int id, int order);
	bool		labelExists(	int	columnId, int intsId);
	intset		labelsExisting(	int columnId);
	void		labelsLoad(			Column  * column);
	void		labelsLoad(	const	Columns & columns);//, std::function<void(float)> progressCallback);
	void		labelsWrite(const	Columns & columns, std::function<void(float)> progressCallback);
	void		labelsWrite(		Column  * column);
	void		labelsSetOrder(	const intintmap & orderPerDbId);

	//Transactions
	void		transactionWriteBegin();						///< runs BEGIN EXCLUSIVE and waits for sqlite to not be busy anymore if some other process is writing. Tracks whether nested and only does BEGIN+COMMIT at lowest depth
	void		transactionWriteEnd(bool rollback = false);		///< runs COMMIT or ROLLBACK based on rollback and ends the transaction.  Tracks whether nested and only does BEGIN+COMMIT at lowest depth
	void		transactionReadBegin();							///< runs BEGIN DEFERRED and waits for sqlite to not be busy anymore if some other process is writing  Tracks whether nested and only does BEGIN+COMMIT at lowest depth
	void		transactionReadEnd();							///< runs COMMIT and ends the transaction. Tracks whether nested and only does BEGIN+COMMIT at lowest depth
	
	//Miscellaneous
	void		truncateAllTables();
	bool		tableHasColumn(const std::string & tableName, const std::string & columnName);
	bool		tableExists(const std::string & name);
	int			transactionWriteDepth();
	int			transactionReadDepth();

    void        preloadInterfaceForThread();
	void		close();					///< Closes the loaded database and disconnects
	void		load();						///< Loads a sqlite database from sessiondir (after loading a jaspfile)

	
	
private:
	sqlite3	*	_db();
	void		_upgradeDBStatements(Version originalVersion);							///< The bare migration ALTER statements; upgradeDBFromVersion() wraps these in a transaction with rollback-on-failure.
	int			_storageVersion();										///< The database's storage stamp (PRAGMA user_version): < 2 means the cells predate the self-describing spellings (storage v2).
	void		_doubleTroubleBinder(sqlite3_stmt *stmt, int param, double dbl, ValueMarker marker = ValueMarker::Plain);	///< Needed to work around the lack of support for NAN, INF and NEG_INF in sqlite, converts those to string to make use of sqlite flexibility. Storage v2: `marker` days/seconds spells the cell as `##N##`/`#N#`.
	double		_doubleTroubleReader(sqlite3_stmt *stmt, int colI, std::string * textReturn = nullptr, ValueMarker * markerReturn = nullptr);					///< The reading counterpart to _doubleTroubleBinder to convert string representations of NAN, INF and NEG_INF back to double. Storage v2: also parses the `##N##`/`#N#` markers into `*markerReturn` and strips the writer's quotes from string cells - unless the database is legacy (see cellsAreLegacy), then text cells are read as the plain strings they always were.
	void		_runStatements(				const std::string & statements,						std::function<void(sqlite3_stmt *stmt)> *	bindParameters = nullptr,	std::function<void(size_t row, sqlite3_stmt *stmt)> *	processRow = nullptr, bool ignoreFails = false);	///< Runs several sql statements without looking at the results. Unless processRow is not NULL, then this is called for each row.
	void		_runStatementsRepeatedly(	const std::string & statements, std::function<bool(	std::function<void(sqlite3_stmt *stmt)> **	bindParameters, size_t row)> bindParameterFactory, std::function<void(size_t row, size_t repetition, sqlite3_stmt *stmt)> * processRow = nullptr, bool ignoreFails = false);
	
	// --- Legacy storage helpers -------------------------------------------------------------
	/// Names of the older per-dataset value tables: DataSet_<id>_Values / DataSet_<id>_FilterValues.
	/// Migration-only: created on demand while converting an old wide-table file, used as the source
	/// for _migrateToColumnBlocks(), then dropped (new datasets never create them), so they are not
	/// part of a freshly written .jasp.
	std::string valuesTableName(			int dataSetId) const;
	std::string filterValuesTableName(		int dataSetId) const;
	/// Copies a pre-value-schema DataSet_<id> wide table (columns and filters) into the value
	/// tables and backfills DataSets.rowCount. The pre-0.19 split layout is left to DataSet::dbLoadOldIndex.
	/// Datasets without a wide table (block files, value-era files) are skipped, so no value tables
	/// are recreated on every load.
	void		_migrateToValueSchema();
	/// Raises DataSets.rowCount to at least rowCount (never shrinks). Must be called before writing a
	/// row beyond the current row count so the block can hold it (see _setColumnBlockValue).
	void		_ensureRowCountAtLeast(	int dataSetId, size_t rowCount);

	// --- Columnar block storage (primary layout, DataSet_<id>_ColumnBlocks / _FilterBlocks) ---
	static constexpr size_t BLOCK_ROWS = 1024;	///< rows per block in every ColumnBlocks/FilterBlocks table
	/// Table names for the block storage of a dataset: "DataSet_<id>_ColumnBlocks" / "DataSet_<id>_FilterBlocks".
	std::string columnBlocksTableName(	int dataSetId) const;
	std::string filterBlocksTableName(	int dataSetId) const;

	/// Writes a whole column as blocks (first deletes its previous blocks). Reads row count, values
	/// (doubles or label ids), text and storage-v2 markers from the Column; 'rows' rows are written,
	/// split into blocks of BLOCK_ROWS. Missing values are stored as NaN / missingValueInteger;
	/// all-missing double arrays, empty text and all-Plain marker arrays are stored as NULL.
	void		_writeColumnBlocks(	int dataSetId, Column * column, size_t rows);
	/// Same as above from explicit vectors (used by columnSetValues / columnSetValue and migrations).
	/// 'hasLabels' selects ints (label ids), 'text' marks a nominalText column, 'includeStrs' writes
	/// the text array for a numeric column; 'markers' is parallel to 'dbls'.
	void		_writeColumnBlocks(	int dataSetId, int columnId, bool hasLabels, bool text, bool includeStrs,
										const intvec & ints, const doublevec & dbls, const stringvec & strs, const std::vector<ValueMarker> & markers, size_t rows);
	/// Reads all blocks of a column into 'column' (sets its row count, values, label ids, text and
	/// storage-v2 markers). Folding of numeric-looking text for numeric columns happens here too.
	void		_readColumnBlocks(	int dataSetId, Column * column, size_t rows);
	/// Read-modify-write of a single cell: reads only the block containing 'row', replaces that
	/// cell's value (int for labelled columns, text for nominalText, else double + marker) and
	/// writes the block back. The row count must already cover 'row' (see _ensureRowCountAtLeast).
	void		_setColumnBlockValue(int dataSetId, int columnId, size_t row, bool hasLabels, bool text, int valueInt, double valueDbl, const std::string & valueStr, ValueMarker marker = ValueMarker::Plain);

	/// Writes a filter as bit-packed blocks (deletes its previous blocks first); blocks that filter
	/// nothing (all true) are skipped, since 'missing = true' is the default filter value.
	void		_writeFilterBlocks(int dataSetId, int filterId, const boolvec & values, size_t rows);
	/// Reads all blocks of a filter into 'values', defaulting rows without a stored block to true.
	void		_readFilterBlocks(	int dataSetId, int filterId, boolvec & values, size_t rows);
	/// Drops all blocks beyond newRows and cuts (or deletes) the boundary block, updating its n.
	void		_truncateBlocks(		int dataSetId, size_t newRows);
	/// Deletes all rows of both block tables of a dataset (tables are kept).
	void		_clearBlocks(			int dataSetId);
	/// Drops both block tables of a dataset (used when the dataset itself is deleted).
	void		_dropBlocks(			int dataSetId);
	/// One-time migration: for datasets without blocks (or filters without filter blocks) fills
	/// them from the legacy value tables / wide table; afterwards drops DataSet_<id>_Values and
	/// DataSet_<id>_FilterValues so the next save only carries the block storage. No-op (besides
	/// dropping leftover empty legacy tables) when the block tables already have rows.
	void		_migrateToColumnBlocks();
	
	void		create();					///< Creates a new sqlite database in sessiondir and loads it

	std::map<std::thread::id, sqlite3*>		_dbs;
	std::thread::id							_dbCreator;
	sqlite3*								_dbCreated = nullptr;
	bool									_inMemory;
	std::mutex                              _loadMutex,
											_dbCheckMutex;
	std::atomic<bool>						_legacyCellReading{false};	///< Set while a database that predates the self-describing cells (storage v2) is being loaded: value reads ignore markers and quotes. Read by the batched-load threads, hence atomic; set before they spawn, cleared after the one-time re-encode.

	static			std::string _wrap_sqlite3_column_text(sqlite3_stmt * stmt, int iCol);
	static const	std::string _dbConstructionSql;
	static const	std::string _dbIndexesSql;
	
	static DatabaseInterface * _singleton;

	friend class DataSetPackage;
	
};

#endif // DATABASEINTERFACE_H
