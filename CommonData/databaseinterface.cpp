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
#include "databaseinterface.h"
#include "columnutils.h"
#include "columntype.h"
#include "tempfiles.h"
#include <sqlite3.h>
#include "version.h"
#include "dataset.h"
#include "timers.h"
#include <thread>
#include "utils.h"
#include <cassert>
#include <iomanip>
#include <locale>
#include <ranges>
#include "log.h"
#include <algorithm>
#include <sstream>
#include <vector>
#include <cstring>
#include <cstdint>

DatabaseInterface * DatabaseInterface::_singleton	= nullptr;

thread_local 	int			_transactionWriteDepth	= 0,
							_transactionReadDepth	= 0;

// ---------------------------------------------------------------------------
// Storage v2 cell spellings. A stored cell is self-describing so a
// column-type change is a pure metadata flip and interpretation happens at read:
//   REAL/INTEGER	plain unmarked double (C locale by construction)
//   ##N##			days since 1970-01-01 (date)
//   #N#				datetime seconds, UTC (fractional allowed)
//   "..."			JASP string, quotes added by the writer at bind time and
//					stripped on read; embedded quotes are stored verbatim
//   nan/inf/neg_inf	existing sentinels (missing / +-infinity)
//   NULL/empty		missing
// ---------------------------------------------------------------------------

/// Wraps the string in quotes so the reader can strip exactly the outer pair again. The leading
/// quote alone makes the cell unambiguous: markers start with '#', the sentinels are bare, and no
/// double or marker spelling ever starts with '"'. Content is stored verbatim, quotes included -
/// the reader takes the substring between the outer quotes, so there is no escaping to keep in
/// step (any escaping here would have to be undone there, for no gain: nothing else reads this).
static std::string _dbQuoteString(const std::string & str)
{
	return '"' + str + '"';
}

/// The inverse of _dbQuoteString: checks the outer quotes and returns the verbatim content.
/// Returns false when the cell is not a quoted string at all.
static bool _dbUnquoteString(const std::string & cell, std::string & unquoted)
{
	if(cell.size() < 2 || cell.front() != '"' || cell.back() != '"')
		return false;

	unquoted = cell.substr(1, cell.size() - 2);
	return true;
}

/// Recognizes the two storage-v2 markers, both delimiters required (`##N##` / `#N#`), so a bare
/// `#1` or `##1` is not a marker and quoted user strings (which start with `"`) can never collide
/// with one. The payload is validated by the caller (corrupt -> plain-text fallback).
static ValueMarker _dbMarkerPayload(const std::string & cell, std::string & payload)
{
	if(cell.size() >= 4 && cell.compare(0, 2, "##") == 0 && cell.compare(cell.size() - 2, 2, "##") == 0)
	{
		payload = cell.substr(2, cell.size() - 4);
		return ValueMarker::Days;
	}

	if(cell.size() >= 3 && cell.front() == '#' && cell.back() == '#')
	{
		payload = cell.substr(1, cell.size() - 2);
		return ValueMarker::Seconds;
	}

	return ValueMarker::Plain;
}

/// The DB spelling of a text row. The writer quotes the cell so adversarial user strings
/// ("#1#", "##x##", '"quoted"') cannot collide with a marker, a sentinel or the quoting itself.
/// The sentinel spellings and the empty string stay bare: they are the encoding of
/// missing/infinite rows (which carry their sentinel text in the in-memory _strs), and quoting
/// them would turn missing values into literal strings.
static std::string _dbTextCellForDb(const std::string & str)
{
	static const std::string _inf		= dbDblToString(dbDbl::inf);
	static const std::string _neg_inf	= dbDblToString(dbDbl::neg_inf);
	static const std::string _nan		= dbDblToString(dbDbl::nan);

	if(str.empty() || str == _inf || str == _neg_inf || str == _nan)
		return str;

	return _dbQuoteString(str);
}

/// Max-precision C-locale spelling of a finite double, for the marker payloads (the database is
/// always written in the C locale, whatever interface locale the user runs, and the interface
/// locale hooks must not touch this - unlike ColumnUtils::doubleToStringMaxPrec, which routes
/// through them when installed).
static std::string _dbDoubleToMaxPrecC(double dbl)
{
	static const int maxPrecision = std::numeric_limits<long double>::digits10 + 1;

	std::ostringstream conv;
	conv.imbue(std::locale::classic());
	conv << std::setprecision(maxPrecision) << dbl;
	return conv.str();
}

/// markers is allowed to be shorter than row (all-Plain default), so callers that build their
/// vectors without markers keep compiling and behaving exactly as before.
static inline ValueMarker _dbMarkerAt(const std::vector<ValueMarker> & markers, size_t row)
{
	return row < markers.size() ? markers[row] : ValueMarker::Plain;
}


//#define SIR_LOG_A_LOT

const std::string DatabaseInterface::_dbConstructionSql =
// The actual definition can be found in "internalDbDefinition.sql"!
#include "internalDbDefinition.h"
;

std::string DatabaseInterface::valuesTableName(int dataSetId) const
{
	return "DataSet_" + std::to_string(dataSetId) + "_Values";
}

std::string DatabaseInterface::filterValuesTableName(int dataSetId) const
{
	return "DataSet_" + std::to_string(dataSetId) + "_FilterValues";
}

const std::string DatabaseInterface::_dbIndexesSql =
#include "createIndexes.h"
;

void DatabaseInterface::upgradeDBFromVersion(Version originalVersion)
{
	//Storage v2: the stamp tells whether the cells in this database predate the self-describing
	//spellings. It must be read *before* the upgrade runs: the value/block migration triggered by
	//_upgradeDBStatements reads those cells and has to know whether a legacy string "#123#" is a
	//string (legacy) or a datetime-seconds marker (v2). See the note below.
	_legacyCellReading = _storageVersion() < 2;

	transactionWriteBegin();

	try
	{
		_upgradeDBStatements(originalVersion);
		transactionWriteEnd();
	}
	catch(...)
	{
		// A failing ALTER/DDL statement throws while the EXCLUSIVE transaction is still open. Roll it
		// back so the (temporary working-copy) database and the transaction-depth bookkeeping stay
		// consistent, then rethrow the original cause so the load fails loudly instead of continuing
		// on a half-migrated schema.
		Log::log() << "upgradeDBFromVersion(" << originalVersion.asString() << ") failed; rolling back the migration." << std::endl;
		runStatements("ROLLBACK", true); //ignore a failing rollback so it cannot mask the real error
		_transactionWriteDepth = 0;
		throw;
	}

	//Storage v2: a database that predates the self-describing cells must be READ without
	//marker interpretation - a legacy string "#123#" is a string, not a datetime-seconds marker ("we
	//did not have this feature then"). The stamp lives in the database itself (PRAGMA user_version)
	//rather than in the file's version number: release builds and development builds of this branch
	//both stamp jaspVersion 1.0.0, so the manifest cannot tell a pre-marker database from an
	//already-re-encoded one - the stamp travels inside the sqlite file and is exact. The reader
	//honors the flag until the one-time re-encode is done: Workspace::dbLoad re-encodes every
	//loaded column after its first (legacy) read and stamps the database via storageCellsUpgraded.
	if(_legacyCellReading)
		Log::log() << "Database predates the self-describing cells: reading its values without marker interpretation until the one-time re-encode." << std::endl;
}

/// The database's storage stamp (PRAGMA user_version): < 2 means its cells predate the
/// self-describing spellings (storage v2).
int DatabaseInterface::_storageVersion()
{
	return runStatementsId("PRAGMA user_version;");
}

/// The one-time re-encode of a legacy database is done (Workspace::dbLoad wrote every loaded
/// column back through the storage-v2 writer): stamp the database as v2 and read markers
/// normally from now on.
void DatabaseInterface::storageCellsUpgraded()
{
	runStatements("PRAGMA user_version = 2;");
	_legacyCellReading = false;
}

//The actual migration statements. Kept separate from upgradeDBFromVersion so that one can wrap them
//in a single transaction with proper rollback-on-failure without indenting this whole block.
void DatabaseInterface::_upgradeDBStatements(Version originalVersion)
{

	if((originalVersion < "0.18.2") && !tableHasColumn("DataSets", "description"))
		runStatements("ALTER TABLE DataSets ADD COLUMN description     TEXT;");

	if((originalVersion < "0.19.0") && tableHasColumn("Columns", "isComputed"))
		runStatements("ALTER TABLE Columns  DROP 	COLUMN isComputed;");		// was removed in 0.18.3
	
	if(originalVersion <= "0.19.0")
	{
		if (!tableHasColumn("Columns", "emptyValuesJson"))
			runStatements("ALTER TABLE Columns  ADD 	COLUMN emptyValuesJson		TEXT;");

		if (!tableHasColumn("Columns", "forceSourceColType"))
			runStatements("ALTER TABLE Columns  ADD 	COLUMN forceSourceColType	INT NULL;");

		if (!tableHasColumn("Columns", "autoSortByValue"))
			runStatements("ALTER TABLE Columns  ADD 	COLUMN autoSortByValue		INT;");

		if (!tableHasColumn("DataSets", "dataFileTimestamp"))
			runStatements("ALTER TABLE DataSets  ADD 	COLUMN dataFileTimestamp	INT;");
	}
	
	if(originalVersion <= "0.19.2")
	{
		if (tableHasColumn("Columns", "forceSourceColType"))
			runStatements("ALTER TABLE Columns  DROP 	COLUMN forceSourceColType;");
	}

	if(originalVersion < "0.19.2" && !tableHasColumn("Filters", "name"))	
		runStatements("ALTER TABLE Filters  ADD COLUMN name		TEXT;");
	
	if(originalVersion <= "0.19.3")
	{
		if(!tableHasColumn("Columns", "dropLevels"))
		{
			runStatements("ALTER TABLE Columns  ADD COLUMN dropLevels		INT;");
			runStatements("UPDATE Columns SET dropLevels = 1;"); //Previously dropLevels was always on, so loading an older jasp-file should have this enabled
		}
		
		runStatements(std::string("UPDATE Filters SET name = '") + DEFAULT_FILTER_NAME + "' WHERE trim(name) = '' OR name IS NULL;"); //Previously the "default filter" didnt have a name, but this is actually not very practical for computeFilter, so lets set it to something on load. Filters will always have a name now.

		if(!tableHasColumn("Columns", "computeFilter"))
			runStatements("ALTER TABLE Columns  ADD COLUMN computeFilter		TEXT DEFAULT \"\";");
		
		if(!tableHasColumn("Labels", "userAdded"))
			runStatements("ALTER TABLE Labels  ADD COLUMN userAdded	INT DEFAULT 0;");
		
		//Create indexes cause they dont exist yet
		runStatements(_dbIndexesSql);
	}

	if(originalVersion <= "0.95.4")
	{
		if(!tableHasColumn("DataSets", "showRSyntax"))
			runStatements("ALTER TABLE DataSets  ADD COLUMN showRSyntax	INT;");
	}

	if(originalVersion < "0.97.0")
	{
		if(!tableHasColumn("Columns", "hasLabels"))
			runStatements(
				"ALTER TABLE Columns  ADD COLUMN hasLabels		INT DEFAULT 0;\n"
				"UPDATE Columns SET hasLabels=1;" //Make sure old columns all "hasLabels" enabled
			);
	}

	//Multi-dataset schema (Workspace table, DataSets.title and Filters.invalidated, together with
	//moving showRSyntax from DataSets into the Workspace) was introduced after upstream/development
	//(which is 0.98.1). Any file created before 0.99 predates it, so bring it up to the current schema.
	if(originalVersion <= "0.99")
	{
		if(!tableExists("Workspace"))
			runStatements("CREATE TABLE Workspace ( "
				"id					INTEGER PRIMARY KEY,"
				"showRSyntax			INT DEFAULT 0	"
			");");

		if(!tableHasColumn("Filters", "invalidated"))
			runStatements("ALTER TABLE Filters  ADD COLUMN invalidated		INT DEFAULT 1;");

		if(!tableHasColumn("DataSets", "title"))
			runStatements("ALTER TABLE DataSets  ADD COLUMN title		TEXT DEFAULT '';");

		if(tableHasColumn("DataSets", "showRSyntax"))
		{
			int showRSyntax = runStatementsId("SELECT showRSyntax FROM DataSets LIMIT 1;");
			//Make sure a Workspace row exists, otherwise the UPDATE below would silently touch nothing
			//and the preserved showRSyntax value would be lost. runStatementsId reports -1 when there
			//are no rows; treat that as the "not stored" default instead of persisting -1.
			runStatements("INSERT OR REPLACE INTO Workspace (id) VALUES (1);");
			runStatements("UPDATE Workspace SET showRSyntax="+std::to_string(showRSyntax > 0 ? showRSyntax : 0)+";");
			runStatements("ALTER TABLE DataSets  DROP COLUMN showRSyntax;");
		}
	}

	//Computed datasets (a whole DataSet generated from R code) store their state on the DataSets
	//table, just like computed columns store it on the Columns table.
	//These are deliberately NOT version-gated (unlike the < 0.99 block above): they are added purely
	//on a tableHasColumn() existence check, so a file saved by an intermediate 0.99 dev/beta build that
	//already went through the Workspace migration but predates these columns still gets them. The
	//checks are no-ops once the columns exist, so running them on every load is harmless.
	if(!tableHasColumn("DataSets", "codeType"))
		runStatements("ALTER TABLE DataSets  ADD COLUMN codeType			TEXT NULL;");
	if(!tableHasColumn("DataSets", "rCode"))
		runStatements("ALTER TABLE DataSets  ADD COLUMN rCode				TEXT NULL;");
	if(!tableHasColumn("DataSets", "invalidated"))
		runStatements("ALTER TABLE DataSets  ADD COLUMN invalidated		INT NULL;");
	if(!tableHasColumn("DataSets", "error"))
		runStatements("ALTER TABLE DataSets  ADD COLUMN error				TEXT NULL;");
	if(!tableHasColumn("DataSets", "defaultInputFilter"))
		runStatements("ALTER TABLE DataSets  ADD COLUMN defaultInputFilter INT NULL;");
	if(!tableHasColumn("DataSets", "constructorJson"))
		runStatements("ALTER TABLE DataSets  ADD COLUMN constructorJson	TEXT NULL;");
	//Not tied to a version: both were added while jaspfiles were already being written with the version number of their release
	if(!tableHasColumn("DataSets", "csvDelimiter"))
		runStatements("ALTER TABLE DataSets ADD COLUMN csvDelimiter INT DEFAULT 0;");
	if(!tableHasColumn("DataSets", "importLocale"))
		runStatements("ALTER TABLE DataSets ADD COLUMN importLocale TEXT DEFAULT \"\";");
	// --- Value-table schema -------------------------------------------------
	if(!tableHasColumn("DataSets", "rowCount"))
		runStatements("ALTER TABLE DataSets ADD COLUMN rowCount INT DEFAULT 0;");

	_migrateToValueSchema();
	_migrateToColumnBlocks();

	//Per-column display width the user dragged in the data view (presentation state, not data:
	//so also not tied to a version, just an existence check like the columns above). NULL/-1 = auto width.
	if(!tableHasColumn("Columns", "displayWidth"))
		runStatements("ALTER TABLE Columns ADD COLUMN displayWidth INT NULL;");

	//The per-filter row sort (the order the rows of a filtered dataset view are shown in and
	//delivered to R in) is presentation state too, so just like the displayWidth above it is added
	//purely on an existence check and not tied to a version. NULL = no sort.
	if(!tableHasColumn("Filters", "sortColumn"))
		runStatements("ALTER TABLE Filters ADD COLUMN sortColumn		TEXT NULL;");
	if(!tableHasColumn("Filters", "sortDescending"))
		runStatements("ALTER TABLE Filters ADD COLUMN sortDescending	INT NULL;");

	//Per-column data-fact metadata for the currency/date/datetime column types: the column's
	//currency ISO code and its IANA timezone. Like the block above these are deliberately NOT
	//version-gated: the checks are no-ops once the columns exist, so running them on every load
	//is harmless. Old files simply have NULL for both.
	if(!tableHasColumn("Columns", "currencyCode"))
		runStatements("ALTER TABLE Columns ADD COLUMN currencyCode TEXT NULL;");
	if(!tableHasColumn("Columns", "timezone"))
		runStatements("ALTER TABLE Columns ADD COLUMN timezone TEXT NULL;");

	//Storage v2: a label's numeric original carries the unit it was written in (the label-side
	//sibling of the value-storage marker), so a later type flip interprets it like the cells do.
	//Like the block above this is deliberately NOT version-gated: old files simply have DEFAULT 0
	//(Plain), which reads exactly the way it always did.
	if(!tableHasColumn("Labels", "marker"))
		runStatements("ALTER TABLE Labels ADD COLUMN marker INT DEFAULT 0;");

	//Storage v2: cells become self-describing. A database that predates this (no
	//user_version stamp) is *read* in legacy mode - markers ignored, a legacy string "#123#" is
	//the string it always was - and re-encoded once after the full workspace load (see
	//Workspace::dbLoad); fresh databases are stamped at creation.

}

DatabaseInterface::DatabaseInterface(bool createDb, bool inMemory)
	: _inMemory{inMemory}
{
	assert(!_singleton);
	_singleton = this;
	
	if(createDb)	create();
	else			load();
}

DatabaseInterface::~DatabaseInterface()
{
	close();

	_singleton = nullptr;
}


int DatabaseInterface::dataSetInsert(const std::string & dataFilePath, long dataFileTimestamp, const std::string & description, const std::string & databaseJson, const std::string & emptyValuesJson, bool dataSynch, char csvDelimiter, const std::string & importLocale)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetInsert);


	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_text(stmt, 1, dataFilePath.c_str(),	dataFilePath.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_int64(stmt,2, dataFileTimestamp);
		sqlite3_bind_text(stmt, 3, description.c_str(),		description.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 4, databaseJson.c_str(),	databaseJson.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 5, emptyValuesJson.c_str(), emptyValuesJson.length(),	SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	6, dataSynch);
		sqlite3_bind_int(stmt,	7, csvDelimiter);
		sqlite3_bind_text(stmt, 8, importLocale.c_str(),	importLocale.length(),		SQLITE_TRANSIENT);
	};

	transactionWriteBegin();
	int id = -1;
	try
	{
		id = runStatementsId(
			"INSERT INTO DataSets (dataFilePath, dataFileTimestamp, description, databaseJson, emptyValuesJson, "
			"dataFileSynch, csvDelimiter, importLocale, rowCount) "
			"VALUES (?, ?, ?, ?, ?, ?, ?, ?, 0) RETURNING id;", prepare);

		if(id <= 0)
			throw std::runtime_error("dataSetInsert: could not insert a new DataSets row.");

		// New datasets only get the block tables; the legacy value tables
		// (DataSet_<id>_Values / _FilterValues) are created on demand by _migrateToValueSchema()
		// while converting an old wide-table file and are dropped once the migration finished.
		runStatements("CREATE TABLE " + columnBlocksTableName(id) +
			" (columnId INTEGER NOT NULL, blockNo INTEGER NOT NULL, n INTEGER NOT NULL, "
			"  dbls BLOB, ints BLOB, strs BLOB, marks BLOB, PRIMARY KEY (columnId, blockNo)) WITHOUT ROWID;");

		runStatements("CREATE TABLE " + filterBlocksTableName(id) +
			" (filterId INTEGER NOT NULL, blockNo INTEGER NOT NULL, n INTEGER NOT NULL, bits BLOB, "
			"  PRIMARY KEY (filterId, blockNo)) WITHOUT ROWID;");
	}
	catch(const std::exception &)
	{
		if(id > 0)
		{
			try { dataSetDelete(id); } catch(...) {}
		}
		transactionWriteEnd();
		throw;
	}
	transactionWriteEnd();

	return id;
}

void DatabaseInterface::dataSetUpdate(int dataSetId,	const std::string & title, const std::string & dataFilePath, long dataFileTimestamp, const std::string & description, const std::string & databaseJson, const std::string & emptyValuesJson, bool dataSynch, char csvDelimiter, const std::string & importLocale)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetUpdate);
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_text(stmt, 1, dataFilePath.c_str(),	dataFilePath.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 2, title.c_str(),			title.length(),				SQLITE_TRANSIENT);
		sqlite3_bind_int64(stmt, 3, dataFileTimestamp);
		sqlite3_bind_text(stmt, 4, description.c_str(),		description.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 5, databaseJson.c_str(),	databaseJson.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 6, emptyValuesJson.c_str(), emptyValuesJson.length(),	SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	7, dataSynch);
		sqlite3_bind_int(stmt,	8, csvDelimiter);
		sqlite3_bind_text(stmt, 9, importLocale.c_str(),	importLocale.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt, 10, dataSetId);
	};

	//Log::log() << "UPDATE DataSet " << dataSetId << " with Empty Values: " << emptyValuesJson << std::endl;

	runStatements("UPDATE DataSets SET dataFilePath=?, title=?, dataFileTimestamp=?, description=?, databaseJson=?, emptyValuesJson=?, dataFileSynch=?, csvDelimiter=?, importLocale=?, revision=revision+1 WHERE id = ?;", prepare);
}

void DatabaseInterface::dataSetLoad(int dataSetId, std::string & title, std::string & dataFilePath, long & dataFileTimestamp, std::string & description, std::string & databaseJson, std::string & emptyValuesJson, int & revision, bool & dataSynch, char & csvDelimiter, std::string & importLocale)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetLoad);

	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, dataSetId);
	};

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 10);

		dataFilePath		= _wrap_sqlite3_column_text(stmt, 0);
		title				= _wrap_sqlite3_column_text(stmt, 1);
		dataFileTimestamp	= sqlite3_column_int64(stmt, 2);
		description			= _wrap_sqlite3_column_text(stmt, 3);
		databaseJson		= _wrap_sqlite3_column_text(stmt, 4);
		emptyValuesJson		= _wrap_sqlite3_column_text(stmt, 5);
		revision			= sqlite3_column_int(	stmt, 6);
		dataSynch			= sqlite3_column_int(	stmt, 7);
		csvDelimiter		= static_cast<char>(sqlite3_column_int(stmt, 8));
		importLocale		= _wrap_sqlite3_column_text(stmt, 9);

		//Log::log() << "Output loadDataset(dataSetId="<<dataSetId<<") had (dataFilePath='"<<dataFilePath<<"', databaseJson='"<<databaseJson<<"', emptyValuesJson='"<<emptyValuesJson<<"')" << std::endl;
	};

	runStatements("SELECT dataFilePath, title, dataFileTimestamp, description, databaseJson, emptyValuesJson, revision, dataFileSynch, csvDelimiter, importLocale FROM DataSets WHERE id = ?;", prepare, processRow);
}

void DatabaseInterface::dataSetSetComputedInfo(int dataSetId, bool invalidated, computedDataSetType dataSetType, const std::string & rCode, const std::string & error, int defaultInputFilter, const std::string & constructorJson)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetSetComputedInfo);

	runStatements("UPDATE DataSets SET invalidated=?, codeType=?, rCode=?, error=?, defaultInputFilter=?, constructorJson=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		std::string codeT = computedDataSetTypeToString(dataSetType);

		sqlite3_bind_int(stmt,  1, int(invalidated));
		sqlite3_bind_text(stmt, 2, codeT.c_str(),		codeT.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 3, rCode.c_str(),		rCode.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 4, error.c_str(),		error.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,  5, defaultInputFilter);
		sqlite3_bind_text(stmt, 6, constructorJson.c_str(),	constructorJson.length(),	SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,  7, dataSetId);
	});
}

void DatabaseInterface::dataSetGetComputedInfo(int dataSetId, bool & invalidated, computedDataSetType & dataSetType, std::string & rCode, std::string & error, int & defaultInputFilter, std::string & constructorJson)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetGetComputedInfo);

	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, dataSetId);
	};

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 6);

					invalidated			= sqlite3_column_int(		stmt,	0);
		std::string codeTypeStr			= _wrap_sqlite3_column_text(stmt,	1);
					rCode				= _wrap_sqlite3_column_text(stmt,	2);
					error				= _wrap_sqlite3_column_text(stmt,	3);
					defaultInputFilter	= sqlite3_column_int(		stmt,	4);
					constructorJson		= _wrap_sqlite3_column_text(stmt,	5);

		//The stored strings are the same value names computedColumnType used to persist, so
		//files written before computedDataSetType existed load unchanged.
		dataSetType = computedDataSetType::notComputed;
		if (!codeTypeStr.empty())
			dataSetType = computedDataSetTypeFromString(codeTypeStr, computedDataSetType::notComputed);
	};

	runStatements("SELECT invalidated, codeType, rCode, error, defaultInputFilter, constructorJson FROM DataSets WHERE id = ?;", prepare, processRow);
}

int DatabaseInterface::dataSetColCount(int dataSetId)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetColCount);
	return singleton()->runStatementsId("SELECT COUNT(id) FROM Columns WHERE dataSet="+std::to_string(dataSetId));
}

int DatabaseInterface::dataSetRowCount(int dataSetId)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetRowCount);
	return singleton()->runStatementsId("SELECT rowCount FROM DataSets WHERE id="+std::to_string(dataSetId));
}

void DatabaseInterface::dataSetSetRowCount(int dataSetId, size_t rowCount)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetSetRowCount);
	transactionWriteBegin();

	const int64_t curCount = dataSetRowCount(dataSetId);

	runStatements("UPDATE DataSets SET rowCount=? WHERE id=?;", [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int64(stmt, 1, (int64_t)rowCount);
		sqlite3_bind_int(stmt,   2, dataSetId);
	});

	if((int64_t)rowCount < curCount)
	{
		_truncateBlocks(dataSetId, rowCount);

		// Legacy value tables, if a migration is still in progress in this session.
		if(tableExists(valuesTableName(dataSetId)))
			runStatements("DELETE FROM " + valuesTableName(dataSetId) +
						  " WHERE rowNumber > " + std::to_string(rowCount) + ";");
		if(tableExists(filterValuesTableName(dataSetId)))
			runStatements("DELETE FROM " + filterValuesTableName(dataSetId) +
						  " WHERE rowNumber > " + std::to_string(rowCount) + ";");
	}

	transactionWriteEnd();
}

void DatabaseInterface::_ensureRowCountAtLeast(int dataSetId, size_t rowCount)
{
	if(dataSetId < 1 || rowCount == 0)
		return;

	runStatements("UPDATE DataSets SET rowCount=? WHERE id=? AND COALESCE(rowCount, 0)<?;",
		[&](sqlite3_stmt *stmt)
		{
			sqlite3_bind_int64(stmt, 1, (int64_t)rowCount);
			sqlite3_bind_int(stmt,   2, dataSetId);
			sqlite3_bind_int64(stmt, 3, (int64_t)rowCount);
		});
}


static void put32(std::vector<char> & b, size_t off, uint32_t v)
{
	b[off]   = char( v        & 255);
	b[off+1] = char((v >>  8) & 255);
	b[off+2] = char((v >> 16) & 255);
	b[off+3] = char((v >> 24) & 255);
}

static uint32_t get32(const unsigned char * b, size_t off)
{
	return uint32_t(b[off]) | (uint32_t(b[off+1]) << 8) | (uint32_t(b[off+2]) << 16) | (uint32_t(b[off+3]) << 24);
}

static void encodeStrings(const stringvec & strs, size_t start, size_t n, std::vector<char> & out)
{
	out.clear();
	size_t total = 0;
	for(size_t i = 0; i < n; i++)
	{
		const std::string & s = (start + i < strs.size()) ? strs[start + i] : std::string();
		total += 4 + s.size();
	}
	out.resize(total);
	size_t off = 0;
	for(size_t i = 0; i < n; i++)
	{
		const std::string & s = (start + i < strs.size()) ? strs[start + i] : std::string();
		put32(out, off, uint32_t(s.size()));
		off += 4;
		if(!s.empty())
			std::memcpy(out.data() + off, s.data(), s.size());
		off += s.size();
	}
}

static void decodeStrings(const unsigned char * p, int bytes, size_t start, size_t n, stringvec & strs)
{
	size_t off = 0;
	for(size_t i = 0; i < n; i++)
	{
		if(off + 4 > size_t(bytes))
			return;
		const uint32_t len = get32(p, off);
		off += 4;
		if(off + len > size_t(bytes))
			return;
		strs[start + i].assign((const char *)p + off, len);
		off += len;
	}
}

///Storage-v2 contract (locale-change scenario): a text cell of a numeric (unlabeled, non-text) column
///whose content parses as a C-locale double reads back as that double. The wide-table format needed
///quoting for this; in a block the text array holds strings next to the doubles, so fold it here.
static inline bool columnTypeStoresNumbers(columnType t)
{
	return t == columnType::scale || t == columnType::ordinal || t == columnType::currency
		|| t == columnType::date  || t == columnType::datetime;
}

static void foldNumericStringsInBlock(doublevec & dbls, stringvec & strs, size_t base, int n)
{
	for(int i = 0; i < n && base + i < dbls.size() && base + i < strs.size(); i++)
	{
		if(!std::isnan(dbls[base + i]) || strs[base + i].empty())
			continue;

		double dbl = EmptyValues::missingValueDouble;

		if(ColumnUtils::getDoubleValue(strs[base + i], dbl, false) && !std::isnan(dbl))
		{
			dbls[base + i] = dbl;
			strs[base + i].clear();
		}
	}
}

std::string DatabaseInterface::columnBlocksTableName(int dataSetId) const
{
	return "DataSet_" + std::to_string(dataSetId) + "_ColumnBlocks";
}

std::string DatabaseInterface::filterBlocksTableName(int dataSetId) const
{
	return "DataSet_" + std::to_string(dataSetId) + "_FilterBlocks";
}

void DatabaseInterface::_writeColumnBlocks(int dataSetId, Column * column, size_t rows)
{
	const std::string table = columnBlocksTableName(dataSetId);
	runStatements("DELETE FROM " + table + " WHERE columnId=?;",
		[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, column->id()); });

	const bool labels = column->hasLabels();
	const bool text   = column->type() == columnType::nominalText;
	bool includeStrs  = false;
	if(!labels && !text)
		for(size_t r = 0; r < rows && !includeStrs; r++)
			if(r < column->strs().size() && !column->strs()[r].empty())
				includeStrs = true;

	const size_t blocks = (rows + BLOCK_ROWS - 1) / BLOCK_ROWS;
	size_t blockNo = 0;
	int    n       = 0;
	std::vector<double> dbl;
	std::vector<int>    ints;
	std::vector<char>   str;
	std::vector<unsigned char> marks;

	bindParametersType bind = [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt, 1, column->id());
		sqlite3_bind_int(stmt, 2, (int)(blockNo - 1));	// factory already advanced blockNo
		sqlite3_bind_int(stmt, 3, n);
		if(!dbl.empty())	sqlite3_bind_blob(stmt, 4, dbl.data(), (int)(dbl.size() * sizeof(double)), SQLITE_TRANSIENT);
		else			sqlite3_bind_null(stmt, 4);
		if(!ints.empty())	sqlite3_bind_blob(stmt, 5, ints.data(), (int)(ints.size() * sizeof(int)), SQLITE_TRANSIENT);
		else			sqlite3_bind_null(stmt, 5);
		if(!str.empty())	sqlite3_bind_blob(stmt, 6, str.data(), (int)str.size(), SQLITE_TRANSIENT);
		else			sqlite3_bind_null(stmt, 6);
		if(!marks.empty())	sqlite3_bind_blob(stmt, 7, marks.data(), (int)marks.size(), SQLITE_TRANSIENT);
		else				sqlite3_bind_null(stmt, 7);
	};

	_runStatementsRepeatedly(
		"INSERT INTO " + table + " (columnId, blockNo, n, dbls, ints, strs, marks) VALUES (?, ?, ?, ?, ?, ?, ?);",
		[&](bindParametersType ** bp, size_t)
		{
			if(blockNo >= blocks)
				return false;
			n = (int)std::min<size_t>(BLOCK_ROWS, rows - blockNo * BLOCK_ROWS);
			dbl.clear(); ints.clear(); str.clear(); marks.clear();
			if(labels)
			{
				ints.resize(n);
				for(int i = 0; i < n; i++)
					ints[i] = (blockNo * BLOCK_ROWS + i < column->ints().size()) ? column->ints()[blockNo * BLOCK_ROWS + i] : EmptyValues::missingValueInteger;
			}
			else if(text)
				encodeStrings(column->strs(), blockNo * BLOCK_ROWS, n, str);
			else
			{
				dbl.resize(n);
				bool anyDbl = false;
				for(int i = 0; i < n; i++)
				{
					const size_t r = blockNo * BLOCK_ROWS + i;
					dbl[i] = r < column->dbls().size() ? column->dbls()[r] : EmptyValues::missingValueDouble;
					if(!std::isnan(dbl[i]))
						anyDbl = true;
				}
				if(!anyDbl)
					dbl.clear();	// text-only block: don't spend 8 bytes/row on an all-missing double array
				if(!dbl.empty())
				{
					//Storage v2: keep each row's ValueMarker (Days/Seconds) next to the block, only when
					//something other than Plain actually occurs.
					marks.resize(n);
					bool anyMark = false;
					for(int i = 0; i < n; i++)
					{
						const size_t r = blockNo * BLOCK_ROWS + i;
						const ValueMarker m = r < column->markers().size() ? column->markers()[r] : ValueMarker::Plain;
						marks[i] = (unsigned char)m;
						if(m != ValueMarker::Plain)
							anyMark = true;
					}
					if(!anyMark)
						marks.clear();
				}
				if(includeStrs)
					encodeStrings(column->strs(), blockNo * BLOCK_ROWS, n, str);
			}
			*bp = &bind;
			blockNo++;
			return true;
		});
}

void DatabaseInterface::_writeColumnBlocks(int dataSetId, int columnId, bool hasLabels, bool text, bool includeStrs,
										   const intvec & ints, const doublevec & dbls, const stringvec & strs, const std::vector<ValueMarker> & markers, size_t rows)
{
	const std::string table = columnBlocksTableName(dataSetId);
	runStatements("DELETE FROM " + table + " WHERE columnId=?;",
		[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, columnId); });

	const size_t blocks = (rows + BLOCK_ROWS - 1) / BLOCK_ROWS;
	size_t blockNo = 0;
	int    n       = 0;
	std::vector<double> dbl;
	std::vector<int>    intBlock;
	std::vector<char>   str;
	std::vector<unsigned char> marks;

	bindParametersType bind = [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt, 1, columnId);
		sqlite3_bind_int(stmt, 2, (int)(blockNo - 1));	// factory already advanced blockNo
		sqlite3_bind_int(stmt, 3, n);
		if(!dbl.empty())	sqlite3_bind_blob(stmt, 4, dbl.data(), (int)(dbl.size() * sizeof(double)), SQLITE_TRANSIENT);
		else			sqlite3_bind_null(stmt, 4);
		if(!intBlock.empty())	sqlite3_bind_blob(stmt, 5, intBlock.data(), (int)(intBlock.size() * sizeof(int)), SQLITE_TRANSIENT);
		else					sqlite3_bind_null(stmt, 5);
		if(!str.empty())	sqlite3_bind_blob(stmt, 6, str.data(), (int)str.size(), SQLITE_TRANSIENT);
		else			sqlite3_bind_null(stmt, 6);
		if(!marks.empty())	sqlite3_bind_blob(stmt, 7, marks.data(), (int)marks.size(), SQLITE_TRANSIENT);
		else				sqlite3_bind_null(stmt, 7);
	};

	_runStatementsRepeatedly(
		"INSERT INTO " + table + " (columnId, blockNo, n, dbls, ints, strs, marks) VALUES (?, ?, ?, ?, ?, ?, ?);",
		[&](bindParametersType ** bp, size_t)
		{
			if(blockNo >= blocks)
				return false;
			n = (int)std::min<size_t>(BLOCK_ROWS, rows - blockNo * BLOCK_ROWS);
			dbl.clear(); intBlock.clear(); str.clear(); marks.clear();
			if(hasLabels)
			{
				intBlock.resize(n);
				for(int i = 0; i < n; i++)
				{
					const size_t r = blockNo * BLOCK_ROWS + i;
					intBlock[i] = r < ints.size() ? ints[r] : EmptyValues::missingValueInteger;
				}
			}
			else if(text)
				encodeStrings(strs, blockNo * BLOCK_ROWS, n, str);
			else
			{
				dbl.resize(n);
				bool anyDbl = false;
				for(int i = 0; i < n; i++)
				{
					const size_t r = blockNo * BLOCK_ROWS + i;
					dbl[i] = r < dbls.size() ? dbls[r] : EmptyValues::missingValueDouble;
					if(!std::isnan(dbl[i]))
						anyDbl = true;
				}
				if(!anyDbl)
					dbl.clear();	// text-only block: don't spend 8 bytes/row on an all-missing double array
				if(!dbl.empty())
				{
					marks.resize(n);
					bool anyMark = false;
					for(int i = 0; i < n; i++)
					{
						const size_t r = blockNo * BLOCK_ROWS + i;
						const ValueMarker m = r < markers.size() ? markers[r] : ValueMarker::Plain;
						marks[i] = (unsigned char)m;
						if(m != ValueMarker::Plain)
							anyMark = true;
					}
					if(!anyMark)
						marks.clear();
				}
				if(includeStrs)
					encodeStrings(strs, blockNo * BLOCK_ROWS, n, str);
			}
			*bp = &bind;
			blockNo++;
			return true;
		});
}

void DatabaseInterface::_readColumnBlocks(int dataSetId, Column * column, size_t rows)
{
	column->setRowCount(rows);

	const bool labels = column->hasLabels();
	const bool text   = column->type() == columnType::nominalText;

	if(labels)
		column->_ints.assign(rows, EmptyValues::missingValueInteger);
	else if(text)
	{
		column->_strs.assign(rows, "");
		column->_dbls.assign(rows, EmptyValues::missingValueDouble);
	}
	else
	{
		column->_dbls.assign(rows, EmptyValues::missingValueDouble);
		column->_strs.assign(rows, "");
	}
	column->_markers.assign(rows, ValueMarker::Plain);

	runStatements(
		"SELECT blockNo, n, dbls, ints, strs, marks FROM " + columnBlocksTableName(dataSetId) +
		" WHERE columnId=? AND blockNo<? ORDER BY blockNo;",
		[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, column->id()); sqlite3_bind_int64(stmt, 2, (int64_t)((rows + BLOCK_ROWS - 1) / BLOCK_ROWS)); },
		[&](size_t, sqlite3_stmt * stmt)
		{
			const size_t blockNo = (size_t)sqlite3_column_int(stmt, 0);
			const int    n       = sqlite3_column_int(stmt, 1);
			const size_t base    = blockNo * BLOCK_ROWS;
			if(base >= rows || n <= 0)
				return;

			if(labels)
			{
				const int * iv = (const int *)sqlite3_column_blob(stmt, 3);
				if(!iv) return;
				for(int i = 0; i < n && base + i < rows; i++)
					column->_ints[base + i] = iv[i];
			}
			else if(text)
			{
				const unsigned char * s = (const unsigned char *)sqlite3_column_blob(stmt, 4);
				if(!s) return;
				decodeStrings(s, sqlite3_column_bytes(stmt, 4), base, std::min<size_t>(n, rows - base), column->_strs);
			}
			else
			{
				const double * d = (const double *)sqlite3_column_blob(stmt, 2);
				if(d)
					for(int i = 0; i < n && base + i < rows; i++)
						column->_dbls[base + i] = d[i];
				const unsigned char * s = (const unsigned char *)sqlite3_column_blob(stmt, 4);
				if(s)
				{
					decodeStrings(s, sqlite3_column_bytes(stmt, 4), base, std::min<size_t>(n, rows - base), column->_strs);
					if(columnTypeStoresNumbers(column->type()))
						foldNumericStringsInBlock(column->_dbls, column->_strs, base, n);
				}
				const unsigned char * m = (const unsigned char *)sqlite3_column_blob(stmt, 5);
				if(m)
					for(int i = 0; i < n && base + i < rows; i++)
						column->_markers[base + i] = ValueMarker(m[i]);
			}
		});
}


void DatabaseInterface::_setColumnBlockValue(int dataSetId, int columnId, size_t row, bool hasLabels, bool text, int valueInt, double valueDbl, const std::string & valueStr, ValueMarker marker)
{
	const size_t blockNo = row / BLOCK_ROWS;
	const size_t off     = row % BLOCK_ROWS;
	const size_t rows    = (size_t)std::max(0, dataSetRowCount(dataSetId));
	const int    n       = (int)std::min<size_t>(BLOCK_ROWS, rows - blockNo * BLOCK_ROWS);
	if(n <= 0 || off >= (size_t)n)
		return;

	std::vector<double> dbl(n, EmptyValues::missingValueDouble);
	std::vector<int>    ints(n, EmptyValues::missingValueInteger);
	std::vector<char>   str;
	std::vector<std::string> strs(n);
	std::vector<unsigned char> marks(n, 0);

	runStatements("SELECT n, dbls, ints, strs, marks FROM " + columnBlocksTableName(dataSetId) + " WHERE columnId=? AND blockNo=?;",
		[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, columnId); sqlite3_bind_int(stmt, 2, (int)blockNo); },
		[&](size_t, sqlite3_stmt * stmt)
		{
			const double * d = (const double *)sqlite3_column_blob(stmt, 1);
			const int    * iv = (const int *)sqlite3_column_blob(stmt, 2);
			const unsigned char * s = (const unsigned char *)sqlite3_column_blob(stmt, 3);
			const unsigned char * m = (const unsigned char *)sqlite3_column_blob(stmt, 4);
			if(d)  for(int i = 0; i < n; i++) dbl[i] = d[i];
			if(iv) for(int i = 0; i < n; i++) ints[i] = iv[i];
			if(s)  decodeStrings(s, sqlite3_column_bytes(stmt, 3), 0, n, strs);
			if(m)  for(int i = 0; i < n; i++) marks[i] = m[i];
		});

	if(hasLabels)
		ints[off] = valueInt;
	else if(text)
		strs[off] = valueStr;
	else
	{
		if(!std::isnan(valueDbl))
		{
			dbl[off]   = valueDbl;
			strs[off].clear();
			marks[off] = (unsigned char)marker;
		}
		else
		{
			dbl[off]   = EmptyValues::missingValueDouble;
			strs[off]  = valueStr;
			marks[off] = 0;
		}
	}

	bool anyText = false;
	if(!hasLabels)
		for(const std::string & s : strs)
			if(!s.empty()) { anyText = true; break; }
	if(anyText)
		encodeStrings(strs, 0, n, str);

	bool anyMark = false;
	if(!hasLabels && !text)
		for(unsigned char m : marks)
			if(m != 0) { anyMark = true; break; }

	runStatements("INSERT OR REPLACE INTO " + columnBlocksTableName(dataSetId) +
		" (columnId, blockNo, n, dbls, ints, strs, marks) VALUES (?, ?, ?, ?, ?, ?, ?);",
		[&](sqlite3_stmt * stmt)
		{
			sqlite3_bind_int(stmt, 1, columnId);
			sqlite3_bind_int(stmt, 2, (int)blockNo);
			sqlite3_bind_int(stmt, 3, n);
			if(hasLabels || text)	sqlite3_bind_null(stmt, 4);
			else					sqlite3_bind_blob(stmt, 4, dbl.data(), (int)(dbl.size() * sizeof(double)), SQLITE_TRANSIENT);
			if(hasLabels)			sqlite3_bind_blob(stmt, 5, ints.data(), (int)(ints.size() * sizeof(int)), SQLITE_TRANSIENT);
			else					sqlite3_bind_null(stmt, 5);
			if(anyText)				sqlite3_bind_blob(stmt, 6, str.data(), (int)str.size(), SQLITE_TRANSIENT);
			else					sqlite3_bind_null(stmt, 6);
			if(anyMark)				sqlite3_bind_blob(stmt, 7, marks.data(), (int)marks.size(), SQLITE_TRANSIENT);
			else					sqlite3_bind_null(stmt, 7);
		});
}

void DatabaseInterface::_writeFilterBlocks(int dataSetId, int filterId, const boolvec & values, size_t rows)
{
	const std::string table = filterBlocksTableName(dataSetId);
	runStatements("DELETE FROM " + table + " WHERE filterId=?;",
		[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, filterId); });

	const size_t blocks = (rows + BLOCK_ROWS - 1) / BLOCK_ROWS;
	size_t blockNo = 0;
	int    n       = 0;
	std::vector<unsigned char> bits;

	bindParametersType bind = [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt, 1, filterId);
		sqlite3_bind_int(stmt, 2, (int)(blockNo - 1));	// factory already advanced blockNo
		sqlite3_bind_int(stmt, 3, n);
		sqlite3_bind_blob(stmt, 4, bits.data(), (int)bits.size(), SQLITE_TRANSIENT);
	};

	_runStatementsRepeatedly(
		"INSERT INTO " + table + " (filterId, blockNo, n, bits) VALUES (?, ?, ?, ?);",
		[&](bindParametersType ** bp, size_t)
		{
			while(blockNo < blocks)
			{
				n = (int)std::min<size_t>(BLOCK_ROWS, rows - blockNo * BLOCK_ROWS);
				bits.assign((n + 7) / 8, 0);
				bool anyFalse = false;
				for(int i = 0; i < n; i++)
				{
					const size_t r = blockNo * BLOCK_ROWS + i;
					const bool   v = r < values.size() ? values[r] : true;
					if(v)	bits[i / 8] |= (unsigned char)(1u << (i % 8));
					else	anyFalse = true;
				}
				if(anyFalse)
				{
					*bp = &bind;
					blockNo++;
					return true;
				}
				blockNo++;
			}
			return false;
		});
}

void DatabaseInterface::_readFilterBlocks(int dataSetId, int filterId, boolvec & values, size_t rows)
{
	values.assign(rows, true);
	runStatements(
		"SELECT blockNo, n, bits FROM " + filterBlocksTableName(dataSetId) +
		" WHERE filterId=? AND blockNo<? ORDER BY blockNo;",
		[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, filterId); sqlite3_bind_int64(stmt, 2, (int64_t)((rows + BLOCK_ROWS - 1) / BLOCK_ROWS)); },
		[&](size_t, sqlite3_stmt * stmt)
		{
			const size_t blockNo = (size_t)sqlite3_column_int(stmt, 0);
			const int    n       = sqlite3_column_int(stmt, 1);
			const unsigned char * bits = (const unsigned char *)sqlite3_column_blob(stmt, 2);
			if(!bits) return;
			const size_t base = blockNo * BLOCK_ROWS;
			for(int i = 0; i < n && base + i < rows; i++)
				values[base + i] = (bits[i / 8] >> (i % 8)) & 1;
		});
}

void DatabaseInterface::_clearBlocks(int dataSetId)
{
	runStatements("DELETE FROM " + columnBlocksTableName(dataSetId) + ";");
	runStatements("DELETE FROM " + filterBlocksTableName(dataSetId) + ";");
}

void DatabaseInterface::_dropBlocks(int dataSetId)
{
	runStatements("DROP TABLE IF EXISTS " + columnBlocksTableName(dataSetId) + ";");
	runStatements("DROP TABLE IF EXISTS " + filterBlocksTableName(dataSetId) + ";");
}

void DatabaseInterface::_truncateBlocks(int dataSetId, size_t newRows)
{
	if(newRows == 0)
	{
		_clearBlocks(dataSetId);
		return;
	}

	const size_t boundaryBlock = newRows / BLOCK_ROWS;
	const size_t boundaryN     = newRows % BLOCK_ROWS;

	runStatements("DELETE FROM " + columnBlocksTableName(dataSetId) + " WHERE blockNo > " + std::to_string(boundaryBlock) + ";");
	runStatements("DELETE FROM " + filterBlocksTableName(dataSetId) + " WHERE blockNo > " + std::to_string(boundaryBlock) + ";");
	if(boundaryN == 0)
	{
		runStatements("DELETE FROM " + columnBlocksTableName(dataSetId) + " WHERE blockNo = " + std::to_string(boundaryBlock) + ";");
		runStatements("DELETE FROM " + filterBlocksTableName(dataSetId) + " WHERE blockNo = " + std::to_string(boundaryBlock) + ";");
		return;
	}

	intset colIds;
	runStatements("SELECT id FROM Columns WHERE dataSet=? ORDER BY colIdx;",
		[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, dataSetId); },
		[&](size_t, sqlite3_stmt * stmt){ colIds.insert(sqlite3_column_int(stmt, 0)); });

	for(int columnId : colIds)
	{
		std::vector<double> dbl;
		std::vector<int>    ints;
		std::vector<char>   str;
		int n = -1;
		runStatements("SELECT n, dbls, ints, strs FROM " + columnBlocksTableName(dataSetId) + " WHERE columnId=? AND blockNo=?;",
			[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, columnId); sqlite3_bind_int(stmt, 2, (int)boundaryBlock); },
			[&](size_t, sqlite3_stmt * stmt)
			{
				n = sqlite3_column_int(stmt, 0);
				const double * d = (const double *)sqlite3_column_blob(stmt, 1);
				const int    * iv = (const int *)sqlite3_column_blob(stmt, 2);
				const unsigned char * s = (const unsigned char *)sqlite3_column_blob(stmt, 3);
				if(d) dbl.assign(d, d + n);
				if(iv) ints.assign(iv, iv + n);
				if(s)
				{
					stringvec tmp(n);
					decodeStrings(s, sqlite3_column_bytes(stmt, 3), 0, n, tmp);
					encodeStrings(tmp, 0, n, str);
				}
			});
		if(n <= 0)
			continue;
		const int newN = (int)std::min<size_t>(boundaryN, n);
		if(!dbl.empty())	dbl.resize(newN);
		if(!ints.empty())	ints.resize(newN);
		if(!str.empty())
		{
			stringvec dec(n);
			decodeStrings((const unsigned char *)str.data(), (int)str.size(), 0, n, dec);
			dec.resize(newN);
			encodeStrings(dec, 0, newN, str);
		}

		runStatements("INSERT OR REPLACE INTO " + columnBlocksTableName(dataSetId) +
			" (columnId, blockNo, n, dbls, ints, strs) VALUES (?, ?, ?, ?, ?, ?);",
			[&](sqlite3_stmt * stmt)
			{
				sqlite3_bind_int(stmt, 1, columnId);
				sqlite3_bind_int(stmt, 2, (int)boundaryBlock);
				sqlite3_bind_int(stmt, 3, newN);
				if(!dbl.empty())	sqlite3_bind_blob(stmt, 4, dbl.data(), (int)(dbl.size() * sizeof(double)), SQLITE_TRANSIENT); else sqlite3_bind_null(stmt, 4);
				if(!ints.empty())	sqlite3_bind_blob(stmt, 5, ints.data(), (int)(ints.size() * sizeof(int)), SQLITE_TRANSIENT); else sqlite3_bind_null(stmt, 5);
				if(!str.empty())	sqlite3_bind_blob(stmt, 6, str.data(), (int)str.size(), SQLITE_TRANSIENT); else sqlite3_bind_null(stmt, 6);
			});
	}

	intset filterIds;
	runStatements("SELECT id FROM Filters WHERE dataSet=?;",
		[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, dataSetId); },
		[&](size_t, sqlite3_stmt * stmt){ filterIds.insert(sqlite3_column_int(stmt, 0)); });

	for(int filterId : filterIds)
	{
		int n = -1;
		std::vector<unsigned char> bits;
		runStatements("SELECT n, bits FROM " + filterBlocksTableName(dataSetId) + " WHERE filterId=? AND blockNo=?;",
			[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, filterId); sqlite3_bind_int(stmt, 2, (int)boundaryBlock); },
			[&](size_t, sqlite3_stmt * stmt)
			{
				n = sqlite3_column_int(stmt, 0);
				const unsigned char * b = (const unsigned char *)sqlite3_column_blob(stmt, 1);
				if(b) bits.assign(b, b + sqlite3_column_bytes(stmt, 1));
			});
		if(n <= 0)
			continue;
		const int newN = (int)std::min<size_t>(boundaryN, n);
		bits.resize((newN + 7) / 8);
		runStatements("INSERT OR REPLACE INTO " + filterBlocksTableName(dataSetId) +
			" (filterId, blockNo, n, bits) VALUES (?, ?, ?, ?);",
			[&](sqlite3_stmt * stmt)
			{
				sqlite3_bind_int(stmt, 1, filterId);
				sqlite3_bind_int(stmt, 2, (int)boundaryBlock);
				sqlite3_bind_int(stmt, 3, newN);
				sqlite3_bind_blob(stmt, 4, bits.data(), (int)bits.size(), SQLITE_TRANSIENT);
			});
	}
}

void DatabaseInterface::filterClear(int filterId)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterClear);
	const int ds = filterGetDataSetId(filterId);
	if(ds != -1)
	{
		runStatements("DELETE FROM " + filterBlocksTableName(ds) + " WHERE filterId=?;",
					[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, filterId); });
		if(tableExists(filterValuesTableName(ds)))
			runStatements("DELETE FROM " + filterValuesTableName(ds) + " WHERE filterId=?;",
					[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, filterId); });
	}
}

void DatabaseInterface::filterDelete(int filterId)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterDelete);
	transactionWriteBegin();

	const int ds = filterGetDataSetId(filterId);

	if(ds != -1)
	{
		runStatements("DELETE FROM " + filterBlocksTableName(ds) + " WHERE filterId=?;",
					[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, filterId); });
		if(tableExists(filterValuesTableName(ds)))
			runStatements("DELETE FROM " + filterValuesTableName(ds) + " WHERE filterId=?;",
					[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, filterId); });
	}

	runStatements("DELETE FROM Filters WHERE id = " + std::to_string(filterId) + ";");

	transactionWriteEnd();
}


int DatabaseInterface::filterInsert(int dataSetId, const std::string & rFilter, const std::string & generatedFilter, const std::string & constructorJson, const std::string & constructorR, const std::string & name)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterInsertDataSet);
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int( stmt, 1, dataSetId);
		sqlite3_bind_text(stmt, 2, rFilter.c_str(),				rFilter.length(),			SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 3, generatedFilter.c_str(),		generatedFilter.length(),	SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 4, constructorJson.c_str(),		constructorJson.length(),	SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 5, constructorR.c_str(),		constructorR.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 6, name.c_str(),				name.length(),				SQLITE_TRANSIENT);
	};

	transactionWriteBegin();
	
	const int id = runStatementsId(
				"INSERT INTO Filters (dataSet, rFilter, generatedFilter, constructorJson, constructorR, name) "
				"VALUES (?, ?, ?, ?, ?, ?) RETURNING rowid;", prepare);
	
	transactionWriteEnd();

	return id;
}


//This one only works when there is but 1 filter per dataset, this might change later
int DatabaseInterface::filterGetId(	int dataSetId)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterGetId);
	int filterId = -1;

	runStatements("SELECT id FROM Filters WHERE dataSet = ? AND name = ''",
		[&](sqlite3_stmt *stmt)				{ sqlite3_bind_int(stmt,	1, dataSetId); },
		[&](size_t row, sqlite3_stmt *stmt)	{ filterId = sqlite3_column_int(stmt, 0); }
	);

	return filterId;
}

int DatabaseInterface::filterGetId(int dataSetId, const std::string &name)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterGetId);
	int filterId = -1;

	runStatements("SELECT id FROM Filters WHERE name = ? and dataSet = ?",
		[&](sqlite3_stmt *stmt)				{ 
			sqlite3_bind_text(	stmt, 1, name.c_str(), name.length(), SQLITE_TRANSIENT);	
			sqlite3_bind_int(	stmt, 2, dataSetId);
		},
		[&](size_t row, sqlite3_stmt *stmt)	{ filterId = sqlite3_column_int(stmt, 0);										}
	);

	return filterId;
}

int DatabaseInterface::filterGetDataSetId(int filterIndex)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterGetDataSetId);
	return runStatementsId("SELECT dataSet from Filters WHERE id=" + std::to_string(filterIndex));
}

std::string DatabaseInterface::filterGetName(int filterIndex)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterGetName);
	std::string errorMsg;

	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, filterIndex);
	};

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 1);
		errorMsg		= _wrap_sqlite3_column_text(stmt, 0);
	};

	runStatements("SELECT name FROM Filters WHERE id = ?;", prepare, processRow);

	return errorMsg;
}

bool DatabaseInterface::filterSelect(int filterId, boolvec & bools)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterSelect);
	bool changed = false;

	transactionReadBegin();

	const int ds = filterGetDataSetId(filterId);
	if(ds != -1)
	{
		const size_t rows = dataSetRowCount(ds);
		boolvec out;
		_readFilterBlocks(ds, filterId, out, rows);

		changed = out.size() != bools.size();
		if(!changed)
			for(size_t r = 0; r < out.size(); r++)
				if(out[r] != bools[r]) { changed = true; break; }

		bools = std::move(out);
	}

	transactionReadEnd();
	return changed;
}

void DatabaseInterface::filterUpdate(int filterIndex, const std::string & rFilter, const std::string & generatedFilter, const std::string & constructorJson, const std::string & constructorR, const std::string & name, bool invalidated)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterUpdate);
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_text(stmt, 1, rFilter.c_str(),			rFilter.length(),			SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 2, generatedFilter.c_str(),	generatedFilter.length(),	SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 3, constructorJson.c_str(),	constructorJson.length(),	SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 4, constructorR.c_str(),	constructorR.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 5, name.c_str(),			name.length(),				SQLITE_TRANSIENT);
		sqlite3_bind_int (stmt,	6, invalidated);
		sqlite3_bind_int (stmt,	7, filterIndex);
	};

	runStatements("UPDATE Filters SET rFilter=?, generatedFilter=?, constructorJson=?, constructorR=?, name=?, invalidated=? WHERE id = ?;", prepare);
}

void DatabaseInterface::filterLoad(int filterIndex, std::string & rFilter, std::string & generatedFilter, std::string & constructorJson, std::string & constructorR, int & revision, std::string & name, bool & invalidated, std::string & sortColumn, bool & sortDescending)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterLoad);
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, filterIndex);
	};

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 9);
		rFilter			= _wrap_sqlite3_column_text(stmt, 0);
		generatedFilter	= _wrap_sqlite3_column_text(stmt, 1);
		constructorJson	= _wrap_sqlite3_column_text(stmt, 2);
		constructorR	= _wrap_sqlite3_column_text(stmt, 3);
		revision		= sqlite3_column_int(		stmt, 4);
		name			= _wrap_sqlite3_column_text(stmt, 5);
		invalidated		= sqlite3_column_int(		stmt, 6);
		sortColumn		= _wrap_sqlite3_column_text(stmt, 7); //NULL comes out as "", which is "no sort"
		sortDescending	= sqlite3_column_int(		stmt, 8);
	};

	runStatements("SELECT rFilter, generatedFilter, constructorJson, constructorR, revision, name, invalidated, sortColumn, sortDescending FROM Filters WHERE id = ?;", prepare, processRow);
}

void DatabaseInterface::filterSetSort(int filterIndex, const std::string & sortColumn, bool sortDescending)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterSetSort);
	runStatements("UPDATE Filters SET sortColumn=?, sortDescending=? WHERE id = ?;", [&](sqlite3_stmt * stmt)
	{
		//An empty name means the sort was removed: store NULL so "no sort" is recognizable in the file itself
		if(sortColumn.empty())
		{
			sqlite3_bind_null(stmt,	1);
			sqlite3_bind_null(stmt,	2);
		}
		else
		{
			sqlite3_bind_text(stmt, 1, sortColumn.c_str(),	sortColumn.length(),	SQLITE_TRANSIENT);
			sqlite3_bind_int (stmt, 2, sortDescending ? 1 : 0);
		}

		sqlite3_bind_int (stmt,	3, filterIndex);
	});
}

std::string DatabaseInterface::filterLoadErrorMsg(int filterIndex)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterLoadErrorMsg);
	std::string errorMsg;
	
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, filterIndex);
	};

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 1);
		errorMsg		= _wrap_sqlite3_column_text(stmt, 0);
	};

	runStatements("SELECT errorMsg FROM Filters WHERE id = ?;", prepare, processRow);
	
	return errorMsg;
}

void DatabaseInterface::filterUpdateErrorMsg(int filterIndex, const std::string & errorMsg)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterUpdateErrorMsg);
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_text(stmt, 1, errorMsg.c_str(),	errorMsg.length(),			SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	2, filterIndex);
	};

	runStatements("UPDATE Filters SET errorMsg=? WHERE id = ?;", prepare);
}

int DatabaseInterface::filterIncRevision(int filterIndex)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterIncRevision);
	transactionWriteBegin();

	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, filterIndex);
	};

				runStatements(	"UPDATE Filters SET revision=revision+1	WHERE id=?;", prepare);
	int rev =	runStatementsId("SELECT revision FROM Filters			WHERE id=?;", prepare);

	transactionWriteEnd();

	return rev;
}

int DatabaseInterface::filterGetRevision(int filterIndex)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterGetRevision);
	return runStatementsId("SELECT revision FROM Filters	WHERE id=?;", [&](sqlite3_stmt *stmt) { sqlite3_bind_int(stmt, 1, filterIndex); });
}

void DatabaseInterface::filterWrite(int filterId, const std::vector<bool> & values)
{
	JASPTIMER_SCOPE(DatabaseInterface::filterWrite);

	transactionWriteBegin();

	const int ds = filterGetDataSetId(filterId);
	if(ds != -1)
		_writeFilterBlocks(ds, filterId, values, (size_t)dataSetRowCount(ds));

	filterIncRevision(filterId);

	transactionWriteEnd();
}

int DatabaseInterface::columnInsert(int dataSetId, int index, const std::string & name, columnType colType, bool alterTable)
{
	intvec ids = columnsInsert(dataSetId, 1, index, name, colType, alterTable);
	return ids.front();
}

intvec DatabaseInterface::columnsInsert(int dataSetId, int count, int index, const std::string & name, columnType colType, bool alterTable)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnInsert);
	transactionWriteBegin();
	
	if(index == -1)	index = columnLastFreeIndex(dataSetId);
	else			columnIndexIncrements(dataSetId, index, count);

#ifdef SIR_LOG_A_LOT
	Log::log() << "columnIndex for insert: " << index << " and dataSet: " << dataSetId << std::endl;
#endif
	
	intvec ids;
	int curCol = 0;
	
	bindParametersType _bindParams =  [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt,	1, dataSetId);
		sqlite3_bind_text(stmt, 2, name.c_str(), name.length(), SQLITE_TRANSIENT);

		std::string colT = columnTypeToString(colType);
		sqlite3_bind_text(stmt, 3, colT.c_str(), colT.length(), SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	4, index+curCol++);
	};

	std::function<void(size_t,size_t, sqlite3_stmt*)> processRow = [&](size_t row, size_t rep, sqlite3_stmt * stmt)
	{
		assert(sqlite3_column_count(stmt) == 1);

		ids.push_back(sqlite3_column_int(stmt, 0));
	};
	
	_runStatementsRepeatedly("INSERT INTO Columns (dataSet, name, columnType, colIdx, analysisId) VALUES (?, ?, ?, ?, -1) RETURNING id;", [&](bindParametersType ** bindParams, size_t)
		{
			(*bindParams) = &_bindParams;
			
			return curCol < count;
		}, & processRow);
	

	// Value-table architecture: no ALTER TABLE needed. Values live in DataSet_<id>_Values.
	// The labels will be added separately later. so we disable bellow,
	
	// if(alterTable) //If not then via dataSetCreateTable
	// {
	// 	std::stringstream statement;
		
	// 	for(int id : ids)
	// 		statement	<< "ALTER TABLE " << dataSetName(dataSetId)
	// 					<< " ADD  "		<< columnBaseName(id)
	// 					<< " NUM  NULL;\n";
		
	// 	runStatements(statement.str());
	// }
	
	transactionWriteEnd();
	return ids;
}


void DatabaseInterface::dropLegacyWideTable(int dataSetId)
{
	JASPTIMER_SCOPE(DatabaseInterface::dropLegacyWideTable);
	if(dataSetId < 1)
		return;

	const std::string oldTable = dataSetName(dataSetId);
	if(tableExists(oldTable))
		runStatements("DROP TABLE " + oldTable + ";");
}

bool DatabaseInterface::dataSetHasSplitColumns(int dataSetId)
{
	if(dataSetId < 1)
		return false;

	const std::string oldTable = dataSetName(dataSetId);
	if(!tableExists(oldTable))
		return false;

	const int firstCol = runStatementsId(
		"SELECT id FROM Columns WHERE dataSet=? ORDER BY colIdx LIMIT 1;",
		[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, dataSetId); });
	if(firstCol < 1)
		return false;

	return tableHasColumn(oldTable, columnBaseName(firstCol, "DBL"))
		&& tableHasColumn(oldTable, columnBaseName(firstCol, "INT"));
}

void DatabaseInterface::dataSetCreateTable(DataSet * dataSet)
{
	const int id = dataSet->id();

	runStatements("CREATE TABLE IF NOT EXISTS " + columnBlocksTableName(id) +
			" (columnId INTEGER NOT NULL, blockNo INTEGER NOT NULL, n INTEGER NOT NULL, dbls BLOB, ints BLOB, strs BLOB, marks BLOB, PRIMARY KEY (columnId, blockNo)) WITHOUT ROWID;");
	runStatements("CREATE TABLE IF NOT EXISTS " + filterBlocksTableName(id) +
			" (filterId INTEGER NOT NULL, blockNo INTEGER NOT NULL, n INTEGER NOT NULL, bits BLOB, PRIMARY KEY (filterId, blockNo)) WITHOUT ROWID;");
	_clearBlocks(id);

	// The legacy value tables only exist for files written before the block schema. Deleting their rows keeps
	// the tables around (the old loader still reads them) but nothing here may assume they exist.
	if(tableExists(valuesTableName(id)))
		runStatements("DELETE FROM " + valuesTableName(id) + ";");
	if(tableExists(filterValuesTableName(id)))
		runStatements("DELETE FROM " + filterValuesTableName(id) + ";");
	runStatements("UPDATE DataSets SET rowCount=0 WHERE id=?;",
			[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, id); });
}

int DatabaseInterface::columnGetDataSetId(int columnId)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnGetDataSetId);
	return runStatementsId("SELECT dataSet from Columns WHERE id=" + std::to_string(columnId));
}

int	DatabaseInterface::columnLastFreeIndex(int dataSetId)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnLastFreeIndex);
	return 1 + runStatementsId("SELECT MAX(colIdx) from Columns WHERE dataSet=" + std::to_string(dataSetId) + ";");
}

void DatabaseInterface::columnIndexIncrements(int dataSetId, int index, int count)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnIndexIncrements);
	if(columnIdForIndex(dataSetId, index) != -1)
		runStatements("UPDATE Columns SET colIdx=colIdx+"+std::to_string(count)+ " WHERE dataSet=" + std::to_string(dataSetId) + " AND colIdx >= " + std::to_string(index) +";");
//Actually the following else is not necessary
//	else
//		throw std::runtime_error("columnIndexIncrements has a problem: index " + std::to_string(index) + " in dataSet " + std::to_string(dataSetId) + " already exists!");
}

void DatabaseInterface::columnIndexDecrements(int dataSetId, int index)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnIndexDecrements);
	if(columnIdForIndex(dataSetId, index) == -1)
		runStatements("UPDATE Columns SET colIdx=colIdx-1 WHERE dataSet=" + std::to_string(dataSetId) + " AND colIdx > " + std::to_string(index) +";");
}

int DatabaseInterface::columnIdForIndex(int dataSetId, int index)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnIdForIndex);
	return runStatementsId("SELECT id FROM Columns WHERE dataSet=? AND colIdx=?", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt,	1, dataSetId);
		sqlite3_bind_int(stmt,	2, index);
	});
}

int DatabaseInterface::columnIndexForId(int columnId)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnIndexForId);
	return runStatementsId("SELECT colIdx FROM Columns WHERE id=?", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt,	1, columnId);
	});
}

void DatabaseInterface::dataSetBatchedValuesUpdate(DataSet * data, Columns columns, std::function<void(float)> progressCallback)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetBatchedValuesUpdate);

	if(!data) return;
	if(columns.empty()) columns = data->columns();

	transactionWriteBegin();

	const int ds = data->id();
	size_t writtenRowCount = data->rowCount();
	for(Column * col : columns)
		writtenRowCount = std::max(writtenRowCount, (size_t)col->rowCount());

	const size_t totalCols = columns.size();
	size_t doneCols = 0;
	for(Column * col : columns)
	{
		_writeColumnBlocks(ds, col, (size_t)col->rowCount());
		doneCols++;
		if(totalCols)
			progressCallback(0.9f * float(doneCols) / float(totalCols));
	}

	if(data->defaultFilter() && data->defaultFilter()->id() > 0)
		_writeFilterBlocks(ds, data->defaultFilter()->id(), data->defaultFilter()->filtered(), writtenRowCount);

	runStatements("UPDATE DataSets SET rowCount=? WHERE id=?;", [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int64(stmt, 1, (int64_t)writtenRowCount);
		sqlite3_bind_int(stmt,   2, ds);
	});

	progressCallback(1.0f);

	transactionWriteEnd();
}

void DatabaseInterface::dataSetBatchedValuesUpdate(DataSet * data, std::function<void(float)> progressCallback)
{
	dataSetBatchedValuesUpdate(data, data ? data->columns() : Columns(), progressCallback);
}

void DatabaseInterface::dataSetBatchedValuesLoad(DataSet *data, std::function<void(float)> progressCallback)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetBatchedValuesLoad);

	if(!data) return;

	if(data->defaultFilter()->id() == -1)
		data->defaultFilter()->setId(dataSetGetDefaultFilter(data->id()));

	if(data->columns().size() == 0)
		return;

	transactionReadBegin();

	const int    ds   = data->id();
	const size_t rows = data->rowCount();
	const size_t total = data->columns().size();
	size_t done = 0;

	for(Column * col : data->columns())
	{
		_readColumnBlocks(ds, col, rows);
		//Storage v2: a quoted string in a date/datetime/currency column crystallizes into its
		//canonical number on load (promotion), so the next write stores the marked form.
		col->_promoteStoredStringsAfterLoad();
		done++;
		if(total)
			progressCallback(float(done) / float(total));
	}

	transactionReadEnd();
}

void DatabaseInterface::dataSetBatchedLabelsLoad(DataSet *data, std::function<void (float)> progressCallback)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetBatchedLabelsLoad);

	if(data->columns().size() == 0)
		return;

	transactionReadBegin();
	
	//Set up some functions and such for concurrent loading:
	std::mutex	progressMutex;
	size_t 		totalCols	= data->columnCount(), // for progressbar
				progressCol = 0,
				lastCol		= 0;
	
	
	std::function<void(float)> localProgressBar = [&progressMutex, &progressCol, &totalCols, &lastCol, &progressCallback](int rows)
	{
		progressMutex.lock();
		progressCol += rows;
		
		const size_t rowPercent = std::max(1, int(totalCols) / 100);
		
		if(progressCol - lastCol > rowPercent || progressCol >= totalCols - 1)
		{
			progressCallback(float(progressCol) / float(totalCols));
			lastCol = progressCol;
		}
		progressMutex.unlock();
	};
	
	auto loadBatchOfColumns = [this, data, &localProgressBar](Columns group, size_t groupNum)
	{
		labelsLoad(group);
		localProgressBar(groupNum);
	};
	
	//Ok, split up columns into some groups so we can use multiple threads
	Columns columnsWithLabels;
	std::copy_if(data->columns().begin(), data->columns().end(), std::back_inserter(columnsWithLabels), 
				 [](Column * col){return col->hasLabels();});
	
	if(columnsWithLabels.size() == 0)
	{
		transactionReadEnd();
		return;
	}
		
	
	size_t	groupCount	= std::max((unsigned int)1, std::thread::hardware_concurrency()),
			groupSize	= columnsWithLabels.size() / groupCount,
			groupSize0	= columnsWithLabels.size() - groupSize * (groupCount-1);
			

	std::vector<std::thread>	threads;
	
	size_t	curCol	= 0,
			nextEnd = groupSize0;
	
	for(size_t group=0; group < groupCount; group++)
	{
		Columns cols;
		for(; curCol < nextEnd; curCol++)
			cols.push_back(columnsWithLabels[curCol]);
		
		
		threads.push_back(std::thread([cols, group, &loadBatchOfColumns]()
		{
			loadBatchOfColumns(cols, group);
		}));
		
		nextEnd += groupSize;
	}
	
	for(std::thread & t : threads)
		t.join();
		
	transactionReadEnd();
}

void DatabaseInterface::columnSetValues(int columnId, const intvec &ints)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetValues ints);
	transactionWriteBegin();

	const int ds = columnGetDataSetId(columnId);
	_writeColumnBlocks(ds, columnId, true, false, false, ints, doublevec(), stringvec(), std::vector<ValueMarker>(), ints.size());
	_ensureRowCountAtLeast(ds, ints.size());

	transactionWriteEnd();
}

void DatabaseInterface::columnSetValues(int columnId, const doublevec &dbls, const stringvec &strs, const std::vector<ValueMarker> &markers)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetValues dbls);
	transactionWriteBegin();

	const int ds = columnGetDataSetId(columnId);
	std::string colType;
	runStatements("SELECT columnType FROM Columns WHERE id=?;", [&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, columnId); },
		[&](size_t, sqlite3_stmt *stmt){ colType = _wrap_sqlite3_column_text(stmt, 0); });
	const bool text = colType == "nominalText";
	bool includeStrs = !text;
	if(includeStrs)
	{
		includeStrs = false;
		for(const std::string & s : strs)
			if(!s.empty()) { includeStrs = true; break; }
	}

	_writeColumnBlocks(ds, columnId, false, text, includeStrs, intvec(), dbls, strs, markers, dbls.size());
	_ensureRowCountAtLeast(ds, dbls.size());

	transactionWriteEnd();
}

void DatabaseInterface::columnSetValue(int columnId, size_t row, int valueInt)
{
	const int ds = columnGetDataSetId(columnId);
	transactionWriteBegin();
	_ensureRowCountAtLeast(ds, row + 1);	// the block must be allowed to grow to row+1 before we write into it
	_setColumnBlockValue(ds, columnId, row, true, false, valueInt, 0.0, std::string(), ValueMarker::Plain);
	transactionWriteEnd();
}

void DatabaseInterface::columnSetValue(int columnId, size_t row, double valueDbl, const std::string & valueStr, ValueMarker marker)
{
	const int ds = columnGetDataSetId(columnId);
	std::string colType;
	runStatements("SELECT columnType FROM Columns WHERE id=?;", [&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, columnId); },
		[&](size_t, sqlite3_stmt *stmt){ colType = _wrap_sqlite3_column_text(stmt, 0); });
	transactionWriteBegin();
	_ensureRowCountAtLeast(ds, row + 1);	// the block must be allowed to grow to row+1 before we write into it
	_setColumnBlockValue(ds, columnId, row, false, colType == "nominalText", 0, valueDbl, valueStr, marker);
	transactionWriteEnd();
}

void DatabaseInterface::_doubleTroubleBinder(sqlite3_stmt * stmt, int param, double dbl, ValueMarker marker)
{
	JASPTIMER_SCOPE(DatabaseInterface::_doubleTroubleBinder);
	
	if(std::isnan(dbl)	|| std::isinf(dbl))
	{
		const std::string storeThis = dbDblToString(std::isnan(dbl) ? dbDbl::nan : dbl < 0 ? dbDbl::neg_inf : dbDbl::inf);
		sqlite3_bind_text(stmt, param, storeThis.c_str(), storeThis.size(), SQLITE_TRANSIENT);
	}
	else if(marker == ValueMarker::Days) ///< storage v2: days since 1970-01-01 spelled `##N##`
	{
		const std::string storeThis = "##" + _dbDoubleToMaxPrecC(dbl) + "##";
		sqlite3_bind_text(stmt, param, storeThis.c_str(), storeThis.size(), SQLITE_TRANSIENT);
	}
	else if(marker == ValueMarker::Seconds) ///< storage v2: epoch seconds UTC spelled `#N#`
	{
		const std::string storeThis = "#" + _dbDoubleToMaxPrecC(dbl) + "#";
		sqlite3_bind_text(stmt, param, storeThis.c_str(), storeThis.size(), SQLITE_TRANSIENT);
	}
	else
		sqlite3_bind_double(stmt, param, dbl);
}

double DatabaseInterface::_doubleTroubleReader(sqlite3_stmt * stmt, int colI, std::string * textReturn, ValueMarker * markerReturn)
{	
	JASPTIMER_SCOPE(DatabaseInterface::_doubleTroubleReader);

	if(markerReturn)
		*markerReturn = ValueMarker::Plain;
	
	if(textReturn)
		*textReturn = "";
	
	//Storage v2 fast path: REAL/INTEGER cells are finite plain doubles by construction (the binder
	//never binds NaN/Inf as doubles, and sqlite stores integral reals of a NUMERIC column as
	//INTEGER), so skip the stringification entirely.
	const int cellType = sqlite3_column_type(stmt, colI);
	
	if(cellType == SQLITE_FLOAT || cellType == SQLITE_INTEGER)
		return sqlite3_column_double(stmt, colI);
	
	const std::string strVal = _wrap_sqlite3_column_text(stmt, colI);
	
	if(!strVal.empty())
	{
		JASPTIMER_SCOPE(DatabaseInterface::_doubleTroubleReader-TRY);
		
		//Optimization:
		static const std::string _inf		= dbDblToString(dbDbl::inf);
		static const std::string _neg_inf	= dbDblToString(dbDbl::neg_inf);
		static const std::string _nan		= dbDblToString(dbDbl::nan);
		
		if(strVal == _inf)				return std::numeric_limits<double>::infinity();
		else if(strVal == _neg_inf)		return -1 * std::numeric_limits<double>::infinity();
		else if(strVal == _nan)			return EmptyValues::missingValueDouble;
		
		//A database that predates the self-describing cells (storage v2) is read exactly the way its
		//writer spelled it: no marker interpretation and no quote-stripping - a legacy string "#123#"
		//is the string it always was (storage v2). The one-time re-encode after the full workspace
		//load re-spells every cell through the storage-v2 writer, after which markers read normally.
		if(_legacyCellReading)
		{
			double dbl = EmptyValues::missingValueDouble;
			
			if(ColumnUtils::getDoubleValue(strVal, dbl, false))
				return dbl;		// we can return the double because the textReturn is already set to empty
			
			if(textReturn)
				*textReturn = strVal;
			
			return EmptyValues::missingValueDouble;
		}
		
		//Storage v2: the self-describing markers. The payload must parse in the C
		//locale, else the whole cell falls back to being plain text (corrupt-marker protection).
		std::string payload;
		const ValueMarker marker = _dbMarkerPayload(strVal, payload);
		
		if(marker != ValueMarker::Plain)
		{
			double marked = EmptyValues::missingValueDouble;
			
			if(ColumnUtils::getDoubleValue(payload, marked, false))
			{
				if(markerReturn)	*markerReturn = marker;
				return marked;
			}
		}
		
		//A quoted string (written by the storage-v2 writer): strip only the outer quotes, then
		//attempt the double-parse on the content - the locale-change scenario, where a number
		//written by a locale JASP no longer uses must still read as that number.
		std::string unquoted;
		
		if(_dbUnquoteString(strVal, unquoted))
		{
			double fromQuote = EmptyValues::missingValueDouble;
			
			if(ColumnUtils::getDoubleValue(unquoted, fromQuote, false) && !std::isnan(fromQuote))
				return fromQuote;		// we can return the double because the textReturn is already set to empty
			
			if(textReturn)
				*textReturn = unquoted;
			
			return EmptyValues::missingValueDouble;
		}
	}
	
	double dbl = EmptyValues::missingValueDouble;
	
	if(ColumnUtils::getDoubleValue(strVal, dbl, false)) //Never use the locale of the user here, the database is always written in the C-locale
		return dbl;		// we can return the double because the textReturn is already set to empty
	
	if(textReturn)
		*textReturn = strVal;
	
	return EmptyValues::missingValueDouble;
}

size_t DatabaseInterface::columnGetLabelCount(int columnId)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnGetLabelCount);
	
	size_t out;

	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, columnId);
	};

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 1);
		out = sqlite3_column_int(stmt, 0);

	};

	runStatements("SELECT COUNT(id) FROM Labels WHERE columnId = ?;", prepare, processRow);

	return out;
}


void DatabaseInterface::columnGetValues(int columnId, intvec & ints, const std::string & postFix)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnGetValues);
	transactionReadBegin();

	const int ds = columnGetDataSetId(columnId);
	const size_t rows = dataSetRowCount(ds);

	ints.assign(rows, EmptyValues::missingValueInteger);

	if(!postFix.empty())
	{
		const std::string oldTable = dataSetName(ds);
		const std::string oldCol   = columnBaseName(columnId, postFix);
		if(tableExists(oldTable) && tableHasColumn(oldTable, oldCol))
			runStatements("SELECT " + oldCol + " FROM " + oldTable + " ORDER BY rowNumber;",
				[](sqlite3_stmt *){},
				[&](size_t row, sqlite3_stmt *stmt) {
					if(row < ints.size() && sqlite3_column_type(stmt, 0) != SQLITE_NULL)
						ints[row] = sqlite3_column_int(stmt, 0);
				});

		transactionReadEnd();
		return;
	}

	runStatements("SELECT blockNo, n, ints FROM " + columnBlocksTableName(ds) +
		" WHERE columnId=? AND blockNo<? ORDER BY blockNo;",
		[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, columnId); sqlite3_bind_int64(stmt, 2, (int64_t)((rows + BLOCK_ROWS - 1) / BLOCK_ROWS)); },
		[&](size_t, sqlite3_stmt *stmt) {
			const size_t blockNo = (size_t)sqlite3_column_int(stmt, 0);
			const int    n       = sqlite3_column_int(stmt, 1);
			const int  * v       = (const int *)sqlite3_column_blob(stmt, 2);
			const size_t base    = blockNo * BLOCK_ROWS;
			if(!v) return;
			for(int i = 0; i < n && base + i < ints.size(); i++)
				ints[base + i] = v[i];
		});

	transactionReadEnd();
}

void DatabaseInterface::columnGetValues(int columnId, doublevec &dbls, stringvec &strs, const std::string & postFix)
{
	std::vector<ValueMarker> markersUnused;
	columnGetValues(columnId, dbls, strs, markersUnused, postFix);
}

void DatabaseInterface::columnGetValues(int columnId, doublevec &dbls, stringvec &strs, std::vector<ValueMarker> &markers, const std::string & postFix)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnGetValues);
	transactionReadBegin();

	const int ds = columnGetDataSetId(columnId);
	const size_t rows = dataSetRowCount(ds);

	dbls.assign(rows, EmptyValues::missingValueDouble);
	strs.assign(rows, "");
	markers.assign(rows, ValueMarker::Plain);

	//Storage-v2 folding of numeric-looking text cells only makes sense for numeric columns: a
	//nominal/nominalText column must keep a text cell "123" as text.
	std::string colTypeStr;
	runStatements("SELECT columnType FROM Columns WHERE id=?;", [&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, columnId); },
		[&](size_t, sqlite3_stmt * stmt){ colTypeStr = _wrap_sqlite3_column_text(stmt, 0); });
	const bool foldNumbers = columnTypeStoresNumbers(colTypeStr.empty() ? columnType::unknown : columnTypeFromString(colTypeStr));

	if(!postFix.empty())
	{
		const std::string oldTable = dataSetName(ds);
		const std::string oldCol   = columnBaseName(columnId, postFix);
		if(tableExists(oldTable) && tableHasColumn(oldTable, oldCol))
			runStatements("SELECT " + oldCol + " FROM " + oldTable + " ORDER BY rowNumber;",
				[](sqlite3_stmt *){},
				[&](size_t row, sqlite3_stmt *stmt) {
					if(row >= dbls.size()) return;
					std::string  s;
					ValueMarker  m = ValueMarker::Plain;
					double d = _doubleTroubleReader(stmt, 0, &s, &m);
					const std::string raw = _wrap_sqlite3_column_text(stmt, 0);
					dbls[row]    = d;
					strs[row]    = !std::isnan(d) ? "" : (s.empty() ? raw : s);
					markers[row] = m;
				});

		transactionReadEnd();
		return;
	}

	runStatements("SELECT blockNo, n, dbls, ints, strs, marks FROM " + columnBlocksTableName(ds) +
		" WHERE columnId=? AND blockNo<? ORDER BY blockNo;",
		[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, columnId); sqlite3_bind_int64(stmt, 2, (int64_t)((rows + BLOCK_ROWS - 1) / BLOCK_ROWS)); },
		[&](size_t, sqlite3_stmt *stmt) {
			const size_t blockNo = (size_t)sqlite3_column_int(stmt, 0);
			const int    n       = sqlite3_column_int(stmt, 1);
			const size_t base    = blockNo * BLOCK_ROWS;
			if(base >= rows || n <= 0) return;
			const double * d = (const double *)sqlite3_column_blob(stmt, 2);
			if(d)
				for(int i = 0; i < n && base + i < dbls.size(); i++)
					dbls[base + i] = d[i];
			const unsigned char * s = (const unsigned char *)sqlite3_column_blob(stmt, 4);
			if(s)
			{
				decodeStrings(s, sqlite3_column_bytes(stmt, 4), base, std::min<size_t>(n, rows - base), strs);
				if(foldNumbers)
					foldNumericStringsInBlock(dbls, strs, base, n);
			}
			const unsigned char * m = (const unsigned char *)sqlite3_column_blob(stmt, 5);
			if(m)
				for(int i = 0; i < n && base + i < markers.size(); i++)
					markers[base + i] = ValueMarker(m[i]);
		});

	transactionReadEnd();
}

std::string DatabaseInterface::columnBaseName(int columnId,	const std::string & postFix) const
{
	return "Column_"  + std::to_string(columnId) + (postFix.empty() ? "" : "_" + postFix);
}

std::string DatabaseInterface::dataSetName(int dataSetId) const
{
	assert(dataSetId > -1);
	return "DataSet_"  + std::to_string(dataSetId);
}

int DatabaseInterface::dataSetIncRevision(int dataSetId)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetIncRevision);
	transactionWriteBegin();

	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, dataSetId);
	};

				runStatements(	"UPDATE DataSets SET revision=revision+1	WHERE id=?;", prepare);
	int rev =	runStatementsId("SELECT revision FROM DataSets				WHERE id=?;", prepare);

	transactionWriteEnd();

	return rev;
}

int DatabaseInterface::dataSetGetRevision(int dataSetId)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetGetRevision);
	return runStatementsId("SELECT revision FROM DataSets WHERE id=?;", [&](sqlite3_stmt *stmt) { sqlite3_bind_int(stmt, 1, dataSetId); });
}

int DatabaseInterface::dataSetGetDefaultFilter(int dataSetId)
{
	const std::string name = DEFAULT_FILTER_NAME;

	return runStatementsId(
				"SELECT id FROM Filters WHERE dataSet=? AND name=?;", 
				[&](sqlite3_stmt *stmt) 
				{ 
					sqlite3_bind_int( stmt, 1, dataSetId); 
					sqlite3_bind_text(stmt, 2, name.c_str(), name.length(), SQLITE_TRANSIENT);
				}
			);
}

intset DatabaseInterface::dataSetGetFilters(int dataSetId)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetGetFilters);
	intset ints;
			
	runStatements(
				"SELECT id FROM Filters WHERE dataSet=?;", 
				[&](sqlite3_stmt *stmt) { sqlite3_bind_int(stmt, 1, dataSetId); },
				[&](size_t row, sqlite3_stmt * stmt){ ints.insert( sqlite3_column_int(stmt, 0)); });
	
	return ints;
}

stringset DatabaseInterface::dataSetFilterNames(int dataSetId)
{
	stringset filterNames;

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 1);

		filterNames.insert(_wrap_sqlite3_column_text(stmt, 0));

	};
	
	runStatements("SELECT name FROM Filters WHERE dataSet=?;", [&](sqlite3_stmt *stmt) { sqlite3_bind_int(stmt, 1, dataSetId); }, processRow);
	
	return filterNames;
}

std::string DatabaseInterface::filterTableName(int filterIndex) const
{
	JASPTIMER_SCOPE(DatabaseInterface::filterName);
	return "Filter_"  + std::to_string(filterIndex);
}


void DatabaseInterface::columnDelete(int columnId, bool cleanUpRest)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnDelete);
	transactionWriteBegin();

	const int dataSetId		= columnGetDataSetId(columnId);
	const int columnIndex	= cleanUpRest ? columnIndexForId(columnId) : -1;

	runStatements("DELETE FROM " + columnBlocksTableName(dataSetId) + " WHERE columnId=?;",
		[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, columnId); });
	if(tableExists(valuesTableName(dataSetId)))
		runStatements("DELETE FROM " + valuesTableName(dataSetId) + " WHERE columnId=?;",
			[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, columnId); });
	runStatements("DELETE FROM Labels WHERE columnId=?;",
		[&](sqlite3_stmt *stmt){ sqlite3_bind_int(stmt, 1, columnId); });
	runStatements("DELETE FROM Columns WHERE dataSet=? AND id=?;", [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, dataSetId);
		sqlite3_bind_int(stmt, 2, columnId);
	});

	if(cleanUpRest)
		columnIndexDecrements(dataSetId, columnIndex);

	transactionWriteEnd();
}

void DatabaseInterface::columnSetType(int columnId, columnType colType)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetType);
	std::string colT = columnTypeToString(colType);
	runStatements("UPDATE Columns SET columnType=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_text(stmt, 1, colT.c_str(), colT.length(), SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	2, columnId);
	});
}

void DatabaseInterface::columnSetAutoSort(int columnId, bool sort)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetAutoSort);
	runStatements("UPDATE Columns SET autoSortByValue=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt,	1,	sort);
		sqlite3_bind_int(stmt,	2,	columnId);
	});
}

void DatabaseInterface::columnSetHasLabels(int columnId, bool hasLabels)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetHasLabels);
	runStatements("UPDATE Columns SET hasLabels=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt,	1,	hasLabels);
		sqlite3_bind_int(stmt,	2,	columnId);
	});
}

void DatabaseInterface::columnSetInvalidated(int columnId, bool invalidated)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetInvalidated);
	runStatements("UPDATE Columns SET invalidated=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt,	1,	invalidated);
		sqlite3_bind_int(stmt,	2,	columnId);
	});
}

void DatabaseInterface::columnSetDropLevels(int columnId, int dropLevels)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetDropLevels);
	runStatements("UPDATE Columns SET dropLevels=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt,	1,	dropLevels);
		sqlite3_bind_int(stmt,	2,	columnId);
	});
}

void DatabaseInterface::columnSetIndex(int columnId, int index)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetIndex);

	runStatements("UPDATE Columns SET colIdx=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt,	1, index);
		sqlite3_bind_int(stmt,	2, columnId);
	});
}

int DatabaseInterface::columnIncRevision(int columnId)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnIncRevision);
	transactionWriteBegin();

	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, columnId);
	};

				runStatements(	"UPDATE Columns SET revision=revision+1	WHERE id=?;", prepare);
	int rev =	runStatementsId("SELECT revision FROM Columns			WHERE id=?;", prepare);

	transactionWriteEnd();

	return rev;
}

int DatabaseInterface::columnGetRevision(int columnId)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnGetRevision);
	return runStatementsId("SELECT revision FROM Columns WHERE id=?;", [&](sqlite3_stmt *stmt) { sqlite3_bind_int(stmt, 1, columnId); });
}


void DatabaseInterface::columnSetName(int columnId, const std::string &name)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetName);
	runStatements("UPDATE Columns SET name=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_text(stmt, 1, name.c_str(), name.length(), SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	2, columnId);
	});
}

void DatabaseInterface::columnSetTitle(int columnId, const std::string & title)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetTitle);
	runStatements("UPDATE Columns SET title=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_text(stmt, 1, title.c_str(), title.length(), SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	2, columnId);
	});
}

void DatabaseInterface::columnSetEmptyVals(int columnId, const std::string & emptyValsJson)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetTitle);
	runStatements("UPDATE Columns SET emptyValuesJson=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_text(stmt, 1, emptyValsJson.c_str(), emptyValsJson.length(), SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	2, columnId);
	});
}

void DatabaseInterface::columnSetDescription(int columnId, const std::string & description)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetDescription);
	runStatements("UPDATE Columns SET description=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_text(stmt, 1, description.c_str(), description.length(), SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	2, columnId);
	});
}

void DatabaseInterface::columnSetDisplayWidth(int columnId, int displayWidth)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetDisplayWidth);
	runStatements("UPDATE Columns SET displayWidth=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt,	1, displayWidth);
		sqlite3_bind_int(stmt,	2, columnId);
	});
}

void DatabaseInterface::columnSetComputeFilter(int columnId, const std::string &filter)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetComputeFilter);
	runStatements("UPDATE Columns SET computeFilter=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_text(stmt, 1, filter.c_str(), filter.length(), SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	2, columnId);
	});
}

void DatabaseInterface::columnSetComputedInfo(int columnId, int analysisId, bool invalidated, computedColumnType codeType, const std::string & rCode, const std::string & error, const std::string & constructorJsonStr, const std::string & computeFilter)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetComputedInfo);

	runStatements("UPDATE Columns SET invalidated=?, codeType=?, rCode=?, error=?, constructorJson=?, analysisId=?, computeFilter=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		std::string codeT = computedColumnTypeToString(codeType);

		sqlite3_bind_int(stmt,  1, int(invalidated));
		sqlite3_bind_text(stmt, 2, codeT.c_str(),				codeT.length(),					SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 3, rCode.c_str(),				rCode.length(),					SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 4, error.c_str(),				error.length(),					SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 5, constructorJsonStr.c_str(),	constructorJsonStr.length(),	SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,  6, analysisId);
		sqlite3_bind_text(stmt, 7, computeFilter.c_str(),		computeFilter.length(),			SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,  8, columnId);
	});
}

void DatabaseInterface::columnSetCurrencyCode(int columnId, const std::string & currencyCode)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetCurrencyCode);
	runStatements("UPDATE Columns SET currencyCode=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_text(stmt,	1, currencyCode.c_str(), currencyCode.length(), SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	2, columnId);
	});
}

void DatabaseInterface::columnSetTimezone(int columnId, const std::string & timezone)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnSetTimezone);
	runStatements("UPDATE Columns SET timezone=? WHERE id=?;", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_text(stmt,	1, timezone.c_str(), timezone.length(), SQLITE_TRANSIENT);
		sqlite3_bind_int(stmt,	2, columnId);
	});
}

void DatabaseInterface::columnGetBasicInfo(int columnId, std::string &name, std::string &title, std::string &description, columnType &colType, int & revision, Json::Value & emptyValuesJson, bool & autoSort, int & dropLevels, bool & hasLabels, int & displayWidth, std::string & currencyCode, std::string & timezone)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnGetBasicInfo);
	
	emptyValuesJson = Json::nullValue;
	
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, columnId);
	};
	
	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 12);
					name			= _wrap_sqlite3_column_text(stmt, 0);
					title			= _wrap_sqlite3_column_text(stmt, 1);
					description		= _wrap_sqlite3_column_text(stmt, 2);
		std::string colTypeStr		= _wrap_sqlite3_column_text(stmt, 3);
					revision		= sqlite3_column_int(		stmt, 4);
		std::string	emptyValuesStr	= _wrap_sqlite3_column_text(stmt, 5);
					autoSort		= sqlite3_column_int(		stmt, 6);
					dropLevels		= sqlite3_column_int(		stmt, 7);
					hasLabels		= sqlite3_column_int(		stmt, 8);
					displayWidth	= sqlite3_column_int(		stmt, 9); //NULL comes out as 0, which means "auto" just like -1
					currencyCode	= _wrap_sqlite3_column_text(stmt, 10);
					timezone		= _wrap_sqlite3_column_text(stmt, 11);
					

		colType = colTypeStr.empty() ? columnType::unknown : columnTypeFromString(colTypeStr);
		
		if(colType == columnType::nominalText)
			colType = columnType::nominal;
		
		Json::Reader().parse(emptyValuesStr, emptyValuesJson);
	};

	runStatements("SELECT name, title, description, columnType, revision, emptyValuesJson, autoSortByValue, dropLevels, hasLabels, displayWidth, currencyCode, timezone FROM Columns WHERE id = ?;", prepare, processRow);
}


std::string DatabaseInterface::_wrap_sqlite3_column_text(sqlite3_stmt * stmt, int iCol)
{
	JASPTIMER_SCOPE(DatabaseInterface::_wrap_sqlite3_column_text);
	const unsigned char * col = sqlite3_column_text(stmt,	iCol);
	
	return !col ? "" : std::string(reinterpret_cast<const char*>(col));	
}

void DatabaseInterface::columnGetComputedInfo(int columnId, int &analysisId, bool &invalidated, computedColumnType &codeType, std::string &rCode, std::string &error, Json::Value &constructorJson, std::string & computeFilter)
{
	JASPTIMER_SCOPE(DatabaseInterface::columnGetComputedInfo);

	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, columnId);
	};

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 7);

					invalidated			= sqlite3_column_int(		stmt,	0);
		std::string codeTypeStr			= _wrap_sqlite3_column_text(stmt,	1);
					rCode				= _wrap_sqlite3_column_text(stmt,	2);
					error				= _wrap_sqlite3_column_text(stmt,	3);
		std::string constructorJsonStr	= _wrap_sqlite3_column_text(stmt,	4);
					analysisId			= sqlite3_column_int(		stmt,	5);
					computeFilter		= _wrap_sqlite3_column_text(stmt,	6);

		codeType = computedColumnType::notComputed;
		if (!codeTypeStr.empty())
		{
			try { codeType = computedColumnTypeFromString(codeTypeStr); }
			catch(...) {}
		}

		constructorJson = Json::objectValue;
		Json::Reader().parse(constructorJsonStr, constructorJson);
	};

	runStatements("SELECT invalidated, codeType, rCode, error, constructorJson, analysisId, computeFilter FROM Columns WHERE id = ?;", prepare, processRow);
}

void DatabaseInterface::labelsClear(int columnId)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelsClear);
	runStatements("DELETE FROM Labels WHERE columnId = ?;", [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt,	1, columnId);
	});
}

bool DatabaseInterface::labelExists(int	columnId, int intsId)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelExists);
	return -1 != runStatementsId("SELECT id FROM Labels WHERE columnId = ? and value = ?;", [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt,	1, columnId);
		sqlite3_bind_int(stmt,  2, intsId);
	});
}

intset DatabaseInterface::labelsExisting(int columnId)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelsExisting);
	intset ints;
			
	runStatements(
				"SELECT value FROM Labels WHERE columnId = ?;", 
				[&](sqlite3_stmt *stmt) { sqlite3_bind_int(stmt, 1, columnId); },
				[&](size_t row, sqlite3_stmt * stmt){ ints.insert( sqlite3_column_int(stmt, 0)); });
	
	return ints;
}

int DatabaseInterface::labelAdd(int columnId, int value, const std::string & label, bool filterAllows, const	std::string & description, const std::string & originalValueJson, int marker)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelAdd);
	return runStatementsId("INSERT INTO Labels (columnId, value, label, filterAllows, description, originalValueJson, marker) "
						   "VALUES (?, ?, ?, ?, ?, ?, ?) RETURNING rowid;", [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int( stmt,	1, columnId);
		sqlite3_bind_int( stmt,	2, value);
		sqlite3_bind_text(stmt, 3, label.c_str(),				label.length(),				SQLITE_TRANSIENT);
		sqlite3_bind_int( stmt,	4, filterAllows);
		sqlite3_bind_text(stmt, 5, description.c_str(),			description.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 6, originalValueJson.c_str(),	originalValueJson.length(),	SQLITE_TRANSIENT);
		sqlite3_bind_int( stmt,	7, marker);
	});
}

void DatabaseInterface::labelSet(int id, int columnId, int value, const std::string & label, bool filterAllows, const	std::string & description, const std::string & originalValueJson, bool userAdded, int marker)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelSet);
	runStatements("UPDATE Labels SET columnId=?, value=?, label=?, filterAllows=?, description=?, originalValueJson=?, userAdded=?, marker=? "
						   "WHERE id = ?;", [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int( stmt,	1, columnId);
		sqlite3_bind_int( stmt,	2, value);
		sqlite3_bind_text(stmt, 3, label.c_str(),				label.length(),					SQLITE_TRANSIENT);
		sqlite3_bind_int( stmt,	4, filterAllows);
		sqlite3_bind_text(stmt, 5, description.c_str(),			description.length(),			SQLITE_TRANSIENT);
		sqlite3_bind_text(stmt, 6, originalValueJson.c_str(),	originalValueJson.length(),		SQLITE_TRANSIENT);
		sqlite3_bind_int( stmt,	7, userAdded);
		sqlite3_bind_int( stmt,	8, marker);
		sqlite3_bind_int( stmt,	9, id);
	});
}

void DatabaseInterface::labelDelete(int id)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelDelete);
	runStatements("DELETE FROM Labels WHERE id = ?;", [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int( stmt,	1, id);
	});
}

void DatabaseInterface::labelLoad(int id, int & columnId, int & value, std::string & label, bool & filterAllows, std::string & description, std::string & originalValueJson, int & order, bool & userAdded, int & marker)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelLoad);
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, id);
	};

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 9);

					columnId			= sqlite3_column_int(stmt,			0);
					value				= sqlite3_column_int(stmt,			1);
					label				= _wrap_sqlite3_column_text(stmt,	2);
					order				= sqlite3_column_int(stmt,			3);
					filterAllows		= sqlite3_column_int(stmt,			4);
					description			= _wrap_sqlite3_column_text(stmt,	5);
					originalValueJson	= _wrap_sqlite3_column_text(stmt,	6);
					userAdded			= sqlite3_column_int(stmt,			7);
					marker				= sqlite3_column_int(stmt,			8);

	};

	runStatements("SELECT columnId, value, label, ordering, filterAllows, description, originalValueJson, userAdded, marker FROM Labels WHERE id = ?;", prepare, processRow);
}

void DatabaseInterface::labelsSetOrder(const intintmap & orderPerDbId)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelsSetOrder);
	
	auto iter = orderPerDbId.begin();
	if(iter == orderPerDbId.end())
		return;
	
	transactionWriteBegin();
	
	bindParametersType _bindParams = [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt, 1, iter->second);
		sqlite3_bind_int(stmt, 2, iter->first);
		iter++;
	};

	_runStatementsRepeatedly("UPDATE Labels SET ordering=? WHERE id=?", [&](bindParametersType ** bindParams, size_t)
	{
		(*bindParams) = &_bindParams;
				
		return iter != orderPerDbId.end();
	});


	transactionWriteEnd();
}

void DatabaseInterface::labelSetOrder(int id, int order)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelSetOrder);
	transactionWriteBegin();

	runStatements("UPDATE Labels SET ordering=? WHERE id=?", [&](sqlite3_stmt * stmt)
	{
		sqlite3_bind_int(stmt, 1, order);
		sqlite3_bind_int(stmt, 2, id);
	});

	transactionWriteEnd();
}


void DatabaseInterface::labelsLoad(Column * column)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelsLoad);
	
	transactionReadBegin();
	
	column->beginBatchedLabelsDB();
	
	int labelsSize = 0;

	column->_resetLabelValueMap();
	
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt, 1, column->id());
	};
	
	Json::Reader reader;

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 8);

		int			id						= sqlite3_column_int(stmt,			0);
		int			value					= sqlite3_column_int(stmt,			1);
		std::string	label					= _wrap_sqlite3_column_text(stmt,	2);
		int			order					= sqlite3_column_int(stmt,			3);
		bool		filterAllows			= sqlite3_column_int(stmt,			4);
		std::string	description				= _wrap_sqlite3_column_text(stmt,	5);
		std::string	originalValueJsonStr	= _wrap_sqlite3_column_text(stmt,	6);
		int			marker					= sqlite3_column_int(stmt,			7);

		Json::Value originalValueJson;

		reader.parse(originalValueJsonStr, originalValueJson);

		if (originalValueJson.isNull() && !originalValueJsonStr.empty())
			originalValueJson = originalValueJsonStr; // For backward compatibility: in some JASP files the originalValueJson is not a json string but just the original string.

		column->labelsSet(labelsSize++,	value, label, filterAllows, description, originalValueJson, order, id, ValueMarker(marker));
	};

	runStatements("SELECT id, value, label, ordering, filterAllows, description, originalValueJson, marker FROM Labels WHERE columnId = ? ORDER BY ordering;", prepare, processRow);

	column->labelsShrinkOnlyToSize(labelsSize);
	 
	column->endBatchedLabelsDB(false);
	
	transactionReadEnd();
}

void DatabaseInterface::labelsLoad(const Columns &columns)//, std::function<void (float)> progressCallback)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelsLoad);
	
	transactionReadBegin();
	
	std::map<int,Column*>	localColMap;
	intintmap				labelsPerCol;
	std::stringstream		statement;
	
	statement << "SELECT id, value, label, ordering, filterAllows, description, originalValueJson, marker, columnId FROM Labels WHERE columnId IN (";
	
	for(Column * column : columns)
	{
		column->beginBatchedLabelsDB();
		
		if(localColMap.size() > 0)
			statement << ", ";
		statement << column->id();
		
		localColMap [column->id()] = column;
		labelsPerCol[column->id()] = 0;

		column->_resetLabelValueMap();
	}
	
	statement << ")  ORDER BY columnId, ordering;";

	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
	};
	
	Json::Reader reader;

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 9);

		int			id						= sqlite3_column_int(stmt,			0);
		int			value					= sqlite3_column_int(stmt,			1);
		std::string	label					= _wrap_sqlite3_column_text(stmt,	2);
		int			order					= sqlite3_column_int(stmt,			3);
		bool		filterAllows			= sqlite3_column_int(stmt,			4);
		std::string	description				= _wrap_sqlite3_column_text(stmt,	5);
		std::string	originalValueJsonStr	= _wrap_sqlite3_column_text(stmt,	6);
		int			marker					= sqlite3_column_int(stmt,			7);
		int			columnId				= sqlite3_column_int(stmt,			8);
		
		Json::Value originalValueJson;
		
		assert(id != -1);
		
		reader.parse(originalValueJsonStr, originalValueJson);

		if (originalValueJson.isNull() && !originalValueJsonStr.empty())
			originalValueJson = originalValueJsonStr; // For backward compatibility: in some JASP files the originalValueJson is not a json string but just the original string.

		if(localColMap.count(columnId))
		{
			//std::stringstream str;
			//str << "labelsLoad for column " << localColMap.at(columnId)->name() << " in thread " << std::this_thread::get_id() << " got "
			//	<< "labelsSet(row='"		<< order
			//	<< "', value='"				<< value
			//	<< "', label='"				<< label
			//	<< "', filterAllows='"		<< filterAllows
			//	<< "', description='"		<< description
			//	<< "', originalValueJson='"	<< originalValueJson
			//	<< "', order='"				<< order
			//	<< "', id='"				<< id
			//	<< "')\n";
			//Log::log() << str.str() << std::flush;

			localColMap.at(columnId)->labelsSet(labelsPerCol[columnId]++,	value, label, filterAllows, description, originalValueJson, order, id, ValueMarker(marker));
		}
	};

	runStatements(statement.str(), prepare, processRow);

	for(Column * column : columns)
	{
		column->labelsShrinkOnlyToSize(labelsPerCol[column->id()]);
		column->endBatchedLabelsDB(false);
	}
	
	transactionReadEnd();
}

void DatabaseInterface::labelsWrite(Column *column)
{
	JASPTIMER_SCOPE(DatabaseInterface::labelsWrite Column);
	transactionWriteBegin();

	runStatements("DELETE From Labels WHERE columnId=?", [&](sqlite3_stmt *stmt) { sqlite3_bind_int( stmt,	1, column->id()); });
	
	auto labelIter = column->labels().begin();
	
	if(labelIter != column->labels().end())
	{

		bindParametersType _bindParams =  [&](sqlite3_stmt *stmt)
		{
			const Label			*	label			= *labelIter;
			const std::string		labelDisplay	= label->label(),
									origValJson		= label->originalValue().toStyledString();
					
			sqlite3_bind_int( stmt,	1, column->id());
			sqlite3_bind_int( stmt,	2, label->intsId());
			sqlite3_bind_text(stmt, 3, labelDisplay.c_str(),			labelDisplay.length(),				SQLITE_TRANSIENT);
			sqlite3_bind_int( stmt,	4, label->filterAllows());
			sqlite3_bind_text(stmt, 5, label->description().c_str(),	label->description().length(),		SQLITE_TRANSIENT);
			sqlite3_bind_text(stmt, 6, origValJson.c_str(),				origValJson.length(),				SQLITE_TRANSIENT);
			sqlite3_bind_int( stmt,	7, label->order());
			sqlite3_bind_int( stmt,	8, int(label->marker()));
		};

		std::function<void(size_t,size_t, sqlite3_stmt*)> processRow = [&](size_t row, size_t rep, sqlite3_stmt * stmt)
		{
			assert(sqlite3_column_count(stmt) == 1);

			Label * label = *labelIter;

			label->setDbId(sqlite3_column_int(stmt, 0));

			labelIter++;
		};

		_runStatementsRepeatedly("INSERT INTO Labels (columnId, value, label, filterAllows, description, originalValueJson, ordering, marker) VALUES (?, ?, ?, ?, ?, ?, ?, ?) RETURNING id;", [&](bindParametersType ** bindParams, size_t)
			{
				(*bindParams) = &_bindParams;
				
				return labelIter != column->labels().end();
			}, & processRow);
	}
	
	transactionWriteEnd();
}

void DatabaseInterface::labelsWrite(const Columns & columns, std::function<void(float)> progressCallback)
{
	 JASPTIMER_SCOPE(DatabaseInterface::labelsWrite Columns);
	 transactionWriteBegin();
	 
	 Labels allLabels;
	 
	 if(columns.size() > 0)
	 {
		 std::stringstream statement;
		 int count=0;
		 
		 statement << "(";
		 for(Column * column : columns)
		 {
			 if(count > 0)
				 statement << ", ";
			 statement << column->id();
			 
			 for(Label * label : column->labels())
				 allLabels.push_back(label);
			 
			 count++;
		 }
		 statement << ")";
		 
		 runStatements("DELETE From Labels WHERE columnId in " + statement.str());
	}
	 
	auto labelIter = allLabels.begin();
	
	if(labelIter != allLabels.end())
	{
		const size_t	totalRows	= allLabels.size();
		size_t			curRow		= 0,
						lastRow		= 0;
 
		 bindParametersType _bindParams =  [&](sqlite3_stmt *stmt)
		 {
			 const Label			*	label			= *labelIter;
			 const std::string			labelDisplay	= label->label(false),
										origValJson		= label->originalValue().toStyledString();
			 
			 Column					*	column			= static_cast<Column*>(label->parent());

			 sqlite3_bind_int( stmt,	1, column->id());
			 sqlite3_bind_int( stmt,	2, label->intsId());
			 sqlite3_bind_text(stmt,	3, labelDisplay.c_str(),			labelDisplay.length(),				SQLITE_TRANSIENT);
			 sqlite3_bind_int( stmt,	4, label->filterAllows());
			 sqlite3_bind_text(stmt,	5, label->description().c_str(),	label->description().length(),		SQLITE_TRANSIENT);
			 sqlite3_bind_text(stmt,	6, origValJson.c_str(),				origValJson.length(),				SQLITE_TRANSIENT);
			 sqlite3_bind_int( stmt,	7, label->order());
		 };
	 
		 std::function<void(size_t,size_t, sqlite3_stmt*)> processRow = [&](size_t row, size_t rep, sqlite3_stmt * stmt)
		 {
			 assert(sqlite3_column_count(stmt) == 1);
	 
			 Label * label = *labelIter;

			 label->setDbId(sqlite3_column_int(stmt, 0));
	 
			 labelIter++;
			 curRow++;
			 
			 if(curRow-lastRow > 100 || curRow-lastRow > totalRows / 100 || curRow >= totalRows-1)
			 {
				 progressCallback(float(curRow) / float(totalRows));
				 lastRow = curRow;
			}
		 };
		 
		 _runStatementsRepeatedly("INSERT INTO Labels (columnId, value, label, filterAllows, description, originalValueJson, ordering) VALUES (?, ?, ?, ?, ?, ?, ?) RETURNING id;", [&](bindParametersType ** bindParams, size_t)
			 {
				 (*bindParams) = &_bindParams;
				 
				 return labelIter != allLabels.end();
			 }, & processRow);
	 }
	 
	 transactionWriteEnd();
}



std::string DatabaseInterface::dbFile(bool onlyName) const
{
	JASPTIMER_SCOPE(DatabaseInterface::dbFile);

	static std::string fileName = "internal.sqlite";
	static std::string memoryName = ":memory:";

	if (_inMemory)
		return memoryName;

	return onlyName ? fileName : std::filesystem::path(TempFiles::sessionDirName() + "/" + fileName).generic_string();
}

DatabaseInterface *DatabaseInterface::singleton() 
{ 
	if(!_singleton)
	{
		Log::log() << "No DatabaseInterface::singleton available here yet, creating an interface for internal.sqlite without recreating the dbstructure" << std::endl;
		_singleton = new DatabaseInterface(false);
	}
	
	return _singleton; 
}

void DatabaseInterface::closeInterfaces()
{
	delete _singleton;
}

void DatabaseInterface::runQuery(const std::string & query, std::function<void(sqlite3_stmt *stmt)> bindParameters, std::function<void(size_t row, sqlite3_stmt *stmt)> processRow)
{
	JASPTIMER_SCOPE(DatabaseInterface::runQuery);
	runStatements(query, bindParameters, processRow);
}

void DatabaseInterface::runStatements(	const std::string & statements, bool ignoreFails)
{
	JASPTIMER_SCOPE(DatabaseInterface::runStatements);
	_runStatements(statements, nullptr, nullptr, ignoreFails);
}

void DatabaseInterface::runStatements(	const std::string & statements, std::function<void(sqlite3_stmt *stmt)>	bindParameters, bool ignoreFails)
{
	JASPTIMER_SCOPE(DatabaseInterface::runStatements);
	_runStatements(statements, &bindParameters, nullptr, ignoreFails);
}

int DatabaseInterface::runStatementsId(	const std::string & statements, std::function<void(sqlite3_stmt *stmt)>	bindParameters, bool ignoreFails)
{
	JASPTIMER_SCOPE(DatabaseInterface::runStatementsId);
	int id = -1;
	std::function<void(size_t row, sqlite3_stmt *stmt)> processId = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		if(colCount)
			id = sqlite3_column_int(stmt, 0);

	};

	_runStatements(statements, &bindParameters, &processId, ignoreFails);

#ifdef SIR_LOG_A_LOT
	Log::log() << "Output for '" << statements << "' returns id:" << id << std::endl;
#endif
	return id;
}

intset DatabaseInterface::runStatementsIds(	const std::string & statements, std::function<void(sqlite3_stmt *stmt)>	bindParameters, bool ignoreFails)
{
	JASPTIMER_SCOPE(DatabaseInterface::runStatementsId);
	intset ids;
	std::function<void(size_t row, sqlite3_stmt *stmt)> processId = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		if(colCount)
			ids.insert(sqlite3_column_int(stmt, 0));

	};

	_runStatements(statements, &bindParameters, &processId, ignoreFails);

	return ids;
}

int DatabaseInterface::runStatementsId(const std::string & statements, bool ignoreFails) 
{
	return runStatementsId(statements, [](sqlite3_stmt *stmt){}, ignoreFails);
}

intset DatabaseInterface::runStatementsIds(const std::string &statements, bool ignoreFails)
{
	return runStatementsIds(statements, [](sqlite3_stmt *stmt){}, ignoreFails);
}

void DatabaseInterface::runStatements(	const std::string & statements, std::function<void(sqlite3_stmt *stmt)>	bindParameters,	std::function<void(size_t row, sqlite3_stmt *stmt)>	processRow, bool ignoreFails)
{
	JASPTIMER_SCOPE(DatabaseInterface::runStatements);
	_runStatements(statements, &bindParameters, &processRow, ignoreFails);
}

void DatabaseInterface::workspaceUpdate(bool showRSyntax)
{
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{
		sqlite3_bind_int(stmt,	1, showRSyntax);
		
	};

	//Log::log() << "UPDATE DataSet " << dataSetId << " with Empty Values: " << emptyValuesJson << std::endl;

	runStatements("UPDATE Workspace SET showRSyntax=?;", prepare);
}

void DatabaseInterface::workspaceLoad(bool &showRSyntax)
{
	std::function<void(sqlite3_stmt *stmt)>  prepare = [&](sqlite3_stmt *stmt)
	{};

	std::function<void(size_t row, sqlite3_stmt *stmt)> processRow = [&](size_t row, sqlite3_stmt *stmt)
	{
		int colCount = sqlite3_column_count(stmt);

		assert(colCount == 1);

		showRSyntax		= sqlite3_column_int(		stmt, 0);
	};

	runStatements("SELECT showRSyntax FROM Workspace;", prepare, processRow);
}

int DatabaseInterface::dataSetCount()
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetCount);
	return runStatementsId("SELECT COUNT(id) FROM DataSets");
}

intset DatabaseInterface::dataSetIds()
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetIds);
	return runStatementsIds("SELECT id FROM DataSets");
}

bool DatabaseInterface::dataSetExists(int dataSetId)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetExists);
	return -1 != runStatementsId("SELECT id FROM DataSets WHERE id = " + std::to_string(dataSetId) + ";");
}

void DatabaseInterface::dataSetDelete(int dataSetId)
{
	JASPTIMER_SCOPE(DatabaseInterface::dataSetDelete);
	transactionWriteBegin();

	runStatements("DELETE FROM DataSets WHERE id = " + std::to_string(dataSetId) + ";");
	_dropBlocks(dataSetId);
	runStatements("DROP TABLE IF EXISTS " + valuesTableName(dataSetId) + ";");
	runStatements("DROP TABLE IF EXISTS " + filterValuesTableName(dataSetId) + ";");
	runStatements("DELETE FROM Labels  WHERE columnId IN (SELECT id FROM Columns WHERE dataSet=" + std::to_string(dataSetId) + ");");
	runStatements("DELETE FROM Columns WHERE dataSet=" + std::to_string(dataSetId) + ";");
	runStatements("DELETE FROM Filters WHERE dataSet=" + std::to_string(dataSetId) + ";");

	transactionWriteEnd();
}

#define BUSY_MAX_SECS 90
#define BUSY_INTERVAL std::chrono::nanoseconds(1000000)

void DatabaseInterface::_runStatements(const std::string & statements, bindParametersType * bindParameters, std::function<void(size_t row, sqlite3_stmt *stmt)> * processRow, bool ignoreFails)
{
	JASPTIMER_SCOPE(DatabaseInterface::_runStatements);
#ifdef SIR_LOG_A_LOT
	Log::log() << "Running statements: '" << statements << "'" << std::endl;
#endif
	
	int64_t epochIdle = Utils::currentSeconds();

	sqlite3_stmt * dbStmt = nullptr;

	const char	*	start	= statements.c_str(),
				*	current	= start,
				*	tail;
	size_t			total	= statements.size(),
					remain,
					row;
	int				ret		= SQLITE_OK;

	do
	{
		JASPTIMER_RESUME(DatabaseInterface::_runStatements prepare);
		ret	= sqlite3_prepare_v2(_db(), current, total - (current - start), &dbStmt, &tail);
		JASPTIMER_STOP(DatabaseInterface::_runStatements prepare);
		row = 0;

		if(bindParameters)
			(*bindParameters)(dbStmt);

		JASPTIMER_RESUME(DatabaseInterface::_runStatements run statements);
		if(ret == SQLITE_OK && dbStmt)
		{
			do
			{
				ret = sqlite3_step(dbStmt);
				
				switch(ret)
				{
				case SQLITE_ERROR:
				{
					std::string errorMsg = "Running ```\n"+statements.substr(current - start)+"\n``` failed because of: `" + sqlite3_errmsg(_db());
					Log::log() << errorMsg << std::endl;
					if(!ignoreFails)
						throw std::runtime_error(errorMsg);
				}
				 
			   case SQLITE_ROW:
					epochIdle = Utils::currentSeconds();
					if(processRow)
						(*processRow)(row, dbStmt);
					row++;
					break;
					
				case SQLITE_BUSY:
					if(Utils::currentSeconds() - epochIdle > BUSY_MAX_SECS)
						throw std::runtime_error("Sqlite was busy for too long!");
					std::this_thread::sleep_for(BUSY_INTERVAL);
					break;
					
				case SQLITE_DONE:
					break;
				
				case SQLITE_NOTADB:
				case SQLITE_CORRUPT:
				{
					Log::log() << "Database is malformed..." << std::endl;
					throw dbMalformedException();
				}

					
				//case SQLITE_CORRUPT:
				//{
				//	std::string errorMsg = "Running ```\n"+statements.substr(current - start)+"\n``` with status "+std::to_string(ret)+" failed  because of: `" + sqlite3_errmsg(_db());
				//	Log::log() << errorMsg << std::endl;
				//	throw std::runtime_error(errorMsg);
				//}
				//	break;
					
				default:
				{
					std::string errorMsg = "Running ```\n"+statements.substr(current - start)+"\n``` had unchecked status "+std::to_string(ret)+" because of: `" + sqlite3_errmsg(_db());
					Log::log() << errorMsg << std::endl;
					break;
				}
			   }
				
				

			}
			while((ret == SQLITE_BUSY || ret == SQLITE_ROW) && ret != SQLITE_DONE);

			JASPTIMER_STOP(DatabaseInterface::_runStatements run statements);

			ret = sqlite3_finalize(dbStmt);
			dbStmt = nullptr;
		}

		remain	= total - (tail - start);
		//Log::log() << "Just ran `" + std::string(current, tail) + "` which returned " << ret << " and " << remain << " remaining." << std::endl;
		current	= tail;
	}
	while(remain > 1 && (ret == SQLITE_OK && ret != SQLITE_DONE));

	const int maxLenStatementError = 200;
	std::string shortStatements = statements.size() <= maxLenStatementError ? statements : statements.substr(0, maxLenStatementError);
	
	if(ret == SQLITE_ERROR)
	{
		Log::log() <<					"Running ```\n"+statements		+"\n``` failed because of: `" + sqlite3_errmsg(_db()) << std::endl;
		if(!ignoreFails)
			throw std::runtime_error(	"Running ```\n"+shortStatements	+"\n``` failed because of: `" + sqlite3_errmsg(_db()));
	}

	if(ret == SQLITE_READONLY)
	{
		Log::log() <<				"Running ```\n"+statements		+"\n``` failed because the database is readonly..." << std::endl;
		throw std::runtime_error(	"Running ```\n"+shortStatements	+"\n``` failed because the database is readonly...");
	}
}

void DatabaseInterface::_runStatementsRepeatedly(const std::string & statements, std::function<bool(bindParametersType ** bindParameters, size_t row)> bindParameterFactory, std::function<void(size_t row, size_t repetition, sqlite3_stmt *stmt)> * processRow, bool ignoreFails)
{
	JASPTIMER_SCOPE(DatabaseInterface::_runStatementsRepeatedly);
#ifdef SIR_LOG_A_LOT
	Log::log() << "Running statements repeatedly: '" << statements << "'" << std::endl;
#endif

	int64_t epochIdle = Utils::currentSeconds();
	
	sqlite3_stmt * dbStmt = nullptr;

	const char	*	start		= statements.c_str(),
				*	current		= start,
				*	tail;
	size_t			total		= statements.size(),
					remain,
					row			= 0,
					repetition	=  0;
	int				ret			= SQLITE_OK;

	std::function<void(sqlite3_stmt *stmt)> * bindParameters = nullptr;

	do
	{
		ret	= sqlite3_prepare_v2(_db(), current, total - (current - start), &dbStmt, &tail);

		row = 0;

		while((ret == SQLITE_OK || ret == SQLITE_DONE) && dbStmt && bindParameterFactory(&bindParameters, row))
		{
			if(bindParameters)
				(*bindParameters)(dbStmt);

			if((ret == SQLITE_OK || ret == SQLITE_DONE) && dbStmt)
			{
				do
				{
					ret = sqlite3_step(dbStmt);

					switch(ret)
					{
					case SQLITE_ERROR:
					{
						std::string errorMsg = "Running `\n"+statements.substr(current - start)+"\n` repeatedly failed because of: `" + sqlite3_errmsg(_db());
						Log::log() << errorMsg << std::endl;
						
						if(!ignoreFails)
							throw std::runtime_error(errorMsg);
					}

					case SQLITE_ROW:
						if(processRow)
							(*processRow)(row, repetition, dbStmt);
						row++;
						epochIdle = Utils::currentSeconds();
						break;
						
					case SQLITE_BUSY:
						if(Utils::currentSeconds() - epochIdle > BUSY_MAX_SECS)
							throw std::runtime_error("Sqlite was busy for too long!");
						std::this_thread::sleep_for(BUSY_INTERVAL);
						break;
						
					case SQLITE_DONE:
						row++;
						break;
					
					case SQLITE_NOTADB:
					case SQLITE_CORRUPT:
					{
						Log::log() << "Database is malformed..." << std::endl;
						throw dbMalformedException();
					}
						
					//case SQLITE_CORRUPT:
					//{
					//	std::string errorMsg = "Running ```\n"+statements.substr(current - start)+"\n``` with status "+std::to_string(ret)+" failed  because of: `" + sqlite3_errmsg(_db());
					//	Log::log() << errorMsg << std::endl;
					//	throw std::runtime_error(errorMsg);
					//}
						break;
						
					default:
					{
						std::string errorMsg = "Running ```\n"+statements.substr(current - start)+"\n``` had unchecked status "+std::to_string(ret)+" because of: `" + sqlite3_errmsg(_db());
						Log::log() << errorMsg << std::endl;
					}
					}
				
					
				}
				while((ret == SQLITE_BUSY || ret == SQLITE_ROW) && ret != SQLITE_DONE);
			}
			
			sqlite3_reset(dbStmt);
			repetition++;
		}
		
		if(ret == SQLITE_ERROR)
		{
			std::string errorMsg = "A problem occured trying to prepare statement `" + statements + "` and the error was: : `" + sqlite3_errmsg(_db());
			Log::log() << errorMsg << std::endl;
			throw std::runtime_error(errorMsg);
		}

		ret = sqlite3_finalize(dbStmt);
		dbStmt = nullptr;


		remain	= total - (tail - start);
		//Log::log() << "Just ran `" + std::string(current, tail) + "` which returned " << ret << " and " << remain << " remaining." << std::endl;
		current	= tail;
	}
	while(remain > 1 && (ret == SQLITE_OK && ret != SQLITE_DONE));

	if(ret == SQLITE_ERROR)
	{
		std::string errorMsg = "Running ```\n"+statements+"\n``` failed because of: `" + sqlite3_errmsg(_db());
		Log::log() << errorMsg << std::endl;

		if(!ignoreFails)
			throw std::runtime_error(errorMsg);
	}

	if(ret == SQLITE_READONLY)
	{
		std::string errorMsg = "Running ```\n"+statements+"\n``` failed because the database is readonly...";
		Log::log() << errorMsg << std::endl;
		throw std::runtime_error(errorMsg);
	}
}

sqlite3 * DatabaseInterface::_db()
{	
	const auto id = std::this_thread::get_id();

	if(_dbCreated && _dbCreator == id)
		return _dbCreated;

	_dbCheckMutex.lock();
	bool itsNotThereYet = !_dbs.count(id); //tip toe around the map
	_dbCheckMutex.unlock();

	if(itsNotThereYet)
		load();

	_dbCheckMutex.lock();
	sqlite3 * dbFound = _dbs.at(id);
	_dbCheckMutex.unlock();

	return dbFound;
}

void DatabaseInterface::_migrateToValueSchema()
{
	const intset ids = dataSetIds();

	for(int ds : ids)
	{
		const std::string oldTable		= dataSetName(ds);

		// Only files that still have the pre-value-schema wide table need this step. Datasets that
		// already use the block storage (or a value-era file without a wide table) are handled by
		// _migrateToColumnBlocks() and must not get legacy value tables recreated on every load.
		if(!tableExists(oldTable))
			continue;

		const std::string newTable		= valuesTableName(ds);
		const std::string newFilterTbl	= filterValuesTableName(ds);

		if(!tableExists(newTable))
			runStatements("CREATE TABLE " + newTable +
				" (columnId INTEGER NOT NULL, rowNumber INTEGER NOT NULL, value NUM, "
				"  PRIMARY KEY (columnId, rowNumber)) WITHOUT ROWID;");

		if(!tableExists(newFilterTbl))
			runStatements("CREATE TABLE " + newFilterTbl +
				" (filterId INTEGER NOT NULL, rowNumber INTEGER NOT NULL, value INT NOT NULL DEFAULT 1, "
				"  PRIMARY KEY (filterId, rowNumber)) WITHOUT ROWID;");

		// Backfill rowCount from the wide table.
		{
			const int rc = runStatementsId("SELECT COUNT(*) FROM " + oldTable + ";");
			runStatements("UPDATE DataSets SET rowCount=? WHERE id=?;",
					[&](sqlite3_stmt *s){ sqlite3_bind_int(s, 1, rc); sqlite3_bind_int(s, 2, ds); });
		}

		// The pre-0.19 split layout (Column_<id>_DBL/_INT) is read by DataSet::dbLoadOldIndex;
		// keep the wide table until that path has rewritten the values and calls
		// dropLegacyWideTable(). Single-column pre-value schemas can be migrated (and dropped) here.
		if(dataSetHasSplitColumns(ds))
			continue;

		// Columns -> values
		intset colIds;
		runStatements(
			"SELECT id FROM Columns WHERE dataSet=? ORDER BY colIdx;",
			[&](sqlite3_stmt *s){ sqlite3_bind_int(s, 1, ds); },
			[&](size_t, sqlite3_stmt *s){ colIds.insert(sqlite3_column_int(s, 0)); });
	
		for(int colId : colIds)
		{
			const std::string cn = "Column_" + std::to_string(colId);
			if(!tableHasColumn(oldTable, cn)) continue;
			runStatements(
				"INSERT INTO " + newTable + " (columnId, rowNumber, value) "
				"SELECT " + std::to_string(colId) + ", rowNumber, " + cn +
				" FROM " + oldTable + " WHERE " + cn + " IS NOT NULL;");
		}
	
		// Filters -> filter values (defaults are 1, so only store != 1)
		intset filterIds;
		runStatements(
			"SELECT id FROM Filters WHERE dataSet=?;",
			[&](sqlite3_stmt *s){ sqlite3_bind_int(s, 1, ds); },
			[&](size_t, sqlite3_stmt *s){ filterIds.insert(sqlite3_column_int(s, 0)); });
	
		for(int fId : filterIds)
		{
			const std::string fn = "Filter_" + std::to_string(fId);
			if(!tableHasColumn(oldTable, fn)) continue;
			runStatements(
				"INSERT INTO " + newFilterTbl + " (filterId, rowNumber, value) "
				"SELECT " + std::to_string(fId) + ", rowNumber, " + fn +
				" FROM " + oldTable + " WHERE " + fn + " != 1;");
		}
	
		runStatements("DROP TABLE " + oldTable + ";");
	}
}

void DatabaseInterface::_migrateToColumnBlocks()
{
	const intset ids = dataSetIds();
	for(int ds : ids)
	{
		runStatements("CREATE TABLE IF NOT EXISTS " + columnBlocksTableName(ds) +
			" (columnId INTEGER NOT NULL, blockNo INTEGER NOT NULL, n INTEGER NOT NULL, dbls BLOB, ints BLOB, strs BLOB, marks BLOB, PRIMARY KEY (columnId, blockNo)) WITHOUT ROWID;");
		runStatements("CREATE TABLE IF NOT EXISTS " + filterBlocksTableName(ds) +
			" (filterId INTEGER NOT NULL, blockNo INTEGER NOT NULL, n INTEGER NOT NULL, bits BLOB, PRIMARY KEY (filterId, blockNo)) WITHOUT ROWID;");

		size_t rows = (size_t)std::max(0, dataSetRowCount(ds));
		if(tableExists(valuesTableName(ds)))
			rows = std::max(rows, (size_t)std::max(0, runStatementsId("SELECT MAX(rowNumber) FROM " + valuesTableName(ds) + ";")));

		const bool noBlocks = runStatementsId("SELECT COUNT(*) FROM " + columnBlocksTableName(ds) + ";") == 0;

		if(noBlocks && tableExists(valuesTableName(ds)) && runStatementsId("SELECT COUNT(*) FROM " + valuesTableName(ds) + ";") > 0)
		{
			struct ColumnMeta { int id; bool labels; bool text; };
			std::vector<ColumnMeta> metas;
			runStatements("SELECT id, hasLabels, columnType FROM Columns WHERE dataSet=? ORDER BY colIdx;",
				[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, ds); },
				[&](size_t, sqlite3_stmt * stmt)
				{
					ColumnMeta m;
					m.id     = sqlite3_column_int(stmt, 0);
					m.labels = sqlite3_column_int(stmt, 1) != 0;
					m.text   = _wrap_sqlite3_column_text(stmt, 2) == "nominalText";
					metas.push_back(m);
				});

			for(const ColumnMeta & m : metas)
			{
				intvec    ints; ints.assign(rows, EmptyValues::missingValueInteger);
				doublevec dbls; dbls.assign(rows, EmptyValues::missingValueDouble);
				stringvec strs; strs.assign(rows, "");
				std::vector<ValueMarker> markers; markers.assign(rows, ValueMarker::Plain);
				bool includeStrs = false;

				runStatements("SELECT rowNumber, value FROM " + valuesTableName(ds) + " WHERE columnId=? ORDER BY rowNumber;",
					[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, m.id); },
					[&](size_t, sqlite3_stmt * stmt)
					{
						const size_t r = (size_t)sqlite3_column_int64(stmt, 0);
						if(r == 0 || r > rows) return;
						const size_t i = r - 1;
						if(m.labels)
							ints[i] = sqlite3_column_int(stmt, 1);
						else
						{
							//Storage v2 cells decode into value + string + marker (legacy cells are read
							//as plain strings, see DatabaseInterface::cellsAreLegacy()).
							std::string  s;
							ValueMarker  mk = ValueMarker::Plain;
							const double d  = _doubleTroubleReader(stmt, 1, &s, &mk);
							const std::string raw = _wrap_sqlite3_column_text(stmt, 1);
							dbls[i]    = d;
							markers[i] = mk;
							const std::string txt = !std::isnan(d) ? "" : (s.empty() ? raw : s);
							if(!txt.empty()) { strs[i] = txt; includeStrs = true; }
						}
					});

				_writeColumnBlocks(ds, m.id, m.labels, m.text, includeStrs, ints, dbls, strs, markers, rows);
			}
		}

		if(runStatementsId("SELECT COUNT(*) FROM " + filterBlocksTableName(ds) + ";") == 0)
		{
			intset filterIds;
			runStatements("SELECT id FROM Filters WHERE dataSet=?;",
				[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, ds); },
				[&](size_t, sqlite3_stmt * stmt){ filterIds.insert(sqlite3_column_int(stmt, 0)); });

			if(tableExists(filterValuesTableName(ds)) && runStatementsId("SELECT COUNT(*) FROM " + filterValuesTableName(ds) + ";") > 0)
			{
				for(int fid : filterIds)
				{
					boolvec values(rows, true);
					runStatements("SELECT rowNumber, value FROM " + filterValuesTableName(ds) + " WHERE filterId=? ORDER BY rowNumber;",
						[&](sqlite3_stmt * stmt){ sqlite3_bind_int(stmt, 1, fid); },
						[&](size_t, sqlite3_stmt * stmt)
						{
							const size_t r = (size_t)sqlite3_column_int64(stmt, 0);
							if(r > 0 && r <= rows) values[r - 1] = sqlite3_column_int(stmt, 1) != 0;
						});
					_writeFilterBlocks(ds, fid, values, rows);
				}
			}
			else if(tableExists(dataSetName(ds)))
			{
				for(int fid : filterIds)
				{
					const std::string oldCol = filterTableName(fid);
					if(!tableHasColumn(dataSetName(ds), oldCol))
						continue;
					boolvec values(rows, true);
					runStatements("SELECT " + oldCol + " FROM " + dataSetName(ds) + " ORDER BY rowNumber;",
						[](sqlite3_stmt *){},
						[&](size_t row, sqlite3_stmt * stmt)
						{
							if(row < rows) values[row] = sqlite3_column_int(stmt, 0) != 0;
						});
					_writeFilterBlocks(ds, fid, values, rows);
				}
			}
		}

		// Legacy value tables are migration-only: their contents are in the block tables now (or
		// they were empty/never existed). Drop them here so they are not carried into the next
		// save; a freshly written .jasp therefore contains only the block tables.
		runStatements("DROP TABLE IF EXISTS " + valuesTableName(ds) + ";");
		runStatements("DROP TABLE IF EXISTS " + filterValuesTableName(ds) + ";");
	}
}

void DatabaseInterface::create()
{
	JASPTIMER_SCOPE(DatabaseInterface::create);
	assert(!_dbCreated);

	if(!_inMemory && std::filesystem::exists(dbFile()))
	{
		Log::log() << "DatabaseInterface::create: Removing existing sqlite internal db at " << dbFile() << std::endl;
		std::filesystem::remove(dbFile());
	}
	
	int ret = sqlite3_open_v2(dbFile().c_str(), &_dbCreated, SQLITE_OPEN_READWRITE | SQLITE_OPEN_CREATE | SQLITE_OPEN_NOMUTEX, NULL);
	
	_transactionWriteDepth = 0;
	_transactionReadDepth = 0;

	if(ret != SQLITE_OK)
	{
		Log::log() << "Couldnt open sqlite internal db (" << dbFile() << "), because of: " << (_dbCreated ? sqlite3_errmsg(_dbCreated) : "not even a broken sqlite3 obj was returned..." ) << std::endl;
		throw std::runtime_error("JASP cannot run without an internal database and it cannot be created. Contact the JASP team for help.");
	}
	else
		Log::log() << "Opened internal sqlite database for creation at '" << dbFile() << "'.  This is for thread " << std::this_thread::get_id() << std::endl;
	
	sqlite3_busy_timeout(_dbCreated, 100);

	// Claim the connection for this thread before running the construction statements, otherwise _db() does
	// not recognise the creator and opens a second connection through load(), which cannot work for ":memory:".
	_dbCreator = std::this_thread::get_id();

	//A freshly created database uses the storage-v2 cell spellings from its very first write, so it
	//must not be flagged for legacy reading (PRAGMA user_version < 2 would do exactly that).
	runStatements("PRAGMA user_version = 2;");

	bool	constructionWorked	= false;
	size_t	constructionAttempt = 0; 
isItReallyALabel:
	
	try
	{
		transactionWriteBegin();
		runStatements(_dbConstructionSql);
		runStatements(_dbIndexesSql);
		
		// Fallback: ensure rowCount exists even if internalDbDefinition.h was not regenerated.
		if(!tableHasColumn("DataSets", "rowCount"))
			runStatements("ALTER TABLE DataSets ADD COLUMN rowCount INT DEFAULT 0;");
		
		transactionWriteEnd();
		
		constructionWorked = true;
	}
	catch(dbMalformedException & e)
	{
		//Unfortunate, but perhaps we were too quick?	
		constructionWorked = false;
		constructionAttempt++;
	}
	
	if(!constructionWorked)
	{
		if(constructionAttempt > 10)
			throw dbMalformedException();
		
		std::this_thread::sleep_for(std::chrono::nanoseconds(1000000));
		goto isItReallyALabel;
	}
}

void DatabaseInterface::preloadInterfaceForThread()
{
	//Load the interface by asking for it
	_db();
}

void DatabaseInterface::load()
{
	JASPTIMER_SCOPE(DatabaseInterface::load);
	assert(!_dbCreated || std::this_thread::get_id() != _dbCreator);

	_loadMutex.lock();
	if(_dbs.count(std::this_thread::get_id()))
	{
		sqlite3* connection = _dbs.at(std::this_thread::get_id());
		_loadMutex.unlock();
		return;
	}

	if(!std::filesystem::exists(dbFile()))
		throw std::runtime_error("Trying to load '" + dbFile() + "' but it doesn't exist!");

	bool        loadingWorked	= false;
	size_t      loadingAttempt	= 0;
	sqlite3 *   db              = nullptr;

	int ret = sqlite3_open_v2(dbFile().c_str(), &db, SQLITE_OPEN_READWRITE | SQLITE_OPEN_NOMUTEX, NULL);

	if(ret != SQLITE_OK)
	{
		Log::log() << "Couldnt open sqlite internal db, because of: " << (db ? sqlite3_errmsg(db) : "not even a broken sqlite3 obj was returned..." ) << std::endl;
		throw std::runtime_error("JASP cannot run without an internal database and it cannot be created. Contact the JASP team for help.");
	}
	else
		Log::log() << "Opened internal sqlite database for loading at '" << dbFile() << "'. This is for thread " << std::this_thread::get_id() << std::endl;

	_dbCheckMutex.lock();
	_dbs[std::this_thread::get_id()] = db;
	_transactionWriteDepth = 0;
	_transactionReadDepth = 0;
	_dbCheckMutex.unlock();
	_loadMutex.unlock();

	for(bool loadingWorked = false; !loadingWorked; )
	{
		sqlite3_busy_timeout(db, 100);

		try
		{
			int tableCount = runStatementsId("SELECT COUNT(*) FROM sqlite_schema WHERE type ='table' AND name NOT LIKE 'sqlite_%';");
			if(tableCount < 0)
				throw dbMalformedException();

			Log::log() << "Loaded a database with #" << tableCount << " tables." << std::endl;
			loadingWorked = true;
		}
		catch(dbMalformedException & e)
		{
			//Unfortunate, but perhaps we were too quick?
			loadingWorked = false;
			loadingAttempt++;
		}

		if(!loadingWorked)
		{
			if(loadingAttempt > 10 * 60) //Timeout is 0.1 sec, so this lets the db try for 1 minute to connect...
				throw dbMalformedException();

			Log::log() << "There was a problem loading the database, retrying for the #" << loadingAttempt << " time" << std::endl;
			std::this_thread::sleep_for(std::chrono::nanoseconds(100000000));
		}
	}

	return;
}

void DatabaseInterface::close()
{
	JASPTIMER_SCOPE(DatabaseInterface::close);
	
	std::set<sqlite3*> waitingFor,
						closed;
	
	_dbCheckMutex.lock();

	for(auto & idDb : _dbs)
		waitingFor.insert(idDb.second);
					
	do
	{
		for(auto & idDb : _dbs)
			if(waitingFor.count(idDb.second))
			{
				int ret = sqlite3_close(idDb.second);
				
				if(ret == SQLITE_OK)
				{
					waitingFor.erase(idDb.second);
					closed.insert(idDb.second); //create() registers its own connection for the creator thread, so _dbCreated can already be closed here
				}
			}
		
		if(waitingFor.size() > 0)
			std::this_thread::sleep_for(std::chrono::nanoseconds(10000000));
	}
	while(waitingFor.size() > 0);
		
	_dbs.clear();

	_dbCheckMutex.unlock();
	
	if(_dbCreated && closed.count(_dbCreated) == 0)
	{
		while(sqlite3_close(_dbCreated) != SQLITE_OK)
		{
			std::this_thread::sleep_for(std::chrono::nanoseconds(10000000));
		}
	}
	_dbCreated = nullptr;
}

bool DatabaseInterface::tableHasColumn(const std::string &tableName, const std::string &columnName)
{
	return SQLITE_OK == sqlite3_table_column_metadata(
	  _db(),
	  NULL,     
	  tableName.c_str(), 
	  columnName.c_str(),
	  NULL,
	  NULL,
	  NULL,
	  NULL,
	  NULL
				);
}

bool DatabaseInterface::tableExists(const std::string &name)
{
	return runStatementsId("SELECT COUNT(name) FROM sqlite_master WHERE type='table' AND name='" + name + "';") > 0;
}

int DatabaseInterface::transactionWriteDepth()
{
	return _transactionWriteDepth;
}

int DatabaseInterface::transactionReadDepth()
{
	return _transactionReadDepth;
}

void DatabaseInterface::transactionWriteBegin()
{
	JASPTIMER_SCOPE(DatabaseInterface::transactionWriteBegin);
	
	if(_transactionReadDepth > 0)
	{
		Log::log() << "A read transaction seems to be still going during DatabaseInterface::transactionWriteBegin, however, instead of crashing directly we will just try to unwind it." << std::endl;
		while(_transactionReadDepth > 0) transactionReadEnd();
	}
	
	if(_transactionWriteDepth++ == 0)
		runStatements("BEGIN EXCLUSIVE", true); //runStatements already has a while loop handling SQLITE_BUSY so this should work?
}

void DatabaseInterface::transactionReadBegin()
{
	JASPTIMER_SCOPE(DatabaseInterface::transactionReadBegin);
	
	if(_transactionWriteDepth > 0)
	{
		Log::log() << "A write transaction seems to be still going during DatabaseInterface::transactionReadBegin, however, instead of crashing directly we will just try to unwind it." << std::endl;
		while(_transactionWriteDepth > 0) transactionWriteEnd();
	}
	
	if(_transactionReadDepth++ == 0)
		runStatements("BEGIN DEFERRED", true);
}

void DatabaseInterface::transactionWriteEnd(bool rollback)
{
	JASPTIMER_SCOPE(DatabaseInterface::transactionWriteEnd);
	
	if(rollback)	
	{
		runStatements("ROLLBACK");
		_transactionWriteDepth = 0;
		throw std::runtime_error("Rollback!"); //Might be better to use a subclass of std::runtime_error but for now this isnt even used anyway.
	}	
	else if(_transactionWriteDepth == 0 || --_transactionWriteDepth == 0)
		runStatements("COMMIT", true);

}

void DatabaseInterface::transactionReadEnd()
{
	JASPTIMER_SCOPE(DatabaseInterface::transactionReadEnd);
	
	if(_transactionReadDepth == 0 || --_transactionReadDepth == 0)
		runStatements("COMMIT", true); //ignore fails cause it fails sometimes, probably because no statements was done and so nothing to commit. this is ok
}

void DatabaseInterface::truncateAllTables()
{
	JASPTIMER_SCOPE(DatabaseInterface::truncateAllTables);

	for(int ds : dataSetIds())
	{
		_dropBlocks(ds);
		runStatements("DROP TABLE IF EXISTS " + valuesTableName(ds) + ";");
		runStatements("DROP TABLE IF EXISTS " + filterValuesTableName(ds) + ";");
		runStatements("DROP TABLE IF EXISTS " + dataSetName(ds) + ";");
	}

	runStatements(R"MultiPower(
							DELETE FROM Labels;
							DELETE FROM Columns;
							DELETE FROM Filters;
							DELETE FROM DataSets;
							DELETE FROM Workspace;
							VACUUM;
						)MultiPower");
}


