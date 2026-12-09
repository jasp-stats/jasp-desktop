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
#include "testdatabasemigration.h"
#include "databaseinterface.h"
#include "workspace.h"
#include "qutils.h"
#include "version.h"
#include "tempfiles.h"
#include "processinfo.h"
#include <sqlite3.h>

void TestDatabaseMigration::initTestCase()
{
	//The file-backed storage test needs a session directory for internal.sqlite (Workspace::dbLoad
	//reads values on batched threads that each open the file, which :memory: cannot support).
	TempFiles::init(ProcessInfo::currentPID());
}

namespace {

// DatabaseInterface(create=true, inMemory=true) builds the *current* schema in :memory:.
// To test the migration we revert just the tables it touches back to their pre-0.99 shape and
// seed a representative row, so upgradeDBFromVersion actually has work to do.
void revertToPre099Schema(DatabaseInterface & db)
{
	db.runStatements("PRAGMA foreign_keys=OFF;");			// so we can drop/recreate freely in the test
	db.runStatements("DROP TABLE IF EXISTS Workspace;");
	db.runStatements("DROP TABLE IF EXISTS Filters;");
	db.runStatements("DROP TABLE IF EXISTS DataSets;");

	db.runStatements(
		"CREATE TABLE DataSets ("
		" id INTEGER PRIMARY KEY, dataFilePath TEXT, dataFileTimestamp INT DEFAULT 0,"
		" description TEXT, databaseJson TEXT, emptyValuesJson TEXT, revision INT DEFAULT 0,"
		" dataFileSynch INT, showRSyntax INT DEFAULT 0, csvDelimiter INT DEFAULT 0"
		");");

	db.runStatements(
		"CREATE TABLE Filters ("
		" id INTEGER PRIMARY KEY, dataSet INT, rFilter TEXT, name TEXT, generatedFilter TEXT,"
		" constructorJson TEXT, constructorR TEXT, errorMsg TEXT, revision INT DEFAULT 0"
		");");

	// representative data: one dataset with R-syntax shown, one named filter on it
	db.runStatements("INSERT INTO DataSets (id, description, showRSyntax) VALUES (1, 'my data', 1);");
	db.runStatements("INSERT INTO Filters  (id, dataSet, name, rFilter)   VALUES (1, 1, 'Filter 1', 'TRUE');");
}

} // namespace


void TestDatabaseMigration::migratePre099_movesShowRSyntaxAndAddsColumns()
{
	DatabaseInterface db(/*create=*/true, /*inMemory=*/true);	// ctor clears _singleton on destruction
	revertToPre099Schema(db);

	// sanity: we really are on the old shape
	QVERIFY ( db.tableHasColumn("DataSets", "showRSyntax"));
	QVERIFY (!db.tableExists   ("Workspace"));
	QVERIFY (!db.tableHasColumn("Filters",  "invalidated"));

	db.upgradeDBFromVersion(Version("0.98.1"));		// a pre-0.99 file

	// the new multi-dataset schema is present
	QVERIFY ( db.tableExists   ("Workspace"));
	QVERIFY ( db.tableHasColumn("DataSets", "title"));
	QVERIFY ( db.tableHasColumn("DataSets", "codeType"));
	QVERIFY ( db.tableHasColumn("DataSets", "rCode"));
	QVERIFY ( db.tableHasColumn("DataSets", "defaultInputFilter"));
	QVERIFY ( db.tableHasColumn("Filters",  "invalidated"));
	QVERIFY (!db.tableHasColumn("DataSets", "showRSyntax"));		// moved out & dropped

	// showRSyntax value preserved into the new Workspace row
	QCOMPARE( db.runStatementsId("SELECT showRSyntax FROM Workspace LIMIT 1;"), 1);

	// user data survived the migration
	QCOMPARE( db.runStatementsId("SELECT id      FROM DataSets WHERE description = 'my data';"), 1);
	QCOMPARE( db.runStatementsId("SELECT dataSet  FROM Filters  WHERE name = 'Filter 1';"),      1);
}

void TestDatabaseMigration::migratePre099_isIdempotent()
{
	DatabaseInterface db(/*create=*/true, /*inMemory=*/true);
	revertToPre099Schema(db);

	db.upgradeDBFromVersion(Version("0.98.1"));
	// running the same migration again must not throw nor change the preserved value
	db.upgradeDBFromVersion(Version("0.98.1"));

	QVERIFY ( db.tableExists("Workspace"));
	QVERIFY (!db.tableHasColumn("DataSets", "showRSyntax"));
	QCOMPARE( db.runStatementsId("SELECT showRSyntax FROM Workspace LIMIT 1;"), 1);
}

namespace {

///Raw cell text of one row, straight from sqlite (no JASP layer in between).
std::string rawCell(DatabaseInterface & db, const std::string & table, const std::string & column, int rowNumber)
{
	std::string cell;
	db.runStatements("SELECT " + column + " FROM " + table + " WHERE rowNumber = " + std::to_string(rowNumber) + ";",
		[](sqlite3_stmt *) {},
		[&](size_t, sqlite3_stmt * stmt) { cell = stmt && sqlite3_column_text(stmt, 0) ? reinterpret_cast<const char*>(sqlite3_column_text(stmt, 0)) : ""; });
	return cell;
}

///Builds a current-schema database holding one dataset whose cells are in the pre-storage-v2
///shape: REAL cells in a date column, REAL cells in a scale column, and unquoted strings in both
///(plus a labeled column whose cells are intsIds and must not be touched).
void seedPreStorageV2Cells(DatabaseInterface & db)
{
	db.runStatements("INSERT INTO DataSets (id) VALUES (1);");
	db.runStatements("INSERT INTO Filters (id, dataSet, name, rFilter) VALUES (1, 1, 'DEFAULT_FILTER', 'TRUE');");	//the load resolves the default filter by this name
	db.runStatements(
		"CREATE TABLE DataSet_1 ("
		" rowNumber INTEGER PRIMARY KEY,"
		" Column_1  NUM NULL,"	// date:   REAL cells that must get the ##days## marker
		" Column_2  NUM NULL,"	// scale:  REAL cells that must stay unmarked
		" Column_3  NUM NULL,"	// scale:  unquoted string cells that must get quoted
		" Column_4  INT NULL,"	// labeled (nominal): intsIds, untouched
		" Filter_1  INT NOT NULL DEFAULT 1"	// the filter's include-column (created by dataSetCreateTable)
		");");
	db.runStatements(
		"INSERT INTO Columns (id, dataSet, name, columnType, hasLabels, colIdx) VALUES (1, 1, 'd', 'date', 0, 0),"
		"(2, 1, 's', 'scale', 0, 1),"
		"(3, 1, 't', 'scale', 0, 2),"
		"(4, 1, 'n', 'nominal', 1, 3);");

	//19737 days = 2024-01-15; the scale REALs are amounts; the strings look like anything.
	db.runStatements("INSERT INTO DataSet_1 (rowNumber, Column_1, Column_2, Column_3, Column_4) VALUES (1, 19737, 12.5, '#1#', 1);");
	db.runStatements("INSERT INTO DataSet_1 (rowNumber, Column_1, Column_2, Column_3, Column_4) VALUES (2, 19738, 3, 'plain text', 1);");
	db.runStatements("INSERT INTO DataSet_1 (rowNumber, Column_1, Column_2, Column_3, Column_4) VALUES (3, NULL, NULL, 'nan', NULL);");

	//This simulates a file written by a pre-storage-v2 JASP: stamp it as such (create() stamps
	//fresh databases as v2, but this database pretends to be older than the marker system).
	db.runStatements("PRAGMA user_version = 0;");
}
} // namespace

///The storage-v2 cell migration (storage v2): a database that predates the self-describing cells
///is *read* in legacy mode (markers ignored - a legacy string "#123#" is the string it always
///was) and re-encoded once after the full workspace load: REAL cells of date/datetime columns
///get their marker, bare string cells get quoted by the writer, scale/currency REALs and labeled
///columns stay as they are, and sentinel text stays bare.
void TestDatabaseMigration::migrateCellsToSelfDescribing_quotesStringsAndMarksDates()
{
	//File-backed (not :memory:): the workspace load reads values on batched reader threads, and a
	//second sqlite connection to an in-memory database would be a *different* empty database.
	DatabaseInterface db(/*create=*/true, /*inMemory=*/false);
	seedPreStorageV2Cells(db);

	//A file that predates the self-describing cells: the upgrade itself only flags the database
	//for legacy reading - the cells are untouched by it.
	db.upgradeDBFromVersion(Version("1.0.0"));
	QVERIFY(db.cellsAreLegacy());
	QCOMPARE(rawCell(db, "DataSet_1", "Column_1", 1), std::string("19737"));

	//The re-encode is driven by the load: the workspace reads in legacy mode (markers ignored, so
	//the legacy "#1#" string stays the string it always was) and then writes every column back
	//through the storage-v2 writer, stamping the database.
	Workspace workspace;
	workspace.dbLoad([](float){}, Version("1.0.0"));

	QCOMPARE(db.runStatementsId("PRAGMA user_version;"), 2);
	QVERIFY(!db.cellsAreLegacy());

	//The date column's REAL cell is spelled ##days## now (payload = the exact double):
	const std::string dateCell1 = rawCell(db, "DataSet_1", "Column_1", 1);
	QVERIFY2(dateCell1.size() >= 4 && dateCell1.substr(0, 2) == "##" && dateCell1.substr(dateCell1.size() - 2) == "##",
			qPrintable(QString("the date cell became '%1', expected ##days##").arg(tq(dateCell1))));
	QCOMPARE(db.runStatementsId("SELECT CAST(replace(replace(Column_1, '##', ''), '#', '') AS REAL) FROM DataSet_1 WHERE rowNumber = 1;"), 19737);

	//The scale column's REAL cells stay unmarked:
	QCOMPARE(rawCell(db, "DataSet_1", "Column_2", 1), std::string("12.5"));
	QCOMPARE(rawCell(db, "DataSet_1", "Column_2", 2), std::string("3"));

	//The legacy "#1#" string is preserved AS A STRING - quoted by the writer, read back as the
	//string it always was (never interpreted as a datetime-seconds marker):
	QCOMPARE(rawCell(db, "DataSet_1", "Column_3", 1), std::string("\"#1#\""));
	QCOMPARE(rawCell(db, "DataSet_1", "Column_3", 2), std::string("\"plain text\""));
	//The "nan" sentinel row is *missing*: the batched load has always normalized sentinel text out
	//of _strs (long-standing pre-v2 behavior), so the re-encode stores an empty cell - still
	//missing, same display, just a different sentinel spelling.
	QCOMPARE(rawCell(db, "DataSet_1", "Column_3", 3), std::string(""));

	//The labeled column's int cells are untouched:
	QCOMPARE(rawCell(db, "DataSet_1", "Column_4", 1), std::string("1"));

	//And a read through the storage reader sees the new shapes: the date double with its marker,
	//and the legacy marker-shaped string reading as the STRING it is.
	doublevec dbls; stringvec strs; std::vector<ValueMarker> markers;
	db.columnGetValues(1, dbls, strs, markers);
	QCOMPARE(markers[0], ValueMarker::Days);
	QVERIFY(std::abs(dbls[0] - 19737.0) < 1e-9);
	QVERIFY(std::isnan(dbls[2]));

	db.columnGetValues(3, dbls, strs, markers);
	QVERIFY(std::isnan(dbls[0]));	//the legacy '#1#' string is NOT a marker
	QCOMPARE(strs[0], std::string("#1#"));
	QCOMPARE(strs[1], std::string("plain text"));
}

///Loading the same (now re-encoded) database again must not change anything: it is stamped v2, so
///no legacy reading and no second re-encode happens.
void TestDatabaseMigration::migrateCellsToSelfDescribing_isIdempotent()
{
	DatabaseInterface db(/*create=*/true, /*inMemory=*/false);	//file-backed: see the quoting test
	seedPreStorageV2Cells(db);

	db.upgradeDBFromVersion(Version("1.0.0"));

	{
		Workspace workspace;	//Workspace is a singleton: scope it so the second load can construct one
		workspace.dbLoad([](float){}, Version("1.0.0"));	//legacy read + one-time re-encode
	}

	const std::string dateCell1  = rawCell(db, "DataSet_1", "Column_1", 1);
	const std::string textCell1  = rawCell(db, "DataSet_1", "Column_3", 1);
	const std::string quotedCell = rawCell(db, "DataSet_1", "Column_3", 2);

	//A dev build that still stamps 1.0.0 re-runs the upgrade on its own files: the database is
	//already stamped v2, so no legacy reading and no re-encoding happens.
	db.upgradeDBFromVersion(Version("1.0.0"));

	{
		Workspace workspace2;
		workspace2.dbLoad([](float){}, Version("1.0.0"));
	}

	QCOMPARE(rawCell(db, "DataSet_1", "Column_1", 1), dateCell1);
	QCOMPARE(rawCell(db, "DataSet_1", "Column_3", 1), textCell1);
	QCOMPARE(rawCell(db, "DataSet_1", "Column_3", 2), quotedCell);
}


void TestDatabaseMigration::rowCountTracksColumnValueWrites()
{
	DatabaseInterface db(/*create=*/true, /*inMemory=*/true);

	const int ds  = db.dataSetInsert();
	const int col = db.columnInsert(ds, 0, "x", columnType::scale);

	QCOMPARE(db.dataSetRowCount(ds), 0);

	intvec ints;
	for(int i = 0; i < 10; i++)
		ints.push_back(i);
	db.columnSetValues(col, ints);
	QCOMPARE(db.dataSetRowCount(ds), 10);

	// A single-cell write beyond the cached row count must grow it, otherwise the load side
	// (WHERE rowNumber <= rowCount) silently hides the new value.
	db.columnSetValue(col, 20, 42);
	QCOMPARE(db.dataSetRowCount(ds), 21);

	intvec reread;
	db.columnGetValues(col, reread);
	QCOMPARE((int)reread.size(), 21);
	QCOMPARE(reread[20], 42);

	// Shrinking is explicit and must not be undone by a later column write below the limit.
	db.dataSetSetRowCount(ds, 10);
	QCOMPARE(db.dataSetRowCount(ds), 10);
}

void TestDatabaseMigration::legacyWideTableCanBeDropped()
{
	DatabaseInterface db(/*create=*/true, /*inMemory=*/true);
	const int ds = db.dataSetInsert();
	const std::string oldTable = db.dataSetName(ds);

	db.runStatements("CREATE TABLE " + oldTable + " (rowNumber INTEGER PRIMARY KEY);");
	QVERIFY(db.tableExists(oldTable));

	db.dropLegacyWideTable(ds);
	QVERIFY(!db.tableExists(oldTable));

	// Idempotent: the old-version loader calls this unconditionally after rewriting values.
	db.dropLegacyWideTable(ds);
	QVERIFY(!db.tableExists(oldTable));
}

QTEST_MAIN(TestDatabaseMigration)
