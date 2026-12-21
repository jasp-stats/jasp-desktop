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
#include "testparsedarguments.h"
#include "parsedarguments.h"
#include "appinfo.h"
#include "utilenums.h"
#include "utils.h"

#include <QTemporaryDir>
#include <QFile>
#include <QFileInfo>

namespace {

// Builds an argc/argv array from a list of argument strings.
// argv[0] is always the program name "JASP".
struct ArgArray
{
	std::vector<QByteArray>	_storage;
	std::vector<char*>		_argv;
	int						argc;

	ArgArray(const QStringList& args)
	{
		_storage.reserve(args.size() + 1);
		_storage.push_back(QByteArray("JASP"));
		for (const QString& s : args)
			_storage.push_back(s.toUtf8());

		_argv.reserve(_storage.size());
		for (QByteArray& ba : _storage)
			_argv.push_back(ba.data());

		argc = static_cast<int>(_argv.size());
	}

	char** argv() { return _argv.data(); }
};

QString createTempJaspFile(const QTemporaryDir& dir, const QString& name = "test.jasp")
{
	QString path = dir.path() + "/" + name;
	QFile f(path);
	// qFatal instead of QVERIFY: these helpers return QString, so QVERIFY's bare `return;` is ill-formed here.
	if(!f.open(QIODevice::WriteOnly))
		qFatal("Could not create temp file %s: %s", qUtf8Printable(path), qUtf8Printable(f.errorString()));
	f.close();
	return path;
}

QString createTempDataFile(const QTemporaryDir& dir, const QString& name = "data.csv")
{
	QString path = dir.path() + "/" + name;
	QFile f(path);
	// qFatal instead of QVERIFY: these helpers return QString, so QVERIFY's bare `return;` is ill-formed here.
	if(!f.open(QIODevice::WriteOnly))
		qFatal("Could not create data file %s: %s", qUtf8Printable(path), qUtf8Printable(f.errorString()));
	f.write("a,b\n1,2\n");
	f.close();
	return path;
}

} // namespace


// ── isDataFileType(FileType) ───────────────────────────────────────────────

void TestParsedArguments::testIsDataFileType()
{
	// Types that ARE data files
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::csv));
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::txt));
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::tsv));
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::sav));
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::ods));
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::xlsx));
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::xls));
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::rdata));
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::rds));
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::dta));
	QVERIFY(ParsedArguments::isDataFileType(Utils::FileType::zsav));

	// Types that are NOT data files
	QVERIFY(!ParsedArguments::isDataFileType(Utils::FileType::empty));
	QVERIFY(!ParsedArguments::isDataFileType(Utils::FileType::unknown));
	QVERIFY(!ParsedArguments::isDataFileType(Utils::FileType::jasp));
	QVERIFY(!ParsedArguments::isDataFileType(Utils::FileType::html));
	QVERIFY(!ParsedArguments::isDataFileType(Utils::FileType::pdf));
	QVERIFY(!ParsedArguments::isDataFileType(Utils::FileType::database));
}

// ── isDataFileType(QString) ────────────────────────────────────────────────

void TestParsedArguments::testIsDataFileTypeFromPath()
{
	QVERIFY( ParsedArguments::isDataFileType("data.csv"));
	QVERIFY( ParsedArguments::isDataFileType("data.sav"));
	QVERIFY( ParsedArguments::isDataFileType("data.xlsx"));
	QVERIFY( ParsedArguments::isDataFileType("archive.rdata"));
	QVERIFY(!ParsedArguments::isDataFileType("results.jasp"));
	QVERIFY(!ParsedArguments::isDataFileType("output.html"));
	QVERIFY(!ParsedArguments::isDataFileType("output.pdf"));
	QVERIFY(!ParsedArguments::isDataFileType("noextension"));
}

// ── getTypeFromFileName case-insensitive ───────────────────────────────────

void TestParsedArguments::testGetTypeFromFileNameCaseInsensitive()
{
	// Lowercase (should already work)
	QCOMPARE(Utils::getTypeFromFileName("data.csv"),			Utils::FileType::csv);
	QCOMPARE(Utils::getTypeFromFileName("data.sav"),			Utils::FileType::sav);
	QCOMPARE(Utils::getTypeFromFileName("data.jasp"),			Utils::FileType::jasp);

	// Uppercase (was broken before the fix)
	QCOMPARE(Utils::getTypeFromFileName("DATA.CSV"),			Utils::FileType::csv);
	QCOMPARE(Utils::getTypeFromFileName("DATA.SAV"),			Utils::FileType::sav);
	QCOMPARE(Utils::getTypeFromFileName("DATA.JASP"),			Utils::FileType::jasp);

	// Mixed case
	QCOMPARE(Utils::getTypeFromFileName("Data.Csv"),			Utils::FileType::csv);
	QCOMPARE(Utils::getTypeFromFileName("Data.Sav"),			Utils::FileType::sav);
	QCOMPARE(Utils::getTypeFromFileName("Data.Jasp"),			Utils::FileType::jasp);

	// Directory with dots should not match
	QCOMPARE(Utils::getTypeFromFileName("/home/My.Data/file"),	Utils::FileType::empty);
	QCOMPARE(Utils::getTypeFromFileName("..jasp"),				Utils::FileType::jasp); // Only a single leading dot makes a hidden file without extension
	QCOMPARE(Utils::getTypeFromFileName(".hidden"),				Utils::FileType::empty);

	// No extension
	QCOMPARE(Utils::getTypeFromFileName("noextension"),			Utils::FileType::empty);

	// Unknown extension
	QCOMPARE(Utils::getTypeFromFileName("file.fakeext"),		Utils::FileType::unknown);
	QCOMPARE(Utils::getTypeFromFileName("FILE.FAKEEXT"),		Utils::FileType::unknown);
}

// ── constructor — no arguments ─────────────────────────────────────────────

void TestParsedArguments::testNoArguments()
{
	ArgArray a({});
	ParsedArguments pa(a.argc, a.argv());

	QCOMPARE(pa.save,					false);
	QCOMPARE(pa.logToFile,				false);
	QCOMPARE(pa.hideJASP,				false);
	QCOMPARE(pa.safeGraphics,			false);
	QCOMPARE(pa.newData,				false);
	QCOMPARE(pa.exportType, ExportType::Html);
	QCOMPARE(pa.keepJASPOpenAfterExporting, false);
	QCOMPARE(pa.unitTest,				false);
	QCOMPARE(pa.unitTestRecursive,		false);
	QCOMPARE(pa.syncDataFileRecursive,	false);
	QCOMPARE(pa.mainFileIsJaspFile,		false);
	QCOMPARE(pa.timeOut,				10);
	QVERIFY(!pa.mainFilePath.exists());
	QVERIFY(pa.dataFiles.empty());
}

// ── boolean flags ──────────────────────────────────────────────────────────

void TestParsedArguments::testBooleanFlags()
{
	auto check = [](const char* flag, bool ParsedArguments::* member)
	{
		ArgArray a({flag});
		ParsedArguments pa(a.argc, a.argv());
		QVERIFY2(pa.*member, flag);
	};

	check("--save",				&ParsedArguments::save);
	check("--logToFile",		&ParsedArguments::logToFile);
	check("--hide",				&ParsedArguments::hideJASP);
	check("--safeGraphics",		&ParsedArguments::safeGraphics);
	check("--newData",			&ParsedArguments::newData);

	//These flags only exist in PRO mode; elsewhere they are passed on to Qt as unrecognized options.
	AppInfo::setProMode(true);
	check("--keepJASPOpen",		&ParsedArguments::keepJASPOpenAfterExporting);
	AppInfo::setProMode(false);
}

// ── --timeOut=N ────────────────────────────────────────────────────────────

void TestParsedArguments::testTimeoutDefault()
{
	ArgArray a({});
	ParsedArguments pa(a.argc, a.argv());
	QCOMPARE(pa.timeOut, 10);
}

void TestParsedArguments::testTimeoutParsing()
{
	auto check = [](const char* arg, int expected)
	{
		ArgArray a({arg});
		ParsedArguments pa(a.argc, a.argv());
		QCOMPARE(pa.timeOut, expected);
	};

	check("--timeOut=1",  1);
	check("--timeOut=30", 30);
	check("--timeOut=60", 60);
}

void TestParsedArguments::testTimeoutInvalidKeepsDefault()
{
	// Non-numeric value: stoi throws, convertedChars stays 0, timeout unchanged
	ArgArray a({"--timeOut=notanumber"});
	ParsedArguments pa(a.argc, a.argv());
	QCOMPARE(pa.timeOut, 10);
}

// ── positional .jasp file ─────────────────────────────────────────────────

void TestParsedArguments::testJaspFilePositionalArg()
{
	QTemporaryDir dir;
	QVERIFY(dir.isValid());
	QString jaspPath = createTempJaspFile(dir);

	ArgArray a({jaspPath});
	ParsedArguments pa(a.argc, a.argv());

	QCOMPARE(pa.mainFileIsJaspFile, true);
	QCOMPARE(pa.mainFilePath.absoluteFilePath(), QFileInfo(jaspPath).absoluteFilePath());
	QVERIFY(pa.dataFiles.empty());
	QCOMPARE(pa.syncDataFileRecursive, false);
}

// ── .jasp + data files ────────────────────────────────────────────────────

void TestParsedArguments::testJaspFileWithOneDataFile()
{
	AppInfo::setProMode(true); //a data file following a JASP file is only parsed in PRO mode

	QTemporaryDir dir;
	QVERIFY(dir.isValid());
	QString jaspPath = createTempJaspFile(dir);
	QString csvPath  = createTempDataFile(dir);

	ArgArray a({jaspPath, csvPath});
	ParsedArguments pa(a.argc, a.argv());

	QCOMPARE(pa.mainFileIsJaspFile, true);
	QCOMPARE((int)pa.dataFiles.size(), 1);
	QCOMPARE(pa.dataFiles[0].absoluteFilePath(), QFileInfo(csvPath).absoluteFilePath());
	// One data file: syncDataFileRecursive stays false
	QCOMPARE(pa.syncDataFileRecursive, false);
}

void TestParsedArguments::testJaspFileWithMultipleDataFiles()
{
	AppInfo::setProMode(true); //data files following a JASP file are only parsed in PRO mode

	QTemporaryDir dir;
	QVERIFY(dir.isValid());
	QString jaspPath = createTempJaspFile(dir);
	QString csv1     = createTempDataFile(dir, "data1.csv");
	QString csv2     = createTempDataFile(dir, "data2.csv");

	ArgArray a({jaspPath, csv1, csv2});
	ParsedArguments pa(a.argc, a.argv());

	QCOMPARE(pa.mainFileIsJaspFile, true);
	QCOMPARE((int)pa.dataFiles.size(), 2);
	// Two or more data files → syncDataFileRecursive
	QCOMPARE(pa.syncDataFileRecursive, true);
}

// ── --inputDataDir ─────────────────────────────────────────────────────────

void TestParsedArguments::testInputDataDir()
{
	AppInfo::setProMode(true); //--inputDataDir is only parsed in PRO mode

	QTemporaryDir dataDir;
	QVERIFY(dataDir.isValid());

	ArgArray a({"--inputDataDir", dataDir.path()});
	ParsedArguments pa(a.argc, a.argv());

	QCOMPARE(pa.syncDataFileRecursive, true);
	QCOMPARE((int)pa.inputDataDirs.size(), 1);
	QCOMPARE(pa.inputDataDirs[0].absoluteFilePath(), QFileInfo(dataDir.path()).absoluteFilePath());
}

void TestParsedArguments::testMultipleInputDataDirs()
{
	AppInfo::setProMode(true); //--inputDataDir is only parsed in PRO mode

	QTemporaryDir dataDir1, dataDir2;
	QVERIFY(dataDir1.isValid());
	QVERIFY(dataDir2.isValid());

	ArgArray a({"--inputDataDir", dataDir1.path(), "--inputDataDir", dataDir2.path()});
	ParsedArguments pa(a.argc, a.argv());

	// A second --inputDataDir adds a folder instead of replacing the first one
	QCOMPARE(pa.syncDataFileRecursive, true);
	QCOMPARE((int)pa.inputDataDirs.size(), 2);
	QCOMPARE(pa.inputDataDirs[0].absoluteFilePath(), QFileInfo(dataDir1.path()).absoluteFilePath());
	QCOMPARE(pa.inputDataDirs[1].absoluteFilePath(), QFileInfo(dataDir2.path()).absoluteFilePath());
}

// ── allDataFiles ───────────────────────────────────────────────────────────

void TestParsedArguments::testAllDataFiles()
{
	AppInfo::setProMode(true); //data files after a JASP file and --inputDataDir are only parsed in PRO mode

	QTemporaryDir dir;
	QVERIFY(dir.isValid());
	QVERIFY(QDir(dir.path()).mkpath("data/sub"));
	QVERIFY(QDir(dir.path()).mkpath("other"));

	QString jaspPath = createTempJaspFile(dir);
	QString aCsv     = createTempDataFile(dir, "data/a.csv");
	QString bSav     = createTempDataFile(dir, "data/sub/b.sav");
	QString dXlsx    = createTempDataFile(dir, "other/d.xlsx");
	createTempDataFile(dir, "data/results.html");	// not a data file
	createTempJaspFile(dir, "data/sub/template.jasp");	// not a data file either

	// a.csv is given by itself and is also in data, and data/sub is given by itself as well as being part of data
	ArgArray a({jaspPath, aCsv,
		"--inputDataDir", dir.path() + "/data",
		"--inputDataDir", dir.path() + "/data/sub",
		"--inputDataDir", dir.path() + "/other"});
	ParsedArguments pa(a.argc, a.argv());

	std::vector<QFileInfo> dataFiles = pa.allDataFiles();

	// Every data file once, in the order they were found: the ones given by themselves first, then folder by folder
	QCOMPARE((int)dataFiles.size(), 3);
	QCOMPARE(dataFiles[0].absoluteFilePath(), QFileInfo(aCsv).absoluteFilePath());
	QCOMPARE(dataFiles[1].absoluteFilePath(), QFileInfo(bSav).absoluteFilePath());
	QCOMPARE(dataFiles[2].absoluteFilePath(), QFileInfo(dXlsx).absoluteFilePath());
}

// ── --outputDir ────────────────────────────────────────────────────────────

void TestParsedArguments::testOutputDir()
{
	AppInfo::setProMode(true); //--outputDir is only parsed in PRO mode

	QTemporaryDir outDir;
	QVERIFY(outDir.isValid());

	ArgArray a({"--outputDir", outDir.path()});
	ParsedArguments pa(a.argc, a.argv());

	QCOMPARE(pa.outputDir.absoluteFilePath(), QFileInfo(outDir.path()).absoluteFilePath());
}

// ── --unitTest ─────────────────────────────────────────────────────────────

void TestParsedArguments::testUnitTestFlag()
{
	QTemporaryDir dir;
	QVERIFY(dir.isValid());
	QString jaspPath = createTempJaspFile(dir);

	ArgArray a({"--unitTest", jaspPath});
	ParsedArguments pa(a.argc, a.argv());

	QCOMPARE(pa.unitTest, true);
	QCOMPARE(pa.mainFilePath.absoluteFilePath(), QFileInfo(jaspPath).absoluteFilePath());
	// --unitTest doesn't set mainFileIsJaspFile; that's only for positional args
	QCOMPARE(pa.mainFileIsJaspFile, false);
}

// ── --unitTestRecursive ────────────────────────────────────────────────────

void TestParsedArguments::testUnitTestRecursiveFlag()
{
	QTemporaryDir dir;
	QVERIFY(dir.isValid());

	ArgArray a({"--unitTestRecursive", dir.path()});
	ParsedArguments pa(a.argc, a.argv());

	QCOMPARE(pa.unitTestRecursive, true);
	QCOMPARE(pa.mainFilePath.absoluteFilePath(), QFileInfo(dir.path()).absoluteFilePath());
}

// ── combined output flags ─────────────────────────────────────────────────

void TestParsedArguments::testCombinedOutputFlags()
{
	AppInfo::setProMode(true); //the export/output flags combination is only parsed in PRO mode

	QTemporaryDir dir;
	QVERIFY(dir.isValid());
	QString jaspPath = createTempJaspFile(dir);
	QString csvPath  = createTempDataFile(dir);
	QTemporaryDir outDir;
	QVERIFY(outDir.isValid());

	ArgArray a({jaspPath, csvPath,
		"--exportType=Pdf", "--outputDir", outDir.path(),
		"--exportType=No", "--keepJASPOpen", "--hide"});
	ParsedArguments pa(a.argc, a.argv());

	QCOMPARE(pa.mainFileIsJaspFile,			true);
	QCOMPARE((int)pa.dataFiles.size(),		1);
	QCOMPARE(pa.exportType, ExportType::No);
	QCOMPARE(pa.keepJASPOpenAfterExporting,	true);
	QCOMPARE(pa.hideJASP,					true);
	QCOMPARE(pa.outputDir.absoluteFilePath(), QFileInfo(outDir.path()).absoluteFilePath());
}

// ── several unrelated flags together ──────────────────────────────────────

void TestParsedArguments::testMultipleFlagsIndependent()
{
	ArgArray a({"--save", "--logToFile", "--safeGraphics", "--exportType=Pdf", "--timeOut=5"});
	ParsedArguments pa(a.argc, a.argv());

	QCOMPARE(pa.save,			true);
	QCOMPARE(pa.logToFile,		true);
	QCOMPARE(pa.safeGraphics,	true);
	AppInfo::setProMode(true);
	{
		ArgArray a({"--save", "--logToFile", "--safeGraphics", "--exportType=Pdf", "--timeOut=5"});
		ParsedArguments paPro(a.argc, a.argv());
		QCOMPARE(paPro.save,		true);
		QCOMPARE(paPro.exportType, ExportType::Pdf);
		QCOMPARE(paPro.timeOut,		5);
	}
	AppInfo::setProMode(false);
	QCOMPARE(pa.timeOut,		5);
	// Everything else stays default
	QCOMPARE(pa.hideJASP,		false);
	QCOMPARE(pa.unitTest,		false);
}


QTEST_MAIN(TestParsedArguments)
