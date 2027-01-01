#include "dirs.h"
#include "qutils.h"
#include "testengine.h"
#include <QThread>
#include <QSignalSpy>
#include <QFile>
#include <QTextStream>
#include <QElapsedTimer>
#include <QFile>
#include "testinfo.h"
#include "tempfiles.h"
#include "processinfo.h"
#include "engine/enginesync.h"
#include "utilities/appdirs.h"
#include "data/datasetpackage.h"
#include "data/importers/csvimporter.h"
#include "engine/enginerepresentation.h"
#include "columnencoder.h"
#include "utilities/settings.h"
#include "utilities/desktopcommunicator.h"
#include "filter.h"
#include "databaseinterface.h"
#include "variableinfo.h"
#include "scriptconstructormodel.h"
#include "scriptnode.h"
#include "scriptconstructorregistry.h"
#include "datasetrecipes.h"

#include <json/json.h>
#include <random>
#include <functional>
#include <cmath>
#include <algorithm>
#include "appinfo.h"
#include "qquick/rcommander.h"
#include "enginedefinitions.h"
#include <QStandardPaths>

namespace
{
	///A library with jaspBase and its dependencies: the batch R code serializes with jsonlite, which an engine only
	///has once a module (and so jaspBase) is loaded in it, as JASP does before anything runs in the R console.
	QString batchModuleLib()
	{
		QString lib = qgetenv("JASP_TEST_MODULE_LIB");

		if(lib.isEmpty()) //The library of the installed jaspDescriptives module, as AppDirs::userModulesLibDir() gives it in JASP itself
			lib = QStandardPaths::writableLocation(QStandardPaths::GenericDataLocation) + "/JASP/JASP/Modules/" + QString::fromStdString(AppInfo::getMinCompatVersion()) + "/module_libs/jaspDescriptives";

		return QDir(lib + "/jaspBase").exists() && QDir(lib + "/jsonlite").exists() ? lib : QString();
	}

	///Puts the module library on the engine's library path and loads jaspBase, the way a module load request from JASP does
	bool loadJaspBase(EngineRepresentation * engine, const QString & moduleLib)
	{
		Json::Value request			= Json::objectValue;
		request["moduleRequest"]	= moduleStatusToString(moduleStatus::loading);
		request["moduleName"]		= "jaspDescriptives";
		request["moduleLibPaths"]	= "c('" + fq(moduleLib) + "', .libPaths())";
		request["moduleCode"]		= "library('jaspBase');\nreturn('succes!')";

		engine->runModuleLoadRequestOnProcess(request);

		QElapsedTimer timer;
		timer.start();
		while(engine->moduleLoading() && timer.elapsed() < 120000)
			QTest::qWait(50);

		return engine->moduleLoaded() && engine->idle();
	}
}

void TestEngine::initTestCase()
{

}

void TestEngine::init()
{
	Settings::informSettingsThatThisIsATest(); //For deterministic Settings behaviour, as in TestAll.
	TempFiles	::	clearSessionDir();
	Dirs		::	setLocalAppdataDir(AppDirs::appData(false).toStdString());
	TempFiles	::	init(ProcessInfo::currentPID()); // needed here so that the LRNAM can be passed the session directory

	_pkg		=	new DataSetPackage(this);
	_importer	=	new CSVImporter();
	_engines	=	new EngineSync(this);

	_engines	->	start();
	_engineRep	=	_engines->createNewEngine(true, 0);
	_importer	->	loadDataSet(fq(_testLibrary().absoluteFilePath("csv/debug.csv")), _pkg->createDataSet(), [](int i){});
	_data		=	_pkg->dataSet();
}

void TestEngine::cleanup()
{
	if(_engineRep)
		_engineRep->shutEngineDown();
	
	//Gets cleaned up by EngineSync
	_engineRep = nullptr;

	delete _engines;
	_engines = nullptr;

	DatabaseInterface::singleton()->close();
	DatabaseInterface::singleton()->closeInterfaces();

	delete _pkg;
	_pkg = nullptr;

	_data = nullptr;

	delete _importer;
	_importer = nullptr;
}

void TestEngine::testComputedAfterOpeningAnotherFile()
{
	//The engine that is already there also reports to the workspace of the next file
	_pkg->reset();

	DataSet * input = _pkg->createDataSet();
	input->setColumnCount(1);
	input->setRowCount(3);
	Column * column = input->createComputedColumn("computed", columnType::scale, computedColumnType::rCode);
	QVERIFY(column);
	column->invalidate();

	emit _engineRep->computeColumnSucceeded(input->id(), "computed", "", false);
	QTRY_VERIFY(!column->invalidated());

	emit _engineRep->computeColumnSucceeded(input->id(), "computed", "It failed", false);
	QTRY_COMPARE(column->error(), std::string("It failed"));

	DataSet * computed = _pkg->createDataSet();
	computed->setDataSetType(computedDataSetType::rCode);
	computed->setInvalidated(true);

	emit _engineRep->computeDataSetSucceeded(computed->id(), "It failed", false);
	QTRY_COMPARE(computed->error(), std::string("It failed"));
	QVERIFY(computed->invalidated());

	emit _engineRep->computeDataSetSucceeded(computed->id(), "", true);
	QTRY_VERIFY(!computed->invalidated());
	QCOMPARE(computed->error(), std::string(""));

	//But a reply does not reach the workspace that comes after its own
	const int oldId = input->id();
	emit _engineRep->computeColumnSucceeded(oldId, "computed", "", false);

	_pkg->reset();
	DataSet * other = _pkg->createDataSet();
	QCOMPARE(other->id(), oldId);
	other->setColumnCount(1);
	other->setRowCount(3);
	Column * column2 = other->createComputedColumn("computed", columnType::scale, computedColumnType::rCode);
	column2->invalidate();
	QTest::qWait(50);
	QVERIFY(column2->invalidated());

	other->setDataSetType(computedDataSetType::rCode);
	other->setInvalidated(true);
	emit _engineRep->computeDataSetSucceeded(oldId, "", true);

	_pkg->reset();
	other = _pkg->createDataSet();
	QCOMPARE(other->id(), oldId);
	other->setDataSetType(computedDataSetType::rCode);
	other->setInvalidated(true);
	QTest::qWait(50);
	QVERIFY(other->invalidated());
}

void TestEngine::testComputedColumns()
{
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");
	
	_engines->startStoppedEngine(_engineRep);
	
	// int dataSetId, const QString & columnName, const QString & warning, bool dataChanged
	QSignalSpy spy(_engineRep, SIGNAL(computeColumnSucceeded(int, const QString &, const QString &, bool))); 
	
	QVERIFY2(spy.isValid(),	"Spy is broken!");
	
	if(!_data->column("V1")->hasLabels())
		_data->column("V1")->noLabelsToLabels();	
		
	Column * col = _data->column("contBinom");
	col->setCodeType(computedColumnType::rCode);
	col->setRCode("V1");
	
	_engines->computeColumn(_data->id(), "contBinom", tq(col->rCode()), columnType::ordinal);
	
	spy.wait();
	
	QVERIFY2(spy.count() == 1,	"Did not get a response");
	
	QVariantList response = spy.takeFirst();
	spy.clear();
	
	QVERIFY2(response[0].toInt() == _data->id(),	"Did not get the right dataSet back in response");
	QVERIFY2(response[1].toString() == "contBinom",	"Did not get the right column back in response");
	QVERIFY2(response[2].toString() == "",			"Got a warning!");
	QVERIFY2(response[3].toBool(),					"Did not get dataChanged back in response");

	col->checkForUpdates();
	

	Json::Value		jsonContBinom	= col->jsonForCompare(),
					jsonV1			= _data->column("V1")->jsonForCompare();

	std::cout << jsonContBinom.toStyledString() << "\n" << jsonV1.toStyledString() << std::endl;
	
	QVERIFY2(jsonContBinom["labels"] == jsonV1["labels"], "Labels are not the same");
	QVERIFY2(jsonContBinom["data"]   == jsonV1["data"],   "Data is not the same");



	//Now lets see if it can also not be the same:
	col->setRCode("V1+1");

	_engines->computeColumn(_data->id(), "contBinom", tq(col->rCode()), columnType::scale);

	spy.wait();

	QVERIFY2(spy.count() == 1,	"Did not get a response");

	response = spy.takeFirst();
	spy.clear();

	QVERIFY2(response[0].toInt() == _data->id(),	"Did not get the right dataSet back in response");
	QVERIFY2(response[1].toString() == "contBinom",	"Did not get the right column back in response");
	QVERIFY2(response[2].toString() == "",			"Got a warning!");
	QVERIFY2(response[3].toBool(),					"Did not get dataChanged back in response");

	col->checkForUpdates();

	jsonContBinom	= _data->column("contBinom")->jsonForCompare();
	jsonV1			= _data->column("V1")->jsonForCompare();
	
	std::cerr << jsonContBinom["labels"].toStyledString() << "\n" << jsonV1["labels"].toStyledString() << std::endl;

	QVERIFY2(jsonContBinom["data"]   != jsonV1["data"],   "Data is the same, but they shouldnt be");

	Column * col2 = _data->column("contcor1");
	col2->setCodeType(computedColumnType::rCode);
	col2->setRCode("contBinom-1"); //Should make it the same as V1 again
	
	if(!col2->hasLabels())
		col2->noLabelsToLabels();

	_engines->computeColumn(_data->id(), "contcor1", tq(col2->rCode()), columnType::scale);

	spy.wait();

	QVERIFY2(spy.count() == 1,	"Did not get a response");

	response = spy.takeFirst();
	spy.clear();

	QVERIFY2(response[0].toInt() == _data->id(),	"Did not get the right dataSet back in response");
	QVERIFY2(response[1].toString() == "contcor1",	"Did not get the right column back in response");
	QVERIFY2(response[2].toString() == "",			"Got a warning!");
	QVERIFY2(response[3].toBool(),					"Did not get dataChanged back in response");

	col2->checkForUpdates();

	Json::Value		jsonContCor1	= col2->jsonForCompare();

	//std::cout << jsonContCor1.toStyledString() /*<< "\n" << jsonV1.toStyledString()*/ << std::endl;

	QVERIFY2(jsonContCor1["data"]   == jsonV1["data"],   "Data is not the same");
	QVERIFY2(jsonContCor1["labels"] == jsonV1["labels"], "Labels are not the same");

	//Computing it again gives the same values, which is not an error
	_engines->computeColumn(_data->id(), "contcor1", tq(col2->rCode()), columnType::scale);

	spy.wait();

	QCOMPARE(spy.count(), 1);

	response = spy.takeFirst();

	QCOMPARE(response[2].toString(), QString());
	QVERIFY(!response[3].toBool());
}

void TestEngine::testComputedColumnCascade()
{
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	_engines->startStoppedEngine(_engineRep);

	//The cascade dispatches computed columns from the data layer back to the engine via this
	//connection (normally set up by MainWindow). Replicate it here so the test can exercise it.
	connect(DataSetPackage::pkg(), &DataSetPackage::runComputedColumn, _engines, &EngineSync::computeColumn, Qt::QueuedConnection);

	QSignalSpy spy(_engineRep, SIGNAL(computeColumnSucceeded(int, const QString &, const QString &, bool)));

	QVERIFY2(spy.isValid(),	"Spy is broken!");

	Column * colA = _data->column("contBinom");
	Column * colB = _data->column("contcor1");

	colA->setCodeType(computedColumnType::rCode);
	colB->setCodeType(computedColumnType::rCode);

	//colB depends on colA, so it may only run after colA has been validated.
	colA->setRCode("V1");
	colB->setRCode("contBinom-1");

	QVERIFY2(colA->invalidated(),	"contBinom should be invalidated after setting its code");
	QVERIFY2(colB->invalidated(),	"contcor1 should be invalidated after setting its code");

	//colA is still invalidated, so colB (which depends on it) must not be runnable yet.
	QVERIFY2(colB->iShouldBeSentAgain() == false,	"contcor1 should not run while its dependency contBinom is still invalidated");

	//Run colA; the connected coordinator should validate it and cascade so that colB gets dispatched too.
	_engines->computeColumn(_data->id(), "contBinom", tq(colA->rCode()), columnType::scale);

	bool gotColA = false, gotColB = false;

	//Give the engine plenty of time: the very first engine/R initialization in a fresh session can be slow.
	while((!gotColA || !gotColB) && spy.wait(120000))
	{
		while(spy.count() > 0)
		{
			QVariantList response = spy.takeFirst();
			if(response[1].toString() == "contBinom")	gotColA = true;
			else if(response[1].toString() == "contcor1") gotColB = true;
		}
	}

	QVERIFY2(gotColA,	"contBinom never reported as computed");
	QVERIFY2(gotColB,	"contcor1 never ran: the cascade from contBinom to its dependents is broken");

	colA->checkForUpdates();
	colB->checkForUpdates();

	//The coordinator validates/depends dispatch happens through QueuedConnections, so let the
	//event loop settle before checking the final invalidation state.
	QElapsedTimer	waitTimer;
	waitTimer.start();
	while((colA->invalidated() || colB->invalidated()) && waitTimer.elapsed() < 5000)
		QCoreApplication::processEvents();

	QVERIFY2(!colA->invalidated(),	"contBinom should be validated after a successful compute");
	QVERIFY2(!colB->invalidated(),	"contcor1 should be validated after its dependency ran");

	disconnect(DataSetPackage::pkg(), &DataSetPackage::runComputedColumn, _engines, &EngineSync::computeColumn);
}

void TestEngine::testComputedDataSet()
{
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	_engines->startStoppedEngine(_engineRep);

	//The dispatch goes through this connection (normally set up by MainWindow), replicate it here.
	connect(DataSetPackage::pkg(), &DataSetPackage::runComputedDataSet, _engines, &EngineSync::computeDataSet, Qt::QueuedConnection);
	//...and the filter dispatch too: a compute invalidates the computed dataset's own default
	//filter (its rows changed, runFilters), and the dispatch gate holds downstream computes
	//until that filter's fresh mask has landed - exactly like production.
	connect(DataSetPackage::pkg(), &DataSetPackage::sendFilterByName, _engines, &EngineSync::sendFilterByName, Qt::QueuedConnection);

	QSignalSpy spy(_engineRep, SIGNAL(computeDataSetSucceeded(int, const QString &, bool)));

	QVERIFY2(spy.isValid(),	"Spy is broken!");

	DataSet * computed = Workspace::singleton()->createComputedDataSet("computedOut", _data->defaultFilter()->id());

	QVERIFY2(computed,						"Could not create computed dataset!");
	QVERIFY2(computed->isComputed(),		"Computed dataset should be marked as computed!");
	QVERIFY2(computed->defaultInputDataSet() == _data,	"Computed dataset should reference the input dataset!");
	QVERIFY2(computed->invalidated(),		"Computed dataset should start out invalidated!");

	computed->setRCode("data.frame(x = contBinom, y = V1 + 1)");

	QVERIFY2(computed->invalidated(),		"Setting rCode should keep the dataset invalidated");

	//setRCode() dispatches it (through checkForDependentDatasetsToBeSent) once the engine is idle.
	bool gotIt = false;
	while(!gotIt && spy.wait(120000))
	{
		while(spy.count() > 0)
		{
			QVariantList response = spy.takeFirst();
			if(response[0].toInt() == computed->id())
				gotIt = true;
		}
	}

	QVERIFY2(gotIt,	"Computed dataset never reported as computed");

	computed->checkForUpdates();

	//The coordinator validates the dataset through QueuedConnections, so let the event loop settle.
	QElapsedTimer	waitTimer;
	waitTimer.start();
	while(computed->invalidated() && waitTimer.elapsed() < 5000)
		QCoreApplication::processEvents();

	QVERIFY2(!computed->invalidated(),	"Computed dataset should be validated after a successful compute");
	QVERIFY2(computed->column("x"),		"Computed dataset should have the produced column x");
	QVERIFY2(computed->column("y"),		"Computed dataset should have the produced column y");
	QVERIFY2(computed->rowCount() == _data->rowCount(),	"Computed dataset should have the same number of rows as its input");

	//The compute changed the dataset's rows, so its default filter re-runs (runFilters); the
	//dispatch gate holds the downstream compute until that fresh mask has landed. The first
	//dbLoad of the INPUT dataset's own filter can also funnel its stored invalidated flag
	//through the walk (which re-marks this dataset as its consumer) - so wait for the whole
	//dataset+filter pair to settle before asserting the gate state.
	QElapsedTimer	filterWait;
	filterWait.start();
	while((computed->invalidated() || computed->defaultFilter()->invalidated()) && filterWait.elapsed() < 30000)
	{
		QCoreApplication::processEvents();
		QThread::msleep(10);	//do not spin a core on loaded machines; the bound is generous anyway
	}
	QVERIFY2(!computed->invalidated(),					"the computed dataset never settled after its compute");
	QVERIFY2(!computed->defaultFilter()->invalidated(), "the computed dataset's own default filter never re-ran after the compute");

	//A second computed dataset that uses the first one as its input must wait for it to be valid,
	//then cascade.
	DataSet * computed2 = Workspace::singleton()->createComputedDataSet("computedOut2", computed->defaultFilter()->id());

	QVERIFY2(computed2,						"Could not create dependent computed dataset!");
	computed2->setRCode("data.frame(z = x * 2)");

	QVERIFY2(computed2->iShouldBeSentAgain(),	"Dependent computed dataset should be runnable once its input is valid");

	//computed is already valid, so dispatch computed2 and wait for it.
	bool gotIt2 = false;
	while(!gotIt2 && spy.wait(120000))
	{
		while(spy.count() > 0)
		{
			QVariantList response = spy.takeFirst();
			if(response[0].toInt() == computed2->id())
				gotIt2 = true;
		}
	}

	QVERIFY2(gotIt2,	"Dependent computed dataset never ran: the dataset cascade is broken");

	computed2->checkForUpdates();

	QElapsedTimer	waitTimer2;
	waitTimer2.start();
	while(computed2->invalidated() && waitTimer2.elapsed() < 5000)
		QCoreApplication::processEvents();

	QVERIFY2(!computed2->invalidated(),	"Dependent computed dataset should be validated after its input ran");
	QVERIFY2(computed2->column("z"),		"Dependent computed dataset should have the produced column z");

	//Regression guard against the infinite-recompute loop. The deterministic oracle is the *state*: a
	//recompute livelock necessarily leaves a dataset invalidated or wanting to be sent again, because
	//iShouldBeSentAgain() gates every (re)dispatch. This is machine-speed independent, unlike waiting
	//a fixed wall-clock time for a signal that never comes.
	QVERIFY2(!computed->invalidated(),		"Computed dataset should not be invalidated after validation");
	QVERIFY2(!computed->iShouldBeSentAgain(),	"Computed dataset should not want another compute");
	QVERIFY2(!computed2->invalidated(),		"Dependent computed dataset should not be invalidated after validation");
	QVERIFY2(!computed2->iShouldBeSentAgain(),	"Dependent computed dataset should not want another compute");

	//Secondary signal-level guard: after draining and a short settle, no recompute may have arrived.
	while(spy.count() > 0)
		spy.takeFirst();

	QElapsedTimer	settleTimer;
	settleTimer.start();
	while(settleTimer.elapsed() < 1500)
		QCoreApplication::processEvents();

	QCOMPARE(spy.count(), 0);

	disconnect(DataSetPackage::pkg(), &DataSetPackage::runComputedDataSet, _engines, &EngineSync::computeDataSet);
	disconnect(DataSetPackage::pkg(), &DataSetPackage::sendFilterByName, _engines, &EngineSync::sendFilterByName);
}

void TestEngine::testComputedDataSetRecipes()
{
	//The recipe generators' R, run through the REAL engine chain: long-to-wide, a merge whose
	//foreign input rides the qualified-reference sidecar machinery, and wide-to-long back.
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	_engines->startStoppedEngine(_engineRep);
	connect(DataSetPackage::pkg(), &DataSetPackage::runComputedDataSet, _engines, &EngineSync::computeDataSet, Qt::QueuedConnection);
	//...and the filter dispatch: a finished compute invalidates the computed dataset's own
	//default filter (its rows changed), and the dispatch gate holds the next compute in the
	//chain until that filter's fresh mask has landed - exactly like production.
	connect(DataSetPackage::pkg(), &DataSetPackage::sendFilterByName, _engines, &EngineSync::sendFilterByName, Qt::QueuedConnection);

	QSignalSpy spy(_engineRep, SIGNAL(computeDataSetSucceeded(int, const QString &, bool)));
	QVERIFY2(spy.isValid(), "Spy is broken!");

	auto waitComputed = [&](DataSet * dataSet) -> bool
	{
		bool gotIt = false;
		while(!gotIt && spy.wait(120000))
		{
			while(spy.count() > 0)
			{
				QVariantList response = spy.takeFirst();
				if(response[0].toInt() == dataSet->id())
					gotIt = true;
			}
		}
		if(!gotIt)
			return false;

		dataSet->checkForUpdates();

		QElapsedTimer waitTimer;
		waitTimer.start();
		while(dataSet->invalidated() && waitTimer.elapsed() < 5000)
			QCoreApplication::processEvents();

		return !dataSet->invalidated();
	};

	auto columnRefJson = [](const std::string & name, const std::string & dataSetTitle = "", const std::string & filterName = "", int columnType = -1)
	{
		Json::Value ref;
		ref["columnName"] = name;
		if(!dataSetTitle.empty())	ref["dataSetTitle"]	= dataSetTitle;
		if(!filterName.empty())		ref["filterName"]	= filterName;
		if(columnType > 0)			ref["columnType"]	= columnType;
		return ref;
	};

	// --- long to wide: V1 identifies the rows, facGender's levels (f/m) become columns ---
	DataSet * wide = Workspace::singleton()->createComputedDataSet("recipeWide", _data->defaultFilter()->id());
	QVERIFY2(wide, "Could not create the wide dataset!");

	Json::Value longParams;
	longParams["idColumns"] = Json::Value(Json::arrayValue);
	longParams["idColumns"].append(columnRefJson("V1"));
	longParams["conditionColumns"] = Json::Value(Json::arrayValue);
	longParams["conditionColumns"].append(columnRefJson("facGender"));
	longParams["measureColumns"] = Json::Value(Json::arrayValue);
	longParams["measureColumns"].append(columnRefJson("contNormal"));

	wide->setRCode(DataSetRecipes::longToWideRCode(longParams));
	QVERIFY2(waitComputed(wide), "The long-to-wide recipe never computed");
	QVERIFY2(wide->column("V1"),				"The wide dataset lost the id column");
	QVERIFY2(wide->column("contNormal.f"),		"The wide dataset should have contNormal.f");
	QVERIFY2(wide->column("contNormal.m"),		"The wide dataset should have contNormal.m");

	// --- merge: the wide dataset (primary, bare) with the raw data (foreign, qualified refs) ---
	DataSet * merged = Workspace::singleton()->createComputedDataSet("recipeMerged", wide->defaultFilter()->id());
	QVERIFY2(merged, "Could not create the merged dataset!");

	Json::Value mergeParams;
	mergeParams["inputs"] = Json::Value(Json::arrayValue);
	Json::Value input1;
	input1["keyColumns"] = Json::Value(Json::arrayValue);
	input1["keyColumns"].append(columnRefJson("V1"));
	input1["columns"] = Json::Value(Json::arrayValue);
	input1["columns"].append(columnRefJson("contNormal.f"));
	mergeParams["inputs"].append(input1);
	Json::Value input2;
	input2["keyColumns"] = Json::Value(Json::arrayValue);
	input2["keyColumns"].append(columnRefJson("V1", fq(_data->title())));
	input2["columns"] = Json::Value(Json::arrayValue);
	input2["columns"].append(columnRefJson("contExpon", fq(_data->title())));
	mergeParams["inputs"].append(input2);
	mergeParams["joins"] = Json::Value(Json::arrayValue);
	Json::Value join;
	join["type"] = "inner";
	mergeParams["joins"].append(join);

	merged->setRCode(DataSetRecipes::mergeRCode(mergeParams));
	QVERIFY2(waitComputed(merged), "The merge recipe never computed");
	QVERIFY2(merged->column("V1"),				"The merged dataset lost the key column");
	QVERIFY2(merged->column("contNormal.f"),	"The merged dataset should carry the first input's column");
	QVERIFY2(merged->column("contExpon"),		"The merged dataset should carry the foreign input's column");
	QVERIFY2(merged->rowCount() == _data->rowCount(), "An inner merge on the unique key keeps every row");

	// --- wide to long: back from the wide shape, both gender levels stacked ---
	DataSet * longAgain = Workspace::singleton()->createComputedDataSet("recipeLong", wide->defaultFilter()->id());
	QVERIFY2(longAgain, "Could not create the long dataset!");

	Json::Value wideParams;
	wideParams["idColumns"] = Json::Value(Json::arrayValue);
	wideParams["idColumns"].append(columnRefJson("V1"));
	wideParams["measureGroups"] = Json::Value(Json::arrayValue);
	Json::Value group;
	group["valueColumnName"] = "contNormal";
	group["measureColumns"] = Json::Value(Json::arrayValue);
	group["measureColumns"].append(columnRefJson("contNormal.f"));
	group["measureColumns"].append(columnRefJson("contNormal.m"));
	wideParams["measureGroups"].append(group);
	wideParams["levels"] = Json::Value(Json::arrayValue);
	wideParams["levels"].append("f");
	wideParams["levels"].append("m");
	wideParams["keyColumnName"] = "gender";

	longAgain->setRCode(DataSetRecipes::wideToLongRCode(wideParams));
	QVERIFY2(waitComputed(longAgain), "The wide-to-long recipe never computed");
	QVERIFY2(longAgain->column("V1"),			"The long dataset lost the id column");
	QVERIFY2(longAgain->column("gender"),		"The long dataset should have the levels column");
	QVERIFY2(longAgain->column("contNormal"),	"The long dataset should have the value column");
	QVERIFY2(longAgain->rowCount() == 2 * wide->rowCount(), "Stacking two levels doubles the rows");

	//The reshape must map each group to its value column (a FLAT `varying` is read column-major
	//by reshape and silently shuffles the groups into each other's columns), and the levels
	//column must be a labeled nominal: a character timevar used to be stored as scale - values
	//without labels, which shows up as an empty column in the gui.
	Column * genderCol	= longAgain->column("gender");
	Column * valueCol	= longAgain->column("contNormal");
	Column * fCol		= wide->column("contNormal.f");
	Column * mCol		= wide->column("contNormal.m");
	QVERIFY2(genderCol && valueCol && fCol && mCol, "The long dataset is missing reshaped columns");

	QVERIFY2(genderCol->type() != columnType::scale, "The levels column was stored as scale: values without labels (empty cells in the gui)");

	const stringvec genderValues	= genderCol->valuesAsStrings();
	const stringvec valueValues		= valueCol->valuesAsStrings();
	const stringvec fValues			= fCol->valuesAsStrings();
	const stringvec mValues			= mCol->valuesAsStrings();
	QVERIFY2(genderValues.size() == 2 * fValues.size(), "The levels column does not have one row per level per subject");

	//reshape's long output is TIME-major: all subjects of the first level, then the second.
	const size_t subjects = fValues.size();
	for(size_t r = 0; r < subjects; r++)
	{
		//valuesAsStrings on a labeled column returns the label texts: an unlabeled column
		//(the old empty-cells bug) would read as empty strings here
		QVERIFY2(genderValues[r] == "f", "The first block of rows is not the f level");
		QVERIFY2(genderValues[subjects + r] == "m", "The second block of rows is not the m level");

		//a subject of the other level is NA in this level's wide column: only compare rows
		//where the level actually has a value
		if(!fValues[r].empty())
			QVERIFY2(std::abs(std::stod(valueValues[r]) - std::stod(fValues[r])) < 1e-9, "The f level does not carry the f group's values");
		if(!mValues[r].empty())
			QVERIFY2(std::abs(std::stod(valueValues[subjects + r]) - std::stod(mValues[r])) < 1e-9, "The m level does not carry the m group's values");
	}

	// --- a three-input merge: two chained joins, mixed primary/foreign inputs ---
	DataSet * merged3 = Workspace::singleton()->createComputedDataSet("recipeMerged3", wide->defaultFilter()->id());
	QVERIFY2(merged3, "Could not create the 3-input merged dataset!");

	Json::Value merge3Params;
	merge3Params["inputs"] = Json::Value(Json::arrayValue);
	Json::Value m3in1;	//input 1: the merged dataset (primary, bare refs)
	m3in1["keyColumns"] = Json::Value(Json::arrayValue);
	m3in1["keyColumns"].append(columnRefJson("V1"));
	m3in1["columns"] = Json::Value(Json::arrayValue);
	m3in1["columns"].append(columnRefJson("contNormal.f"));
	merge3Params["inputs"].append(m3in1);
	Json::Value m3in2;	//input 2: the raw data (foreign)
	m3in2["keyColumns"] = Json::Value(Json::arrayValue);
	m3in2["keyColumns"].append(columnRefJson("V1", fq(_data->title())));
	m3in2["columns"] = Json::Value(Json::arrayValue);
	m3in2["columns"].append(columnRefJson("contExpon", fq(_data->title())));
	merge3Params["inputs"].append(m3in2);
	Json::Value m3in3;	//input 3: the reshaped-long dataset (foreign)
	m3in3["keyColumns"] = Json::Value(Json::arrayValue);
	m3in3["keyColumns"].append(columnRefJson("V1", fq(longAgain->title())));
	m3in3["columns"] = Json::Value(Json::arrayValue);
	m3in3["columns"].append(columnRefJson("gender", fq(longAgain->title())));
	merge3Params["inputs"].append(m3in3);
	merge3Params["joins"] = Json::Value(Json::arrayValue);
	Json::Value m3join1;	m3join1["type"] = "inner";
	Json::Value m3join2;	m3join2["type"] = "inner";
	merge3Params["joins"].append(m3join1);
	merge3Params["joins"].append(m3join2);

	merged3->setRCode(DataSetRecipes::mergeRCode(merge3Params));
	QVERIFY2(waitComputed(merged3), "The 3-input merge never computed");
	QVERIFY2(merged3->column("V1"),				"The 3-input merge lost the key column");
	QVERIFY2(merged3->column("contNormal.f"),	"The 3-input merge should carry input 1's column");
	QVERIFY2(merged3->column("contExpon"),		"The 3-input merge should carry input 2's column");
	QVERIFY2(merged3->column("gender"),			"The 3-input merge should carry input 3's column");
	//longAgain (the reshape-long output) has one row per key PER LEVEL, so the inner join on
	//its V1 legitimately duplicates every primary row once per level.
	QVERIFY2(merged3->rowCount() == 2 * _data->rowCount(), "The inner join with the long dataset duplicates every row per level");

	// --- wide to long with a transform-on-demand type override on the id column ---
	//The pane stamps the requested type into the params; the bare reference must come out
	//in the constructor's transform-on-demand form (`Name.Type` + wrap) and the run must
	//transform the incoming data to it - the source column's own stored type is untouched.
	DataSet * longTyped = Workspace::singleton()->createComputedDataSet("recipeLongTyped", wide->defaultFilter()->id());
	QVERIFY2(longTyped, "Could not create the typed long dataset!");

	Json::Value typedParams;
	typedParams["idColumns"] = Json::Value(Json::arrayValue);
	typedParams["idColumns"].append(columnRefJson("V1", "", "", int(columnType::nominal)));
	typedParams["measureGroups"] = Json::Value(Json::arrayValue);
	Json::Value typedGroup;
	typedGroup["valueColumnName"] = "contNormal";
	typedGroup["measureColumns"] = Json::Value(Json::arrayValue);
	typedGroup["measureColumns"].append(columnRefJson("contNormal.f"));
	typedGroup["measureColumns"].append(columnRefJson("contNormal.m"));
	typedParams["measureGroups"].append(typedGroup);
	typedParams["levels"] = Json::Value(Json::arrayValue);
	typedParams["levels"].append("f");
	typedParams["levels"].append("m");
	typedParams["keyColumnName"] = "gender";

	const std::string typedCode = DataSetRecipes::wideToLongRCode(typedParams);
	QVERIFY2(typedCode.find("as.character(V1.nominal)") != std::string::npos,
			("The type override did not reach the generated code:\n" + typedCode).c_str());

	longTyped->setRCode(typedCode);
	QVERIFY2(waitComputed(longTyped), "The typed wide-to-long recipe never computed");
	QVERIFY2(longTyped->column("V1"),			"The typed long dataset lost the id column");
	QVERIFY2(longTyped->rowCount() == 2 * wide->rowCount(), "The typed reshape stacks the same two levels");

	disconnect(DataSetPackage::pkg(), &DataSetPackage::runComputedDataSet, _engines, &EngineSync::computeDataSet);
	disconnect(DataSetPackage::pkg(), &DataSetPackage::sendFilterByName, _engines, &EngineSync::sendFilterByName);
}

void TestEngine::testBatchAnalysis()
{
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");

	EngineRepresentation * rcmd = _engines->createRCmdEngine();
	_engines->startStoppedEngine(rcmd);

	//A fresh engine boots in "initializing" and *silently drops* every request that is not a
	//resume message until it has been resumed (Engine::receiveMessages), so wait for the
	//resume/settings handshake to finish before sending anything.
	QTRY_VERIFY_WITH_TIMEOUT(rcmd->idle(), 60000);

	const QString moduleLib = batchModuleLib();
	if(moduleLib.isEmpty())
		QSKIP("No module library with jaspBase and jsonlite: install JASP's modules or set JASP_TEST_MODULE_LIB");
	QVERIFY2(loadJaspBase(rcmd, moduleLib), "Could not load jaspBase in the commander engine");

	QSignalSpy spy(rcmd, SIGNAL(rCodeReturnedLog(const QString &, bool)));
	QVERIFY2(spy.isValid(), "Spy is broken!");

	//Regression: before the batch R code was embedded in jasp-desktop, every plain Run errored
	//out whenever the loaded jaspBase did not know .normalizeBatchResult.
	rcmd->runScriptOnProcess("1 + 1");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");

	const QString plainLog = spy.takeFirst()[0].toString();
	spy.clear();

	QVERIFY2(!plainLog.contains("Error", Qt::CaseInsensitive),											"Plain code errored in the commander");
	QVERIFY2(plainLog.contains("@@@JASP_BATCH_RESULT@@@[]@@@JASP_BATCH_RESULT_END@@@"),					"No empty batch result around a non-batch result");

	//A batch result: the desktop reads module/analysis/title as JSON strings, so length-1 values
	//must be scalars (auto_unbox), computed doubles must keep their precision (digits = NA,
	//jsonlite's default of 4 decimals would round 0.123456789012346 down to 0.1235) and NULL must
	//stay null instead of becoming an empty object (null = "null").
	const QString mockWrapper =
		"mockWrapper <- function(x, precise, aNull)\n"
		"{\n"
		"	list(module = 'testModule', analysis = 'FakeAnalysis',\n"
		"		 options = list(x = x, precise = precise, aNull = aNull))\n"
		"}\n";

	rcmd->runScriptOnProcess(mockWrapper + "batchAnalysis(mockWrapper, x = c(1, 2), precise = 0.123456789012345678, aNull = NULL)");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");

	const QString batchLog = spy.takeFirst()[0].toString();
	spy.clear();

	QVERIFY2(batchLog.contains("@@@JASP_BATCH_RESULT@@@"),						"Batch result was not transported");
	QVERIFY2(batchLog.contains("\"module\":\"testModule\""),					"module did not serialize as a scalar");
	QVERIFY2(!batchLog.contains("\"module\":[\"testModule\""),					"module serialized as an array");
	QVERIFY2(batchLog.contains("\"precise\":0.123456789012346"),				"Precision was lost, digits = NA expected");
	QVERIFY2(batchLog.contains("\"aNull\":null"),								"NULL did not serialize as JSON null");
	QVERIFY2(batchLog.contains("\"title\":\"FakeAnalysis: x=1\""),				"Automatic titles are missing");

	//A dry run must not create anything
	rcmd->runScriptOnProcess(mockWrapper + "batchAnalysis(mockWrapper, x = 1, precise = 1, aNull = NULL, .dryRun = TRUE)");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	QVERIFY2(spy.takeFirst()[0].toString().contains("@@@JASP_BATCH_RESULT@@@[]@@@JASP_BATCH_RESULT_END@@@"), "A dry run produced analyses");
	spy.clear();

	//Wrapper JSON strings (the plain lapply style) pass through unchanged
	rcmd->runScriptOnProcess("list('{\"module\":\"testModule\",\"analysis\":\"FakeAnalysis\",\"options\":{}}')");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	QVERIFY2(spy.takeFirst()[0].toString().contains("\"module\":\"testModule\",\"analysis\":\"FakeAnalysis\",\"options\":{}"), "Wrapper JSON strings were not passed through");
	spy.clear();

	//Ordinary R values stay batch-free
	rcmd->runScriptOnProcess("data.frame(x = 1:2)");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	QVERIFY2(spy.takeFirst()[0].toString().contains("@@@JASP_BATCH_RESULT@@@[]@@@JASP_BATCH_RESULT_END@@@"), "A data.frame was treated as a batch result");
	spy.clear();

	//Smoke: the selective column load and the frame override work in the commander engine
	rcmd->runScriptOnProcess("nrow(data)");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	const QString dataLog = spy.takeFirst()[0].toString();
	spy.clear();
	QVERIFY2(!dataLog.contains("Error", Qt::CaseInsensitive), "nrow(data) errored in the commander");

	rcmd->runScriptOnProcess("length(data$V1)");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	QVERIFY2(!spy.takeFirst()[0].toString().contains("Error", Qt::CaseInsensitive), "length(data$V1) errored in the commander");
	spy.clear();

	//"Columns by name": with the flag there is no fallback to the full dataset, so code that
	//names no columns gets an empty frame (rows kept, columns not).
	rcmd->runScriptOnProcess("paste(ncol(data), nrow(data) > 0)", true);
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	QVERIFY2(spy.takeFirst()[0].toString().contains("0 TRUE"), "Columns by name loaded the full dataset although no columns were named");
	spy.clear();

	//A column that *is* named does get loaded through the requested read (and only that one)
	rcmd->runScriptOnProcess("invisible(data$contNormal); paste(ncol(data), nrow(data) > 0)", true);
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	QVERIFY2(spy.takeFirst()[0].toString().contains("1 TRUE"), "Named-column read did not load exactly that one column");
	spy.clear();

	//columnFormula is embedded alongside the batch code: runtime column names must become
	//formula symbols treated literally, so batch code can build formulas from names(data)
	//without knowing R's backtick rules (base R's reformulate() cannot do this: it parses
	//the term labels, so "part length" is a syntax error there).
	rcmd->runScriptOnProcess("deparse(columnFormula('part length'))");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	QVERIFY2(spy.takeFirst()[0].toString().contains("`part length`"), "columnFormula did not turn a column name with a space into a symbol");
	spy.clear();

	rcmd->runScriptOnProcess("deparse(columnFormula('a+b', intercept = FALSE))");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	QVERIFY2(spy.takeFirst()[0].toString().contains("0 + `a+b`"), "columnFormula did not treat 'a+b' literally as one column or lost the intercept flag");
	spy.clear();

	rcmd->runScriptOnProcess("deparse(columnFormula('temperature', 'pressure', dependent = 'strength'))");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	QVERIFY2(spy.takeFirst()[0].toString().contains("strength ~ temperature + pressure"), "columnFormula mishandled dependent or multiple columns");
	spy.clear();

	//Regression: on Windows the strict encoder threw an MSVC exception into the GCC-built R-Interface for
	//any name that is not a column, which crashed the engine (heap corruption) instead of giving an R error.
	//The decoder does not throw: an unknown name stays raw.
	rcmd->runScriptOnProcess("paste(tryCatch(.encodeColNamesStrict('noSuchColumn'), error = function(e) 'encodeErrored'),"
							 "      tryCatch(.decodeColNamesStrict('noSuchColumn'), error = function(e) 'decodeErrored'),"
							 "      is.null(data[['noSuchColumn']]))");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine, did it crash?");
	QVERIFY2(spy.takeFirst()[0].toString().contains("encodeErrored noSuchColumn TRUE"), "Unknown names did not give an R error, a raw name and NULL");
	spy.clear();

	//names(data) gives the encoded names: columnFormula must take those as existing columns
	rcmd->runScriptOnProcess("f <- columnFormula(names(data)[1]); 'formulaBuilt'");
	QVERIFY2(spy.wait(30000), "No reply from the commander engine");
	const QString encodedNamesLog = spy.takeFirst()[0].toString();
	spy.clear();
	QVERIFY2(encodedNamesLog.contains("formulaBuilt"),	"columnFormula failed on an encoded column name");
	QVERIFY2(!encodedNamesLog.contains("No column named"),	"columnFormula reported an encoded column name as missing");
}

void TestEngine::testBatchCreationGate()
{
	QVERIFY2(_engines, "No EngineSync!");

	const bool wasPro = AppInfo::proMode();
	AppInfo::setProMode(false);

	//RCommander is a QQuickItem but constructible without a QML scene: it creates its own
	//commander engine through EngineSync::singleton(), which is the test's _engines. That engine
	//also boots in "initializing" and runCode refuses to send until it is idle, so wake it up here
	//first and wait for the handshake (RCommander's createRCmdEngine call reuses this engine).
	EngineRepresentation * rcmd = _engines->createRCmdEngine();
	_engines->startStoppedEngine(rcmd);
	QTRY_VERIFY_WITH_TIMEOUT(rcmd->idle(), 60000);

	const QString moduleLib = batchModuleLib();
	if(moduleLib.isEmpty())
	{
		AppInfo::setProMode(wasPro);
		QSKIP("No module library with jaspBase and jsonlite: install JASP's modules or set JASP_TEST_MODULE_LIB");
	}
	QVERIFY2(loadJaspBase(rcmd, moduleLib), "Could not load jaspBase in the commander engine");

	RCommander commander;

	const QString batchCode =
		"mockWrapper <- function(x) list(module = 'testModule', analysis = 'FakeAnalysis', options = list(x = x))\n"
		"batchAnalysis(mockWrapper, x = c(1, 2))\n";

	QVERIFY2(commander.runCode(batchCode), "runCode refused to run");

	for (int i = 0; i < 300 && !commander.output().contains("requires JASP Enterprise"); ++i)
		QTest::qWait(100);

	QVERIFY2(commander.output().contains("requires JASP Enterprise"),	"Community build stayed silent about batch creation being enterprise-only");
	QVERIFY2(!commander.output().contains("Added "),					"Analyses were created in a community build");

	AppInfo::setProMode(wasPro);
}

void TestEngine::testReloadNeverReportsEmptyColumnNames()
{
	//Columns are inserted before they are named (DataSet::insertColumns inserts nameless rows,
	//the importer names them as it parses): a nameless column row is transient state. A reload
	//that observes one must never report it as changed or removed - a removal of "" makes
	//Filter::datasetChanged rewrite the filter code around an empty name. This is the
	//filter-mangling bug: the engine's copy loads mid-import, sees nameless columns, and its
	//reload after the import reports "" as removed.
	QVERIFY2(_data, "No dataset!");

	//The importer names empty CSV headers: debug.csv's first column is "V1", and no column is
	//ever named "".
	QVERIFY2(_data->getColumnIndex("V1") >= 0,	"The importer did not name the empty header V1");
	QVERIFY2(_data->getColumnIndex("")  < 0,	"A column is named ''");

	//Recreate the transient state: a column that exists but is not named yet in memory, while
	//the DB already has its name (as if the importer's naming write raced ahead of the copy).
	_data->insertColumn(0);
	Column * unnamed = _data->column(0);
	QVERIFY2(unnamed->name().empty(), "The inserted column should be nameless");
	DatabaseInterface::singleton()->columnSetName(unnamed->id(), "renamedTransient");

	QSignalSpy dsChangedSpy(_data, &DataSet::datasetChanged);
	QVERIFY2(dsChangedSpy.isValid(), "Spy is broken!");

	//A revision bump behind the DataSet's back: what the engine's copy sees after any edit
	DatabaseInterface::singleton()->dataSetIncRevision(_data->id());
	_data->checkForUpdates();

	//Without this the loop below would silently pass when no datasetChanged is emitted at all.
	QVERIFY2(dsChangedSpy.count() >= 1, "The reload emitted no datasetChanged: nothing was checked");

	for(int i = 0; i < dsChangedSpy.count(); i++)
	{
		const QVariantList	args	= dsChangedSpy.at(i);
		const QStringList	changed	= args[1].toStringList(),
							missing	= args[2].toStringList();

		QVERIFY2(!changed.contains(""), "A reload reported '' as a changed column");
		QVERIFY2(!missing.contains(""), "A reload reported '' as a removed column");
	}

	QVERIFY2(_data->getColumnIndex("renamedTransient") >= 0,	"The renamed column did not survive the reload");
	QVERIFY2(_data->getColumnIndex("") < 0,						"A column is named '' after the reload");
}

void TestEngine::testFilters()
{
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	_engines->startStoppedEngine(_engineRep);

	QSignalSpy spy(_engineRep, SIGNAL(filterDone(int)));

	QVERIFY2(spy.isValid(),	"Spy is broken!");

	_data->defaultFilter()->setRFilter("V1%%2==0");
	_engines->sendFilter(_data->id(), "", tq(_data->defaultFilter()->rFilter()));

	spy.wait();

	QVERIFY2(spy.count() == 1,	"Did not get a response");

	QVariantList response = spy.takeFirst();
	spy.clear();

	std::cout << "Response was: " << response[0].toString() << std::endl;

	_data->checkForUpdates();

	QVERIFY2(_data->defaultFilter()->filteredRowCount() == _data->rowCount() / 2,	"Did not get right filtered rowCount!");
	QVERIFY2(!_data->defaultFilter()->filtered()[0],								"Expected first filtered to be FALSE");
	QVERIFY2(_data->defaultFilter()->filtered()[1],									"Expected second filtered to be TRUE");

}

void TestEngine::testFilterThroughUIChain()
{
	//The production chain when the user types a filter in the filter window: SetRFilterCommand ->
	//Filter::setRFilter -> setInvalidated -> auto-queued sendFilterByName -> (the MainWindow's
	//package connections relay it to the engines, replicated here) -> the engine runs it ->
	//filterByNameDone -> DataSet::filterByNameDone pulls the mask and refreshes. No explicit
	//checkForUpdates: the production chain must deliver the mask by itself.
	connect(_pkg, &DataSetPackage::sendFilter,		_engines, &EngineSync::sendFilter,			Qt::QueuedConnection);
	connect(_pkg, &DataSetPackage::sendFilterByName, _engines, &EngineSync::sendFilterByName,	Qt::QueuedConnection);

	_engines->startStoppedEngine(_engineRep);

	QSignalSpy filterByNameSpy(_engineRep, SIGNAL(filterByNameDone(int, QString, QString)));
	QVERIFY2(filterByNameSpy.isValid(), "Spy is broken!");

	//contBinom is 0/1: keep only the "0" rows. debug.csv contBinom is 1,0,0,1,... so row 0 must
	//drop and row 1 must stay.
	_data->defaultFilter()->setRFilter("contBinom == \"0\"");

	bool replied = false;
	QString filterError;
	while(!replied && filterByNameSpy.wait(120000))
		while(filterByNameSpy.count() > 0)
		{
			const QVariantList response = filterByNameSpy.takeFirst();
			filterError = response.size() > 2 ? response[2].toString() : QString();
			replied = true;
		}
	QVERIFY2(replied, "The filter never answered");

	//Mangled filter code (an empty-needle rewrite) fails to parse in R; a clean run has no error.
	QVERIFY2(filterError.isEmpty(), "The filter run reported an error: the code did not run in R");

	const boolvec & filtered = _data->defaultFilter()->filtered();
	QVERIFY2(filtered.size() > 1,												"No filter result arrived");
	QVERIFY2(!filtered[0],														"Row 0 (contBinom=1) should be filtered out");
	QVERIFY2(filtered[1],														"Row 1 (contBinom=0) should pass");
	QVERIFY2(_data->defaultFilter()->filteredRowCount() < _data->rowCount(),	"The filter did not filter anything");

	//The engine loads the filter code by name from the DB and writes its (possibly rewritten)
	//copy back: the stored code must come out of the chain exactly as it went in.
	std::string dbRFilter, dbGen, dbJson, dbCR, dbName, dbSort;
	int		dbRev	= -1;
	bool	dbInv	= false,
			dbDesc	= false;
	DatabaseInterface::singleton()->filterLoad(_data->defaultFilter()->id(), dbRFilter, dbGen, dbJson, dbCR, dbRev, dbName, dbInv, dbSort, dbDesc);
	QVERIFY2(dbRFilter == "contBinom == \"0\"", "The filter code in the DB was rewritten by the chain");
}

void TestEngine::testVariableInfoPerFilter()
{
	DataSet * ds = _data;

	// Programmatically ensure data exists (CSV import may be environment-dependent)
	if(ds->columnCount() == 0)
	{
		ds->beginBatchedToDB();
		ds->setColumnCount(2);
		ds->setRowCount(6);
		auto lookup = [](size_t r) -> std::string { return std::to_string(int(r + 1)); };
		ds->column(0)->initFromLookups("V1", 6, lookup, lookup, "V1", columnType::unknown, {}, 10, true);
		auto lookup2 = [](size_t r) -> std::string { return std::string(1, char('a' + r)); };
		ds->column(1)->initFromLookups("V2", 6, lookup2, lookup2, "V2", columnType::unknown, {}, 10, true);
		ds->endBatchedToDB([](float){});
	}

	QCOMPARE_GE(ds->columnCount(),	2);
	QCOMPARE_GE(ds->rowCount(),		6);

	int rowCount		 = ds->rowCount();

	//NB: vector<bool>(count, value) — use the full row-count, every row passes.
	ds->defaultFilter()->setFilterVector(boolvec(rowCount, true));
	QCOMPARE(ds->defaultFilter()->filteredRowCount(), rowCount);

	Filter * filterEven = ds->createFilter("filterEven", true);
	Filter * filterOdd  = ds->createFilter("filterOdd",  true);

	QVERIFY2(filterEven != ds->defaultFilter(),	"Named filter should be different from default");
	QVERIFY2(filterOdd  != ds->defaultFilter(),	"Named filter should be different from default");
	QVERIFY2(filterEven != filterOdd,			"Two named filters should be different");

	boolvec evenFilter(rowCount, false);
	for(int i=0; i<rowCount; i+=2)	evenFilter[i] = true;
	QVERIFY2(filterEven->setFilterVector(evenFilter),	"Could not set filter vector for filterEven");

	boolvec oddFilter(rowCount, false);
	for(int i=1; i<rowCount; i+=2)	oddFilter[i] = true;
	QVERIFY2(filterOdd->setFilterVector(oddFilter),		"Could not set filter vector for filterOdd");

	//evenFilter sets rows 0,2,... (ceil(rowCount/2)), oddFilter rows 1,3,... (floor(rowCount/2)).
	//The fixture has an odd row count here, so the two counts differ; don't assume both equal rowCount/2.
	QCOMPARE(filterEven->filteredRowCount(), int((rowCount + 1) / 2));
	QCOMPARE(filterOdd->filteredRowCount(),  int(rowCount / 2));

	VariableInfo info;
	info.setProvider(filterEven);

	QCOMPARE(info.rowCount(),			filterEven->filteredRowCount());
	QCOMPARE(info.variableCount(),		ds->columnCount());

	QStringList vars = info.provider()->provideInfo(varInfoType::VariableNames).toStringList();
	QVERIFY2(vars.size() > 0,			"Should have variable names");
	QVERIFY2(vars.contains(tq(ds->column(0)->name())),		"Should contain first column");
	QVERIFY2(vars.contains(tq(ds->column(1)->name())),		"Should contain second column");

	info.setProvider(filterOdd);
	QCOMPARE(info.rowCount(),			filterOdd->filteredRowCount());
	QCOMPARE(info.variableCount(),		ds->columnCount());

	QStringList varsOdd = info.provider()->provideInfo(varInfoType::VariableNames).toStringList();
	QCOMPARE(vars, varsOdd);

	Filter * defaultF = ds->defaultFilter();
	QCOMPARE(defaultF->filteredRowCount(), rowCount);

	info.setProvider(defaultF);
	QCOMPARE(info.rowCount(), rowCount);
}

void TestEngine::testEngineRegistryPropagatesColumnMutations()
{
	// the engine-registry propagation check. JASPTestEngine drives a real
	// OUT-OF-PROCESS JASPEngine (EngineSync::startSlaveProcess) which keeps its own DataBridge
	// on the same sqlite db and its own process-local copy of the global decode table. It
	// re-materialises that table per request: provideAndUpdateDataSet() -> Workspace/DataSet/
	// Column::checkForUpdates (pull from db) -> canonical setCurrentNames(getColumnTypesMap())
	// -> rebuildBlock of every filter-view block (the mutation funnel). A compute-column request
	// only succeeds when that child-side registry is current end-to-end: the rCode is encoded
	// against the child's mint, R's data environment is named by the child's tokens, and the
	// result column name is decoded through the child's table on the way back.
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	_engines->startStoppedEngine(_engineRep);

	QSignalSpy spy(_engineRep, SIGNAL(computeColumnSucceeded(int, const QString &, const QString &, bool)));
	QVERIFY2(spy.isValid(),	"Spy is broken!");

	// One request -> exactly one computeColumnSucceeded (it carries failures as non-empty
	// warning + dataChanged == false, see processComputeColumnReply).
	auto runCompute = [&](const QString &column, const QString &code) -> QPair<QString, bool>
	{
		_engines->computeColumn(_data->id(), column, code, columnType::scale);
		if(!spy.wait())
			return { "<engine did not answer>", false };
		const QVariantList response = spy.takeFirst();
		return { response[2].toString(), response[3].toBool() };
	};
	auto runOk = [&](const QString &column, const QString &code, const char *what)
	{
		const QPair<QString, bool> result = runCompute(column, code);
		QVERIFY2(result.second, qPrintable(QString(what) + " failed: " + result.first));
	};
	auto runFails = [&](const QString &column, const QString &code, const char *what, const QString &expectedInWarning)
	{
		const QPair<QString, bool> result = runCompute(column, code);
		QVERIFY2(!result.second, what);
		// Specifically: the engine must fail because the NAME no longer resolves in its
		// (re-materialised) registry - an R "object not found", not engine trouble.
		QVERIFY2(result.first.contains(expectedInWarning),
				 qPrintable(QString(what) + " should fail on the name '" + expectedInWarning
							+ "', got: " + result.first));
	};

	// 1. Baseline request: materialises the child's registry and proves the plumbing.
	// NB: overwriteDataAndType answers with "did the data change" - every positive request
	// below therefore computes visibly different values than its predecessor.
	Column *target = _data->column("contExpon");
	target->setCodeType(computedColumnType::rCode);
	target->setRCode("contNormal+1");
	runOk("contExpon", "contNormal+1", "baseline compute");

	// Desktop-side namespace: the shown filter's VIEW, tokens in the standard shape.
	ColumnEncoder *view = _data->shownEncoder();
	QVERIFY2(view, "shown dataset must answer with a filter-view encoder");
	const std::string oldToken = view->encode("contNormal");
	QVERIFY2(tq(oldToken).startsWith("JASPColumn_D") && tq(oldToken).endsWith("_Encoded"),
			 qPrintable("shown view must mint the standard token shape, got: " + tq(oldToken)));
	QCOMPARE(tq(ColumnEncoder::decode(oldToken)), QString("contNormal"));

	// 2. Desktop-side rename. setName() only writes the db and bumps the column revision -
	// it re-mints NOTHING, so the desktop table is still on the old namespace here: the
	// propagation below really happens on the next request, not at mutation time.
	QVERIFY2(_data->column("contNormal")->setName("alphaRenamed"), "rename failed");
	QCOMPARE(tq(ColumnEncoder::decode(oldToken)), QString("contNormal"));	// stale by design

	// 3. Next engine request references the NEW name: succeeds only if the child process
	// pulled the rename from the db and re-materialised canonical + view blocks - the
	// encode -> R -> decode roundtrip through the child's own table (cross-process proof).
	target->setRCode("alphaRenamed+2");
	runOk("contExpon", "alphaRenamed+2", "engine request via the renamed column");

	// 4. ...and the OLD name is dead in the child: its script encoder can no longer resolve
	// it, so the request fails - the cross-process equivalent of old tokens going raw.
	target->setRCode("contNormal+1");
	runFails("contExpon", "contNormal+1", "engine must not resolve the pre-rename column name", "contNormal");

	// 5. Desktop-side funnel (the exact re-mint provideAndUpdateDataSet()/Workspace do):
	// the desktop table re-materialises; the new token round-trips, the old one no longer
	// resolves to the old name.
	_data->encoder().setCurrentNames(_data->getColumnTypesMap());
	const std::string newToken = view->encode("alphaRenamed");
	QCOMPARE(tq(ColumnEncoder::decode(newToken)), QString("alphaRenamed"));
	QVERIFY2(ColumnEncoder::shouldDecode(newToken), "renamed column's token missing from the table");
	QVERIFY2(tq(ColumnEncoder::decode(oldToken)) != "contNormal",
			 "old token still decodes to the pre-rename name after the funnel");

	// 6. Add: insert + rename (setName again leaves the desktop mint holding the auto name),
	// so the add AND the rename must reach the child through the db in one request.
	const int insertAt = int(_data->columnCount());
	_data->insertColumns(insertAt, 1);
	Column *added = _data->column(insertAt);
	QVERIFY2(added, "insertColumns produced no column");
	QVERIFY2(added->setName("addedCol"), "renaming the inserted column failed");
	QVERIFY2(!view->shouldEncode("addedCol"), "desktop mint should still hold the auto name here");
	target->setRCode("addedCol+1");
	runOk("contExpon", "addedCol+1", "engine request via the added column");

	// 7. Shrink: the alphabetically-last column's token sits at the end of the block's key
	// space, so erase-then-write must leave it RAW on the desktop side after removal...
	const std::string lastToken = view->encode("unicode");
	QVERIFY2(ColumnEncoder::shouldDecode(lastToken), "last column's token missing before removal");
	_data->removeColumns(_data->columnIndex(_data->column("unicode")), 1);
	QCOMPARE(tq(ColumnEncoder::decode(lastToken)), tq(lastToken));	// raw
	// ...and the child must refuse it too on its next request.
	target->setRCode("unicode+1");
	runFails("contExpon", "unicode+1", "engine must not resolve the removed column", "unicode");

	// 8. Propagated state stays healthy: everything the mutations produced still computes.
	target->setRCode("alphaRenamed*3+1");
	runOk("contExpon", "alphaRenamed*3+1", "engine request after rename+add+remove");
}

void TestEngine::testScriptConstructorFuzz()
{
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	_engines->startStoppedEngine(_engineRep);

	QSignalSpy spy(_engineRep, &EngineRepresentation::rCodeReturned);
	QVERIFY2(spy.isValid(), "Spy is broken!");

	// JSON node builders (mirror Tests/testall.cpp) restricted to complete, type-valid trees
	// made from numeric/boolean literals only. Leaves are literals so the generated R depends
	// only on base R (no columns, no JASP-only helper functions) and always evaluates without
	// error: R turns bad arithmetic (x/0, log of a negative, sqrt of a negative) into Inf/NaN,
	// not an error.
	auto numNode = [](double v)
	{
		Json::Value j; j["nodeType"] = "Number"; j["value"] = v; return j;
	};
	auto boolNode = [](bool b)
	{
		Json::Value j; j["nodeType"] = "Boolean"; j["value"] = b ? "TRUE" : "FALSE"; return j;
	};
	auto opNode = [](const std::string & op, const Json::Value & l, const Json::Value & r)
	{
		Json::Value j; j["nodeType"] = "Operator"; j["operator"] = op;
		j["leftArgument"] = l; j["rightArgument"] = r; return j;
	};
	auto funcNode = [](const std::string & name, const std::vector<Json::Value> & args)
	{
		Json::Value j; j["nodeType"] = "Function"; j["functionName"] = name; j["arguments"] = Json::arrayValue;
		for(const Json::Value & a : args)
		{
			Json::Value arg; arg["name"] = "x"; arg["dropKeys"] = Json::arrayValue; arg["argument"] = a;
			j["arguments"].append(arg);
		}
		return j;
	};

	static const std::vector<std::string> arithOps	= {"+", "-", "*", "/", "^", "%%"};
	static const std::vector<std::string> compareOps	= {"==", "!=", "<", "<=", ">", ">="};
	// Base-R numeric functions that accept a single numeric argument and return a number.
	static const std::vector<std::string> unaryNumFuncs	= {"abs", "sqrt", "sign", "exp", "log", "log2", "log10", "mean", "sd", "var", "sum", "prod", "min", "max", "median"};

	std::function<Json::Value(std::mt19937 &, int)> makeNumber = [&](std::mt19937 & rng, int depth) -> Json::Value
	{
		std::uniform_int_distribution<int> kind(0, 99);
		std::uniform_real_distribution<double> val(1.0, 50.0);
		std::uniform_int_distribution<int> arithPick(0, static_cast<int>(arithOps.size()) - 1);
		std::uniform_int_distribution<int> funcPick(0, static_cast<int>(unaryNumFuncs.size()) - 1);

		if(depth <= 0)
			return numNode(val(rng));

		int k = kind(rng);
		if(k < 30) return numNode(val(rng));
		if(k < 65) return opNode(arithOps[arithPick(rng)], makeNumber(rng, depth - 1), makeNumber(rng, depth - 1));
		if(k < 80)
		{
			const std::string & fn = unaryNumFuncs[funcPick(rng)];
			return funcNode(fn, {makeNumber(rng, depth - 1)});
		}
		// round needs a numeric "n" as well.
		return funcNode("round", {makeNumber(rng, depth - 1), numNode(std::uniform_int_distribution<int>(0, 3)(rng))});
	};

	std::function<Json::Value(std::mt19937 &, int)> makeBoolean = [&](std::mt19937 & rng, int depth) -> Json::Value
	{
		std::uniform_int_distribution<int> kind(0, 99);
		std::uniform_int_distribution<int> cmpPick(0, static_cast<int>(compareOps.size()) - 1);

		if(depth <= 0)
			return boolNode(kind(rng) % 2 == 0);

		int k = kind(rng);
		if(k < 25) return boolNode(k % 2 == 0);
		if(k < 60) return opNode(compareOps[cmpPick(rng)], makeNumber(rng, depth - 1), makeNumber(rng, depth - 1));
		if(k < 85) return opNode(k % 2 == 0 ? "&" : "|", makeBoolean(rng, depth - 1), makeBoolean(rng, depth - 1));
		return funcNode("!", {makeBoolean(rng, depth - 1)});
	};

	ScriptConstructorModel model;
	model.setMode(ScriptConstructorMode::ComputedColumn);

	int requestId = 0;
	const int cases = 40;

	for(int seed = 0; seed < cases; seed++)
	{
		std::mt19937 rng(seed);

		Json::Value tree;
		tree["formulas"] = Json::arrayValue;
		tree["formulas"].append(seed % 2 == 0 ? makeNumber(rng, 3) : makeBoolean(rng, 3));

		model.fromJson(tree);
		const std::string rCode = model.toR();

		// jaspRCPP_evalRCode returns "null" for any non-string R result, which the engine treats
		// as an error. Wrap the generated expression so it always yields a string: "OK" when it
		// evaluates without error, "ERR" when R raises. This makes the distinction between a real
		// evaluation error and a merely non-string (e.g. numeric) result explicit.
		const std::string wrapped = "tryCatch({" + rCode + "; 'OK'}, error = function(e) 'ERR')";

		_engines->sendRCode(_data->id(), tq(wrapped), requestId, false, "");

		// Wait for the reply for our request id and confirm the R evaluated without error.
		bool gotIt = false;
		QString result;
		const int target = requestId;

		while(!gotIt && spy.wait(120000))
		{
			while(spy.count() > 0)
			{
				QVariantList response = spy.takeFirst();
				if(response[1].toInt() == target)
				{
					gotIt	= true;
					result	= response[0].toString();
				}
			}
		}

		if(!gotIt)
		{
			const std::string msg = "No R reply for request " + std::to_string(target) + " (seed " + std::to_string(seed) + "), rCode: " + rCode;
			QFAIL(msg.c_str());
		}

		if(result != "OK")
		{
			const std::string msg = "Generated R evaluated with error (seed " + std::to_string(seed) + "): " + rCode + " (result: " + fq(result) + ")";
			QFAIL(msg.c_str());
		}

		requestId++;
	}
}

void TestEngine::testQualifiedSliceReferencesEndToEnd()
{
	// End-to-end through the real out-of-process engine. A
	//computed column and a filter whose code carries a qualified outward reference must run
	//against the REFERENCED filter's materialized slice (its filtered rows, its view's tokens),
	//and an unresolvable reference must fail the run loudly with the typed message - no silent
	//fallback. The scanner/prepare unit side is pinned in TestAll::testPrepareSliceRunScript.
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	_engines->startStoppedEngine(_engineRep);

	//The filter dispatch normally runs through MainWindow's connections (mainwindow.cpp:520-521);
	//replicate them here so setRFilter's auto-queued run (Filter::setInvalidated) reaches the
	//engine, exactly like testComputedColumnCascade replicates the compute cascade connection.
	connect(_pkg, &DataSetPackage::sendFilter,		_engines, &EngineSync::sendFilter,		Qt::QueuedConnection);
	connect(_pkg, &DataSetPackage::sendFilterByName, _engines, &EngineSync::sendFilterByName,	Qt::QueuedConnection);

	//Second dataset "Beta" (same csv; DataSet::setTitle keeps titles unique, and surface forms
	//resolve by title, so the reference below cannot accidentally hit the first dataset).
	DataSet * beta = _pkg->createDataSet();
	QVERIFY2(beta, "Could not create the second dataset!");
	_importer->loadDataSet(fq(_testLibrary().absoluteFilePath("csv/debug.csv")), beta, [](int){});
	beta->setTitle("Beta");
	QVERIFY2(beta->column("contNormal"), "Beta should have contNormal");

	//Beta's named filter "KeepPos" keeps the rows with contNormal > 0: the foreign slice is its
	//FILTERED rows (the slice read obeys the referenced filter, obeyFilter=true).
	Filter * keepPos = beta->createFilter("KeepPos", true);
	QVERIFY2(keepPos, "Could not create KeepPos!");
	keepPos->setRFilter("contNormal > 0");

	//The engine must have run KeepPos once so its filter vector is materialized in the db (the
	//slice read obeys it); setRFilter auto-queued that run through Filter::setInvalidated.
	QSignalSpy filterByNameSpy(_engineRep, SIGNAL(filterByNameDone(int, QString, QString)));
	QVERIFY2(filterByNameSpy.isValid(), "Spy is broken!");

	bool keepPosRan = false;
	while(!keepPosRan && filterByNameSpy.wait(120000))
		while(filterByNameSpy.count() > 0)
		{
			const QVariantList response = filterByNameSpy.takeFirst();
			if(response[1].toString() == "KeepPos")
				keepPosRan = response[2].toString().isEmpty();	//only a run without an error counts
		}

	QVERIFY2(keepPosRan, "KeepPos never ran engine-side");

	//The values the foreign slice will be read as - Beta's contNormal, filtered to > 0. The
	//expected mean is computed from the very same db values the engine reads.
	const Json::Value betaContNormal = beta->column("contNormal")->jsonForCompare()["data"];
	QVERIFY2(betaContNormal.isArray() && betaContNormal.size() > 0, "Beta's contNormal has no data!");

	double expectedMean = 0;
	int		expectedSliceRows = 0;

	for(const Json::Value & v : betaContNormal)
	{
		const double value = std::stod(v.asString());
		if(value > 0)
		{
			expectedMean += value;
			expectedSliceRows++;
		}
	}
	expectedMean /= expectedSliceRows;

	QVERIFY2(expectedSliceRows > 0, "KeepPos's filter would keep no rows - fixture is wrong");

	//(a) A computed column whose code references Beta's filtered slice: the value must be the
	//mean over exactly that slice, on every row. NB: the code also uses the own bare column so
	//the scalar aggregate is recycled to the own row count (a bare scalar result is padded with
	//blanks by Column::overwriteDataAndType - pre-existing semantics, not a slice behaviour).
	Column * target = _data->column("contGamma");
	QVERIFY2(target, "ds1 should have contGamma");
	target->setCodeType(computedColumnType::rCode);
	target->setRCode("contGamma * 0 + mean(Beta.KeepPos.contNormal)");

	QSignalSpy computeSpy(_engineRep, SIGNAL(computeColumnSucceeded(int, const QString &, const QString &, bool)));
	QVERIFY2(computeSpy.isValid(), "Spy is broken!");

	_engines->computeColumn(_data->id(), "contGamma", tq(target->rCode()), columnType::scale);

	QVERIFY2(computeSpy.wait(120000), "The qualified-ref compute never answered");
	{
		const QVariantList response = computeSpy.takeFirst();
		QCOMPARE(response[1].toString(), QString("contGamma"));
		QVERIFY2(response[2].toString().isEmpty(), qPrintable("Qualified-ref compute should succeed, got: " + response[2].toString()));
		QVERIFY2(response[3].toBool(), "Qualified-ref compute reported no data change");
	}

	target->checkForUpdates();

	{
		const Json::Value computed = target->jsonForCompare()["data"];
		QVERIFY2(computed.isArray() && int(computed.size()) == _data->rowCount(), "Computed column has the wrong shape");

		for(const Json::Value & v : computed)
		{
			const double value = std::stod(v.asString());
			QVERIFY2(std::fabs(value - expectedMean) <= 1e-9 * std::max(1.0, std::fabs(expectedMean)),
					 qPrintable(QString("Computed value %1 is not the slice mean %2").arg(value).arg(expectedMean)));
		}
	}

	//(b) A filter with an outward reference: rows of ds1 above Beta's filtered-slice mean. The
	//filter's own read is its dataset's full rows (obeyFilter=false); the reference is a scalar
	//aggregate, so no row alignment is involved.
	const Json::Value ownContNormal = _data->column("contNormal")->jsonForCompare()["data"];
	QVERIFY2(ownContNormal.isArray() && int(ownContNormal.size()) == _data->rowCount(), "ds1's contNormal has the wrong shape");

	QSignalSpy filterSpy(_engineRep, SIGNAL(filterDone(int)));
	QVERIFY2(filterSpy.isValid(), "Spy is broken!");

	const std::string outwardFilter = "contNormal > mean(Beta.KeepPos.contNormal)";
	_data->defaultFilter()->setRFilter(outwardFilter);
	_engines->sendFilter(_data->id(), "", tq(outwardFilter));

	QVERIFY2(filterSpy.wait(120000), "The outward-ref filter never answered");
	filterSpy.takeFirst();

	_data->checkForUpdates();

	{
		const boolvec & filtered = _data->defaultFilter()->filtered();
		QCOMPARE(int(filtered.size()), int(ownContNormal.size()));

		for(int i = 0; i < int(ownContNormal.size()); ++i)
			QCOMPARE(filtered[i], std::stod(ownContNormal[i].asString()) > expectedMean);
	}

	//(c) An unresolvable reference fails the run LOUDLY with the typed message (the error
	//surface - the desktop scan skips it with a warning, the engine's run-time scan refuses),
	//and the target column is left untouched (dataChanged false keeps it invalidated).
	Column * badTarget = _data->column("contcor2");
	QVERIFY2(badTarget, "ds1 should have contcor2");
	const Json::Value badDataBefore = badTarget->jsonForCompare()["data"];

	badTarget->setCodeType(computedColumnType::rCode);
	badTarget->setRCode("\"Nope\".\"contNormal\"");

	_engines->computeColumn(_data->id(), "contcor2", tq(badTarget->rCode()), columnType::scale);

	QVERIFY2(computeSpy.wait(120000), "The unresolvable-ref compute never answered");
	{
		const QVariantList response = computeSpy.takeFirst();
		QCOMPARE(response[1].toString(), QString("contcor2"));
		QVERIFY2(!response[3].toBool(), "An unresolvable reference must not report a data change");
		const QString warning = response[2].toString();
		//The chain grammar's documented trade: the unresolvable chain fails at R level.
		QVERIFY2(!warning.isEmpty(), "An unresolvable reference must fail the compute loudly");
		QVERIFY2(warning.contains("Nope") || warning.contains("not found"),
				qPrintable("Expected the loud failure to name the broken reference, got: " + warning));
	}

	badTarget->checkForUpdates();
	QCOMPARE(badTarget->jsonForCompare()["data"], badDataBefore);

	disconnect(_pkg, &DataSetPackage::sendFilter,		_engines, &EngineSync::sendFilter);
	disconnect(_pkg, &DataSetPackage::sendFilterByName,	_engines, &EngineSync::sendFilterByName);
}

void TestEngine::testQualifiedConstructorReferencesEndToEnd()
{
	// the easy constructor's generated code (Filter::constructorR ->
	//generatedFilter) carrying an outward qualified reference must run end-to-end through
	//the by-name request path - which is how EVERY filter run is queued in production
	//(Filter::setInvalidated -> sendFilterByName). EngineSync::sendFilterByName stamps the
	//referencedFilterIds sidecar from BOTH halves of the run code (rFilter + the
	//constructor-generated generatedFilter; the union fix) - without it the engine's own
	//re-scan would fail the run with "did not list as a referenced slice (stale request?)".
	//Also pins the invalidation surface end-to-end: renaming the referenced filter
	//makes the re-run fail LOUDLY with the typed message (no tombstoning).
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	_engines->startStoppedEngine(_engineRep);

	connect(_pkg, &DataSetPackage::sendFilterByName, _engines, &EngineSync::sendFilterByName,	Qt::QueuedConnection);

	//Second dataset "Beta" with a named filter keeping contNormal > 0 (fixture as in
	//testQualifiedSliceReferencesEndToEnd).
	DataSet * beta = _pkg->createDataSet();
	QVERIFY2(beta, "Could not create the second dataset!");
	_importer->loadDataSet(fq(_testLibrary().absoluteFilePath("csv/debug.csv")), beta, [](int){});
	beta->setTitle("Beta");
	QVERIFY2(beta->column("contNormal"), "Beta should have contNormal");

	Filter * keepPos = beta->createFilter("KeepPos", true);
	QVERIFY2(keepPos, "Could not create KeepPos!");
	keepPos->setRFilter("contNormal > 0");

	QSignalSpy filterByNameSpy(_engineRep, SIGNAL(filterByNameDone(int, QString, QString)));
	QVERIFY2(filterByNameSpy.isValid(), "Spy is broken!");

	bool keepPosRan = false;
	while(!keepPosRan && filterByNameSpy.wait(120000))
		while(filterByNameSpy.count() > 0)
		{
			const QVariantList response = filterByNameSpy.takeFirst();
			if(response[1].toString() == "KeepPos")
				keepPosRan = response[2].toString().isEmpty();	//only a run without an error counts
		}

	QVERIFY2(keepPosRan, "KeepPos never ran engine-side");

	//The expected slice mean, computed from the very same db values the engine reads.
	const Json::Value betaContNormal = beta->column("contNormal")->jsonForCompare()["data"];
	QVERIFY2(betaContNormal.isArray() && betaContNormal.size() > 0, "Beta's contNormal has no data!");

	double expectedMean = 0;
	int		expectedSliceRows = 0;

	for(const Json::Value & v : betaContNormal)
	{
		const double value = std::stod(v.asString());
		if(value > 0)
		{
			expectedMean += value;
			expectedSliceRows++;
		}
	}
	expectedMean /= expectedSliceRows;

	QVERIFY2(expectedSliceRows > 0, "KeepPos's filter would keep no rows - fixture is wrong");

	//The constructor-generated code, built through the real ScriptConstructorModel -> toR
	//emission: contNormal > mean(Beta.KeepPos.contNormal.scale, na.rm=TRUE).
	ScriptConstructorModel model;
	model.setMode(ScriptConstructorMode::Filter);

	Json::Value outward;
	outward["nodeType"]			= "Column";
	outward["columnName"]		= "contNormal";
	outward["columnTypeUser"]	= -1;
	outward["columnTypeDrop"]	= -1;
	outward["dataSetName"]		= "Beta";
	outward["filterName"]		= "KeepPos";

	Json::Value own;
	own["nodeType"]			= "Column";
	own["columnName"]		= "contNormal";
	own["columnTypeUser"]	= -1;
	own["columnTypeDrop"]	= -1;

	Json::Value meanArg;
	meanArg["name"]		= "values";
	meanArg["dropKeys"]	= Json::arrayValue;
	meanArg["argument"]	= outward;

	Json::Value mean;
	mean["nodeType"]		= "Function";
	mean["functionName"]	= "mean";
	mean["arguments"]		= Json::arrayValue;
	mean["arguments"].append(meanArg);

	Json::Value greater;
	greater["nodeType"]			= "Operator";
	greater["operator"]			= ">";
	greater["leftArgument"]		= own;
	greater["rightArgument"]	= mean;

	Json::Value tree;
	tree["formulas"] = Json::arrayValue;
	tree["formulas"].append(greater);

	model.fromJson(tree);

	const QString generated = tq(model.toR());
	QVERIFY2(generated.contains("Beta.KeepPos.contNormal"), qPrintable("Unexpected constructor emission: " + generated));

	//A by-name filter whose constructor half carries the outward reference: applying it
	//(setConstructorR, the FilterWindow easy-constructor path) auto-queues the run.
	Filter * ctorRef = _data->createFilter("CtorRef", true);
	QVERIFY2(ctorRef, "Could not create CtorRef!");
	ctorRef->setConstructorR(fq(generated));

	bool ctorRefRan		= false;
	QString ctorRefError;
	while(!ctorRefRan && filterByNameSpy.wait(120000))
		while(filterByNameSpy.count() > 0)
		{
			const QVariantList response = filterByNameSpy.takeFirst();
			if(response[1].toString() == "CtorRef")
			{
				ctorRefError	= response[2].toString();
				ctorRefRan		= ctorRefError.isEmpty();
			}
		}

	QVERIFY2(ctorRefRan, qPrintable("The constructor-ref filter never ran cleanly: " + ctorRefError));

	//The filter keeps exactly ds1's rows above Beta's filtered-slice mean.
	_data->checkForUpdates();

	{
		const Json::Value ownContNormal = _data->column("contNormal")->jsonForCompare()["data"];
		QVERIFY2(ownContNormal.isArray() && int(ownContNormal.size()) == _data->rowCount(), "ds1's contNormal has the wrong shape");

		const boolvec & filtered = ctorRef->filtered();
		QCOMPARE(int(filtered.size()), int(ownContNormal.size()));

		for(int i = 0; i < int(ownContNormal.size()); ++i)
			QCOMPARE(filtered[i], std::stod(ownContNormal[i].asString()) > expectedMean);
	}

	//(b) The invalidation leg: renaming the REFERENCED filter invalidates the reference.
	//The re-run fails LOUDLY with the typed message - on the reply AND on the filter's own
	//error surface (Filter::errorMsg, what FilterWindow shows) - and nothing is tombstoned.
	keepPos->setName("KeepPosRenamed");
	_engines->sendFilterByName(_data->id(), "CtorRef", "*");

	bool invalidatedReply = false;
	QString invalidationError;
	while(!invalidatedReply && filterByNameSpy.wait(120000))
		while(filterByNameSpy.count() > 0)
		{
			const QVariantList response = filterByNameSpy.takeFirst();
			if(response[1].toString() == "CtorRef")
			{
				invalidationError	= response[2].toString();
				invalidatedReply	= true;
			}
		}

	QVERIFY2(invalidatedReply, "The invalidated filter never answered");
	//The chain grammar's documented trade (see testFilterVectorReferencesEndToEnd): the rename
	//surfaces as R's own loud failure instead of the deprecated grammar's typed message.
	QVERIFY2(!invalidationError.isEmpty(), "The invalidated reference must fail the run");
	QVERIFY2(invalidationError.contains("KeepPos") || invalidationError.contains("not found"),
			qPrintable("Expected the loud failure to name the broken reference, got: " + invalidationError));

	_data->checkForUpdates();
	QTRY_VERIFY2(tq(ctorRef->errorMsg()).contains("KeepPos") || tq(ctorRef->errorMsg()).contains("not found"),
			qPrintable("The filter error surface should carry the loud invalidation, got: " + QString::fromStdString(ctorRef->errorMsg())));

	disconnect(_pkg, &DataSetPackage::sendFilterByName,	_engines, &EngineSync::sendFilterByName);
}

///A filter referenced AS DATA (Alpha.KeepGamma.logical) must run end-to-end through
///the by-name request path: the engine materializes the referenced filter's logical mask as a
///reserved-token column of the run's own frame (aligned by raw row index), so the
///constructor's generated code combines the two filters' verdicts row-wise. The referenced
///filter must live on the SAME dataset as the run's own filter - a mask indexes its dataset's
///raw rows, so cross-dataset filter-as-data cannot align and fails loudly at the read (the
///prepare-level unit side is pinned in TestAll::testPrepareSliceRunScriptFilterVectors).
///Value-pinned against the same db values the engine reads; renaming the referenced filter
///invalidates the reference LOUDLY like any other reference kind.
void TestEngine::testFilterVectorReferencesEndToEnd()
{
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	_engines->startStoppedEngine(_engineRep);

	connect(_pkg, &DataSetPackage::sendFilterByName, _engines, &EngineSync::sendFilterByName,	Qt::QueuedConnection);

	_data->setTitle("Alpha");

	Filter * keepGamma = _data->createFilter("KeepGamma", true);
	QVERIFY2(keepGamma, "Could not create KeepGamma!");
	keepGamma->setRFilter("contGamma > 0");

	QSignalSpy filterByNameSpy(_engineRep, SIGNAL(filterByNameDone(int, QString, QString)));
	QVERIFY2(filterByNameSpy.isValid(), "Spy is broken!");

	//KeepGamma must have RUN once: the value-pin below needs its REAL verdicts (contGamma > 0)
	//in the db (written on every Filter::setFilterVector -> filterWrite; the prepare pass
	//syncs them via the sidecar-driven checkForUpdates). NB: a never-run filter would
	//materialize its stored DEFAULT-1 verdicts (keep everything) without failing - that
	//behavior is pinned in testFilterVectorReadSideBehavior.
	bool keepGammaRan = false;
	while(!keepGammaRan && filterByNameSpy.wait(120000))
		while(filterByNameSpy.count() > 0)
		{
			const QVariantList response = filterByNameSpy.takeFirst();
			if(response[1].toString() == "KeepGamma")
				keepGammaRan = response[2].toString().isEmpty();	//only a run without an error counts
		}

	QVERIFY2(keepGammaRan, "KeepGamma never ran engine-side");

	//The constructor-generated code, built through the real ScriptConstructorModel -> toR
	//emission: Alpha.KeepGamma.logical & (contNormal.scale > 0).
	ScriptConstructorModel model;
	model.setMode(ScriptConstructorMode::Filter);

	Json::Value filterRef;
	filterRef["nodeType"]		= "Column";
	filterRef["filterRef"]		= true;
	filterRef["columnName"]		= "";
	filterRef["columnTypeUser"]	= -1;
	filterRef["columnTypeDrop"]	= -1;
	filterRef["dataSetName"]	= _data->title().toStdString();
	filterRef["dataSetId"]		= _data->id();
	filterRef["filterName"]		= "KeepGamma";
	filterRef["filterId"]		= keepGamma->id();

	Json::Value own;
	own["nodeType"]			= "Column";
	own["columnName"]		= "contNormal";
	own["columnTypeUser"]	= -1;
	own["columnTypeDrop"]	= -1;

	Json::Value num;
	num["nodeType"]	= "Number";
	num["value"]	= 0;

	Json::Value greater;
	greater["nodeType"]			= "Operator";
	greater["operator"]			= ">";
	greater["leftArgument"]		= own;
	greater["rightArgument"]	= num;

	Json::Value conjunction;
	conjunction["nodeType"]			= "Operator";
	conjunction["operator"]			= "&";
	conjunction["leftArgument"]		= filterRef;
	conjunction["rightArgument"]	= greater;

	Json::Value tree;
	tree["formulas"] = Json::arrayValue;
	tree["formulas"].append(conjunction);

	model.fromJson(tree);

	const QString generated = tq(model.toR());
	QVERIFY2(generated.contains("Alpha.KeepGamma.logical"), qPrintable("Unexpected constructor emission: " + generated));

	//A by-name filter whose constructor half carries the filter-as-data reference: applying
	//it (setConstructorR, the FilterWindow easy-constructor path) auto-queues the run.
	Filter * ctorRef2 = _data->createFilter("CtorRef2", true);
	QVERIFY2(ctorRef2, "Could not create CtorRef2!");
	ctorRef2->setConstructorR(fq(generated));

	bool ctorRefRan		= false;
	QString ctorRefError;
	while(!ctorRefRan && filterByNameSpy.wait(120000))
		while(filterByNameSpy.count() > 0)
		{
			const QVariantList response = filterByNameSpy.takeFirst();
			if(response[1].toString() == "CtorRef2")
			{
				ctorRefError	= response[2].toString();
				ctorRefRan		= ctorRefError.isEmpty();
			}
		}

	QVERIFY2(ctorRefRan, qPrintable("The filter-as-data filter never ran cleanly: " + ctorRefError));

	//Value-pinned: the run keeps exactly the rows where BOTH verdicts hold, computed from
	//the same db values the engine reads (independent oracle, as in the outward test above).
	_data->checkForUpdates();

	{
		const Json::Value gammaData		= _data->column("contGamma")->jsonForCompare()["data"];
		const Json::Value normalData	= _data->column("contNormal")->jsonForCompare()["data"];
		QVERIFY2(gammaData.isArray() && gammaData.size() > 0 && gammaData.size() == normalData.size(), "fixture columns have the wrong shape");

		const boolvec & filtered = ctorRef2->filtered();
		QCOMPARE(int(filtered.size()), int(gammaData.size()));

		for(int i = 0; i < int(gammaData.size()); ++i)
			QCOMPARE(filtered[i], std::stod(gammaData[i].asString()) > 0 && std::stod(normalData[i].asString()) > 0);
	}

	//(b) The invalidation leg: renaming the REFERENCED filter invalidates the filter-as-data
	//reference too - the re-run fails LOUDLY with the typed message, nothing tombstoned.
	keepGamma->setName("KeepGammaRenamed");
	_engines->sendFilterByName(_data->id(), "CtorRef2", "*");

	bool invalidatedReply = false;
	QString invalidationError;
	while(!invalidatedReply && filterByNameSpy.wait(120000))
		while(filterByNameSpy.count() > 0)
		{
			const QVariantList response = filterByNameSpy.takeFirst();
			if(response[1].toString() == "CtorRef2")
			{
				invalidationError	= response[2].toString();
				invalidatedReply	= true;
			}
		}

	QVERIFY2(invalidatedReply, "The invalidated filter never answered");
	//The chain grammar's documented trade: an unresolvable chain is indistinguishable from an
	//ordinary R symbol at scan time, so the rename surfaces as R's own loud failure (object
	//not found) instead of the deprecated grammar's typed message. The run still fails
	//loudly, nothing tombstoned; the constructor's id stamps are the hook for a future
	//typed invalidation in the editor.
	QVERIFY2(!invalidationError.isEmpty(), "The invalidated filter-as-data reference must fail the run");
	QVERIFY2(invalidationError.contains("KeepGamma") || invalidationError.contains("not found"),
			qPrintable("Expected the loud failure to name the broken reference, got: " + invalidationError));

	disconnect(_pkg, &DataSetPackage::sendFilterByName,	_engines, &EngineSync::sendFilterByName);
}

///Regression for the per-analysis filter switch (the user report: switching which filter an
///analysis uses produced an R error in the results until a manual refresh): the engine encodes
///the analysis' options against the dataset's SHOWN filter view, and the preload read hands R
///the frame of that same view. Engine::runAnalysis used to switch the shown filter only AFTER
///the options were encoded, so the first run after a switch sent R options in the PREVIOUS
///filter's namespace while the frame used the new one: every statistic became Inf and the
///results serializer threw. The fix switches the shown filter (and re-anchors the current
///encoder) before the encode. This test drives the real Engine::runAnalysis with a hand-built
///analysis request (exactly what the desktop sends) and pins the contract: after the switch,
///the option tokens and the frame columns must live in the NEW filter's namespace and agree.
///NB: the desktop-side reply is deliberately irrelevant here (no Analysis object exists, so the
///representation would ignore it anyway); the run under test reports through a file the
///analysis function writes into the session dir.
void TestEngine::testAnalysisRunEncodesOptionsAgainstTheShownFilter()
{
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	const QString moduleLib = batchModuleLib();
	if(moduleLib.isEmpty())
		QSKIP("No module library with jaspBase and jsonlite: install JASP's modules or set JASP_TEST_MODULE_LIB");

	_engines->startStoppedEngine(_engineRep);
	QTRY_VERIFY_WITH_TIMEOUT(_engineRep->idle(), 60000);
	QVERIFY2(loadJaspBase(_engineRep, moduleLib), "Could not load jaspBase in the engine");

	//A second, genuinely different filter, in the state the user's world has: it EXISTS with a
	//real mask (half the rows, written straight to the db like any computed verdict - the engine
	//materializes it from there) and the analysis simply switches which filter it binds to. No
	//filter run in between: the shown filter must still be the default one when the switched run
	//arrives, which is exactly the situation the bug lived in.
	Filter * filterOdd = _data->createFilter("Filter 2", true);
	QVERIFY2(filterOdd != _data->defaultFilter(), "createFilter did not make a new filter");

	boolvec oddMask(_data->rowCount(), false);
	for(int r = 1; r < int(_data->rowCount()); r += 2)	//keep the odd V1 values (V1 counts 1..100)
		oddMask[r] = true;
	QVERIFY2(filterOdd->setFilterVector(oddMask), "Could not set Filter 2's verdicts");
	QCOMPARE(filterOdd->filteredRowCount(), int(_data->rowCount() / 2));

	//The analysis function under test: report what THIS run actually saw - the frame's column
	//names (the namespace the preload read delivered) and the option values (the namespace the
	//options were encoded in). They must agree, in EVERY run, whatever filter is shown.
	const QString sessionDir	= QString::fromStdString(TempFiles::sessionDirName());
	const QString obsFile1		= sessionDir + "/filterswitch-obs-1.txt",
					obsFile2		= sessionDir + "/filterswitch-obs-2.txt";
	QFile::remove(obsFile1);
	QFile::remove(obsFile2);

	const std::string rFunction =
		"function(jaspResults, dataset, options) {"
		"  out <- tryCatch({"
		"    vars <- paste(unlist(options$variables), collapse=',');"
		"    cols <- paste(colnames(dataset), collapse=',');"
		"    paste0('rows=', nrow(dataset), ';cols=', cols, ';vars=', vars)"
		"  }, error = function(e) paste0('error=', conditionMessage(e)));"
		"  writeLines(out, '%1');"
		"}";

	auto makeRequest = [&](const std::string & filterName, const QString & obsFile)
	{
		Json::Value request(Json::objectValue);
		request["typeRequest"]			= "analysis";
		request["id"]					= 424242;
		request["perform"]				= "run";
		request["name"]					= "testFilterSwitchNamespace";
		request["title"]				= "Filter switch namespace test";
		request["dataSetId"]			= _data->id();
		request["filter"]				= filterName;
		request["preloadData"]			= true;
		request["revision"]				= 1;
		request["resultFont"]			= "";
		request["dynamicModuleCall"]	= tq(rFunction).arg(obsFile).toStdString();

		//Same shape the desktop sends: a {value, types} term option plus its shouldEncode meta.
		Json::Value variables(Json::objectValue);
		variables["value"]				= Json::Value(Json::arrayValue);
		variables["value"].append("contNormal");
		variables["types"]				= Json::Value(Json::arrayValue);
		variables["types"].append("scale");
		Json::Value options(Json::objectValue);
		options["variables"]			= variables;
		Json::Value varMeta(Json::objectValue);
		varMeta["shouldEncode"]			= true;
		Json::Value meta(Json::objectValue);
		meta["variables"]				= varMeta;
		options[".meta"]				= meta;
		request["options"]				= options;

		return request;
	};

	//Run 1: on the dataset's default filter. Baseline: options and frame agree in its namespace.
	_engines->channel(_engineRep->channelNumber())->send(makeRequest("DEFAULT_FILTER", obsFile1).toStyledString());
	QTRY_VERIFY_WITH_TIMEOUT(QFile::exists(obsFile1), 180000);

	QStringList run1;
	{
		QFile f(obsFile1);
		QVERIFY2(f.open(QIODevice::ReadOnly), qPrintable("Could not read " + obsFile1));
		run1 = QTextStream(&f).readLine().split(';', Qt::KeepEmptyParts);
	}
	QVERIFY2(!run1.join(';').startsWith("error="), qPrintable("Run 1 errored in R: " + run1.join(';')));
	QCOMPARE(run1[0], "rows=100");
	const QString cols1 = run1[1].mid(5), vars1 = run1[2].mid(5);
	QVERIFY2(cols1.startsWith("JASPColumn_D1_F1_") && cols1.endsWith("_Encoded"),
			qPrintable("Run 1 frame is not in the default filter's namespace: " + run1[1]));
	QCOMPARE(vars1, cols1);			//the option tokens are the frame's columns

	//Run 2: THE SWITCH - the same analysis, the same options, now bound to Filter 2. Without the
	//fix this run encoded the options in the default filter's namespace (the shown filter at
	//encode time) while the frame used Filter 2's: vars stayed _F1_ while cols became _F2_ (and
	//the statistics silently all became Inf, which is what turned the user's results into an R
	//error). The regression pins both halves: the frame is the new namespace AND the options
	//moved with it.
	_engines->channel(_engineRep->channelNumber())->send(makeRequest("Filter 2", obsFile2).toStyledString());
	QTRY_VERIFY_WITH_TIMEOUT(QFile::exists(obsFile2), 180000);

	QStringList run2;
	{
		QFile f(obsFile2);
		QVERIFY2(f.open(QIODevice::ReadOnly), qPrintable("Could not read " + obsFile2));
		run2 = QTextStream(&f).readLine().split(';', Qt::KeepEmptyParts);
	}
	QVERIFY2(!run2.join(';').startsWith("error="), qPrintable("Run 2 errored in R: " + run2.join(';')));
	QCOMPARE(run2[0], "rows=50");	//the newly shown filter's mask is what the frame carries
	const QString cols2 = run2[1].mid(5), vars2 = run2[2].mid(5);
	QVERIFY2(cols2.startsWith("JASPColumn_D1_F2_") && cols2.endsWith("_Encoded"),
			qPrintable("Run 2 frame is not in Filter 2's namespace: " + run2[1]));
	QCOMPARE(vars2, cols2);			//THE regression: the options must be re-encoded into it too
}

///The read-side behavior of filter-as-data, end-to-end: a cross-dataset reference fails the
///run LOUDLY and TYPED (its mask indexes the other dataset's rows, which share no row space
///with this frame) EVEN when the referenced filter never ran - the dataset check runs before
///the mask lookup, so the error names the real problem instead of sending the user chasing a
///mask that was never the issue. And a filter that never ran still has well-defined stored
///verdicts: its FilterValues column is created as DEFAULT 1 (keep everything), exactly what
///its default rFilter would produce on a first run - referencing it as data materializes
///those verdicts and the run succeeds, value-pinned against the db. Nothing tombstoned,
///nothing silently degraded. The prepare-level unit side of these mechanics is pinned in
///TestAll::testPrepareSliceRunScriptFilterVectors.
void TestEngine::testFilterVectorReadSideBehavior()
{
	QVERIFY2(_data,			"No dataset!");
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	_engines->startStoppedEngine(_engineRep);

	connect(_pkg, &DataSetPackage::sendFilterByName, _engines, &EngineSync::sendFilterByName,	Qt::QueuedConnection);

	_data->setTitle("Alpha");

	//(a) Cross-dataset: Alpha's filter references Beta's filter as data. Beta's filter is
	//created but NEVER run (no mask anywhere - live or db), so if the mask lookup ran first
	//the error would be the misleading "run the filter first"; the dataset-mismatch check
	//must fire first and name the actual problem.
	DataSet * beta = _pkg->createDataSet();
	QVERIFY2(beta, "Could not create Beta!");
	_importer->loadDataSet(fq(_testLibrary().absoluteFilePath("csv/debug.csv")), beta, [](int){});
	beta->setTitle("Beta");
	Filter * betaF = beta->createFilter("BetaF", true);
	QVERIFY2(betaF, "Could not create BetaF!");	//no setRFilter: it never runs, no mask is ever written

	QSignalSpy filterByNameSpy(_engineRep, SIGNAL(filterByNameDone(int, QString, QString)));
	QVERIFY2(filterByNameSpy.isValid(), "Spy is broken!");

	Filter * crossRef = _data->createFilter("CrossRef", true);
	QVERIFY2(crossRef, "Could not create CrossRef!");
	crossRef->setConstructorR(fq("Beta.BetaF.logical & contNormal > 0"));

	bool crossAnswered = false;
	QString crossError;
	while(!crossAnswered && filterByNameSpy.wait(120000))
		while(filterByNameSpy.count() > 0)
		{
			const QVariantList response = filterByNameSpy.takeFirst();
			if(response[1].toString() == "CrossRef")
			{
				crossError		= response[2].toString();
				crossAnswered	= true;
			}
		}

	QVERIFY2(crossAnswered, "The cross-dataset filter never answered");
	QVERIFY2(!crossError.isEmpty(), "A cross-dataset filter-as-data reference must fail the run");
	QVERIFY2(crossError.contains("belongs to another dataset"), qPrintable("Expected the dataset-mismatch error, got: " + crossError));

	//(b) Same dataset, never-run filter: its stored verdicts still exist - the FilterValues
	//column is created as DEFAULT 1 (keep everything), which is exactly what the filter's
	//default rFilter would produce on a first run - so the mask materializes and the run
	//SUCCEEDS. Value-pinned: the combined verdicts are the never-run filter's all-TRUE
	//conjugated with contNormal > 0, i.e. exactly the rows with contNormal > 0.
	Filter * neverRan = _data->createFilter("NeverRan", true);
	QVERIFY2(neverRan, "Could not create NeverRan!");	//no setRFilter/constructorR: never queued, never run

	Filter * maskRef = _data->createFilter("MaskRef", true);
	QVERIFY2(maskRef, "Could not create MaskRef!");
	maskRef->setConstructorR(fq("Alpha.NeverRan.logical & contNormal > 0"));

	bool maskAnswered = false;
	QString maskError;
	while(!maskAnswered && filterByNameSpy.wait(120000))
		while(filterByNameSpy.count() > 0)
		{
			const QVariantList response = filterByNameSpy.takeFirst();
			if(response[1].toString() == "MaskRef")
			{
				maskError		= response[2].toString();
				maskAnswered	= true;
			}
		}

	QVERIFY2(maskAnswered, "The mask-ref filter never answered");
	QVERIFY2(maskError.isEmpty(), qPrintable("A never-run filter's stored (DEFAULT 1) verdicts should materialize, got: " + maskError));

	//Value-pinned against the same db values the engine reads (independent oracle, as in the
	//happy-path test above): the run keeps exactly the rows where contNormal > 0.
	_data->checkForUpdates();
	{
		const Json::Value normalData = _data->column("contNormal")->jsonForCompare()["data"];
		QVERIFY2(normalData.isArray() && normalData.size() > 0, "fixture column has the wrong shape");

		const boolvec & filtered = maskRef->filtered();
		QCOMPARE(int(filtered.size()), int(normalData.size()));

		for(int i = 0; i < int(normalData.size()); ++i)
			QCOMPARE(filtered[i], std::stod(normalData[i].asString()) > 0);
	}

	disconnect(_pkg, &DataSetPackage::sendFilterByName,	_engines, &EngineSync::sendFilterByName);
}
///The R bridge delivers date/datetime columns as native R vectors: a date column
///requested as itself arrives as `Date`, a datetime column as `POSIXct` with the column's
///timezone as `tzone`, and a currency column as a plain numeric whose code comes from
///`jaspGetColumnFormat`. Requests that would need a real conversion (date asked as scale/nominal)
///keep the old behaviour, and the header read delivers empty vectors with the same classes.
void TestEngine::testDateDatetimeNativeDelivery()
{
	QVERIFY2(_engines,		"No EngineSync!");
	QVERIFY2(_engineRep,	"No EngineRepresentation!");

	//Import the typed fixture so the dataset really has a date, a datetime and a currency column for
	//the engine to read: the import detects them from the file's own content.
	DataSet * typed = _pkg->createDataSet();
	QVERIFY2(typed, "Could not create the typed dataset!");

	DesktopCommunicator::singleton()->setKnownCsvDelimiter(';');
	DesktopCommunicator::singleton()->setKnownImportLocale(QLocale(QLocale::English, QLocale::UnitedStates));

	CSVImporter importer(false);
	importer.loadDataSet(fq(_testLibrary().absoluteFilePath("csv/CurrencyDateTime.csv")), typed, [](int){});

	DesktopCommunicator::singleton()->setKnownCsvDelimiter('\0');
	DesktopCommunicator::singleton()->setKnownImportLocale(std::nullopt);

	QVERIFY2(typed->columnCount() == 5, "the import should give the five columns of CurrencyDateTime.csv");
	QCOMPARE(typed->column("When")->type(),		columnType::date);
	QCOMPARE(typed->column("Stamp")->type(),	columnType::datetime);
	QCOMPARE(typed->column("Amount")->type(),	columnType::currency);

	//The csv importer leaves the datetime column zone-less ("" -> delivered as UTC); give it a
	//real timezone so the POSIXct tzone delivery is observable.
	typed->column("Stamp")->setTimezone("Europe/Amsterdam");

	_engines->startStoppedEngine(_engineRep);

	try
	{
		int requestId = 0;
		auto evalR = [&](const std::string & code, bool allowError = false) -> QString
		{
			QSignalSpy spy(_engineRep, &EngineRepresentation::rCodeReturned);
			if(!spy.isValid())
				throw std::runtime_error("rCodeReturned spy is broken!");

			const int target = requestId++;
			_engines->sendRCode(typed->id(), tq(code), target, false, "");

			bool	gotIt		= false;
			bool	hasError	= false;
			QString result;

			while(!gotIt && spy.wait(120000))
				while(spy.count() > 0)
				{
					const QVariantList response = spy.takeFirst();
					if(response[1].toInt() == target)
					{
						gotIt		= true;
						result		= response[0].toString();
						hasError	= response[2].toBool();
					}
				}

			if(!gotIt)
				throw std::runtime_error("No R reply for request " + std::to_string(target) + ": " + code);
			if(hasError && !allowError)
				throw std::runtime_error("R error for '" + code + "': " + fq(result));
			return result;
		};

		//In a real analysis the module imports jaspBase; the raw rCode evals here need it attached
		//explicitly (the engine only loads jaspBase's namespace lazily for jaspBase::: calls).
		const QString attached = evalR("suppressPackageStartupMessages(library(jaspBase)); 'attached'", true);
		if(!attached.contains("attached"))
			QSKIP(qPrintable("jaspBase is not available to the engine (library(jaspBase) returned '" + attached
							+ "'). Install Engine/jaspBase into the engine's R library path (build/Modules/Tools/R_cpp_includes_library) to run this test."));

		//A date column requested as itself arrives as a real Date vector, and its values are the
		//days since 1970-01-01 they are stored as - no conversion, no origin fiddling. Like any
		//all.columns read, the frame's columns carry the encoded names, so index via encodeColNames.
		QCOMPARE(evalR("df <- .readDataSetToEnd(all.columns=TRUE); paste(class(df[[encodeColNames('When')]]), collapse=',')"),	QString("Date"));
		QCOMPARE(evalR("df <- .readDataSetToEnd(all.columns=TRUE); as.character(df[[encodeColNames('When')]][1])"),				QString("2024-01-15"));

		//A datetime column arrives as POSIXct with the column's timezone, and its values are the
		//epoch-seconds-UTC they are stored as.
		QCOMPARE(evalR("df <- .readDataSetToEnd(all.columns=TRUE); paste(class(df[[encodeColNames('Stamp')]]), collapse=',')"),	QString("POSIXct,POSIXt"));
		QCOMPARE(evalR("df <- .readDataSetToEnd(all.columns=TRUE); attr(df[[encodeColNames('Stamp')]], 'tzone')"),				QString("Europe/Amsterdam"));
		QCOMPARE(evalR("df <- .readDataSetToEnd(all.columns=TRUE); paste(as.numeric(df[[encodeColNames('Stamp')]][1]))"),		QString("1705314600"));

		//The header read delivers empty vectors with the same classes (and tzone).
		QCOMPARE(evalR("df <- .readDataSetHeader(all.columns=TRUE); paste(class(df[[encodeColNames('When')]]), collapse=',')"),	QString("Date"));
		QCOMPARE(evalR("df <- .readDataSetHeader(all.columns=TRUE); paste(class(df[[encodeColNames('Stamp')]]), collapse=',')"),	QString("POSIXct,POSIXt"));
		QCOMPARE(evalR("df <- .readDataSetHeader(all.columns=TRUE); attr(df[[encodeColNames('Stamp')]], 'tzone')"),				QString("Europe/Amsterdam"));

		//A currency column is a plain numeric (no attributes) - its identity comes from the format.
		QCOMPARE(evalR("df <- .readDataSetToEnd(all.columns=TRUE); paste(class(df[[encodeColNames('Amount')]]), collapse=',')"),	QString("numeric"));
		QCOMPARE(evalR("df <- .readDataSetHeader(all.columns=TRUE); paste(class(df[[encodeColNames('Amount')]]), collapse=',')"),	QString("numeric"));
		QCOMPARE(evalR("jaspGetColumnFormat('Amount')$currencyCode"),								QString("EUR"));
		QCOMPARE(evalR("jaspGetColumnFormat('Amount')$timezone"),									QString(""));

		//jaspGetColumnFormat reports the timezone of the datetime column and nothing elsewhere.
		QCOMPARE(evalR("jaspGetColumnFormat('Stamp')$timezone"),									QString("Europe/Amsterdam"));
		QCOMPARE(evalR("jaspGetColumnFormat('When')$currencyCode"),									QString(""));

		//Requests that keep the old behaviour: a date asked as scale stays raw numbers, asked as
		//nominal stays a factor, and unknown columns format to empty strings. Requested columns
		//carry their encoded names like any other read, so index via encodeColNames.
		QCOMPARE(evalR("paste(class(.readDataSetToEnd(columns.as.numeric='When')[[encodeColNames('When')]]), collapse=',')"),	QString("numeric"));
		QCOMPARE(evalR("paste(as.numeric(.readDataSetToEnd(columns.as.numeric='When')[[encodeColNames('When')]][1]))"),			QString("19737"));
		QCOMPARE(evalR("paste(class(.readDataSetToEnd(columns.as.factor='When')[[encodeColNames('When')]]), collapse=',')"),	QString("factor"));
		QCOMPARE(evalR("jaspGetColumnFormat('NoSuchColumn')$currencyCode"),									QString(""));
	}
	catch(const std::exception & e) { QFAIL(e.what()); }
}

void TestEngine::testDescriptivesSingleVariableCompletes()
{
	//Regression: jaspTable::deriveColumnType (in the jaspBase the engine loads) classified a
	//column whose only formatted cell ({value, type, format}) is its first one as "unknown",
	//after which toRObject() called asString() on that object and threw
	//"Type is not convertible to string" - a fatalError for the whole analysis. Every
	//Descriptives run with exactly one variable hit this (the mixed cells of its table then
	//form single-row columns); with two variables the same columns have 2+ rows and completed.
	//
	//The run below is the real analysis path: the commander engine loads jaspBase +
	//jaspDescriptives from the installed module library (JASP_TEST_MODULE_LIB or the user
	//modules dir, like the other engine tests) and runs jaspBase::runJaspResults with the
	//options JASP itself generates for a one-variable Descriptives run, exactly like
	//Engine::runAnalysis hands them to R. Only the desktop-side request generation is replaced
	//by the captured fixture Tests/TestLibrary/descriptivesDefaultOptions.json (see the comment
	//at its use below for how to regenerate it). The engine saves the jaspResults RDS alongside
	//the JSON (JASP_RESULTS_RDS is always set for engines), which is the path that calls
	//toRObject().

	QVERIFY2(_engines, "No EngineSync!");

	EngineRepresentation * rcmd = _engines->createRCmdEngine();
	_engines->startStoppedEngine(rcmd);
	QTRY_VERIFY_WITH_TIMEOUT(rcmd->idle(), 60000);

	const QString moduleLib = batchModuleLib();
	if(moduleLib.isEmpty())
		QSKIP("No module library with jaspBase and jsonlite: install JASP's modules or set JASP_TEST_MODULE_LIB");
	if(!QDir(moduleLib + "/jaspDescriptives").exists())
		QSKIP("The module library has no jaspDescriptives: install JASP's modules to run this test");

	QVERIFY2(loadJaspBase(rcmd, moduleLib), "Could not load jaspBase in the commander engine");

	QSignalSpy spy(rcmd, SIGNAL(rCodeReturnedLog(const QString &, bool)));
	QVERIFY2(spy.isValid(), "Spy is broken!");

	//jaspBase is loaded already (module load request above), so library(jaspDescriptives)
	//resolves it against the loaded one instead of pulling the bundle's second copy - which
	//would reset all the C++ statics the engine installed (send/poll/log callbacks).
	rcmd->runScriptOnProcess("suppressPackageStartupMessages(library(jaspDescriptives)); 'descriptivesLoaded'");
	QVERIFY2(spy.wait(120000), "No reply while loading jaspDescriptives");
	const QString loadLog = spy.takeFirst()[0].toString();
	spy.clear();
	QVERIFY2(!loadLog.contains("Error", Qt::CaseInsensitive), qPrintable("library(jaspDescriptives) failed: " + loadLog));

	const QString optionsPath = _testLibrary().absoluteFilePath("descriptivesDefaultOptions.json");
	QVERIFY2(QFileInfo::exists(optionsPath), "The descriptives options fixture is missing");

	//The fixture carries the options exactly as R receives them in a Descriptives run (captured
	//by dumping the parsed options in jaspBase::runJaspResults for a two-variable run of
	//jaspDescriptives 0.98.1). The variables selection is replaced below with one contNormal
	//reference (encoded the way the engine encodes option values) plus its type.
	//runJaspResults is called with preloadData = FALSE and a wrapper that reads the dataset
	//itself through the typed-read bridge (.readDataSetToEnd, the mechanism the engine uses for
	//analyses that do not preload): the preloaded-delivery queue that Engine::runAnalysis fills
	//is not reachable from R, and without it the preloaded frame would not contain the typed
	//column descriptives indexes. Everything else - the real analysis code, the real results
	//objects, complete() and the RDS save that calls toRObject() - runs exactly as in JASP.
	const QString script = QString(
		"jaspBase:::setSaveLocation(tempdir(), 'jaspResults.json')\n"
		"jaspBase:::setWriteSealLocation(tempdir(), 'writeSeal.txt')\n"
		"optionsJson <- readLines('%1', warn = FALSE)\n"
		"options <- jsonlite::fromJSON(optionsJson, simplifyVector = FALSE)\n"
		"options$variables       <- list(encodeColNames('contNormal'))\n"
		"options$`variables.types` <- list('scale')\n"
		"runWrapper <- function(jaspResults, dataset, options) {\n"
		"	vars        <- unlist(options$variables)\n"
		"	types       <- unlist(options$`variables.types`)\n"
		"	numVars     <- vars[types == 'scale']\n"
		"	nomVars     <- vars[types %in% c('nominal', 'ordinal')]\n"
		"	dataset     <- .readDataSetToEnd(columns.as.numeric = if (length(numVars)) numVars else NULL,\n"
		"	                                 columns.as.ordinal  = if (length(nomVars)) nomVars else NULL)\n"
		"	jaspDescriptives::DescriptivesInternal(jaspResults = jaspResults, dataset = dataset, options = options)\n"
		"}\n"
		"	optionsJson <- jsonlite::toJSON(options, auto_unbox = TRUE, digits = NA, null = 'null')\n"
		"	result <- jaspBase::runJaspResults(name = 'Descriptives', title = 'Descriptive Statistics',\n"
		"	                                   dataKey = 'null', stateKey = 'null', options = optionsJson,\n"
		"	                                   functionCall = 'runWrapper', preloadData = FALSE)\n"
		"	cat('ENGINE_TEST_RESULT:', result, '\\n')\n").arg(fq(optionsPath));

	rcmd->runScriptOnProcess(script);
	QVERIFY2(spy.wait(180000), "No reply from the descriptives run");
	const QString runLog = spy.takeFirst()[0].toString();
	spy.clear();

	QVERIFY2(!runLog.contains("Error", Qt::CaseInsensitive), qPrintable("The descriptives run errored: " + runLog));
	QVERIFY2(runLog.contains("ENGINE_TEST_RESULT"), qPrintable("The analysis result marker is missing: " + runLog));

	//Success returns {"keep":[...]} from finishJaspResults; a fatalError comes back as a status
	//JSON instead (and an exception inside saveResults surfaces as an R error above).
	QVERIFY2(!runLog.contains("fatalError"), qPrintable("The analysis hit a fatalError: " + runLog));
	QVERIFY2(runLog.contains("\"keep\""), qPrintable("The analysis did not complete normally: " + runLog));
}


QTEST_MAIN(TestEngine)
