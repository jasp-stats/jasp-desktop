#include "testqml.h"
#include <QQmlEngine>
#include "tempfiles.h"
#include "processinfo.h"
#include "dirs.h"
#include <QDir>
#include "datasetprovider.h"
#include "workspace.h"
#include "recipeparamsmodel.h"
#include "utilities/allhelp.h"
#include "utilities/qmlutils.h"
#include "utilities/settings.h"
#include "qquick/scriptconstructorview.h"
#include <QtWebEngineQuick/qtwebenginequickglobal.h>

TestQml::TestQml(QObject *parent)
	: QObject{parent}
{
	// tst_webengine.qml has a WebEngineView, and QtWebEngine has to be initialized before the
	// QGuiApplication exists (same order as main.cpp). QUICK_TEST_MAIN_WITH_SETUP constructs this
	// object before quick_test_main_with_setup creates the application. Without it the results page
	// never loaded on the Windows CI runner.
	QtWebEngineQuick::initialize();

	//Keep the session dir out of the CWD, see TestAll::initTestCase.
	Dirs::setLocalAppdataDir(QDir::tempPath().toStdString() + "/jasp-test-runs");
	TempFiles::init(ProcessInfo::currentPID());
	TempFiles::clearSessionDir();
	
	Settings::informSettingsThatThisIsATest();

	DataSetProvider* prov = DataSetProvider::getProvider(false, true, parent);

	std::map<std::string, stringvec > dataSet;
	dataSet["TestInts"] = {"1", "2", "3", "4", "5"};
	dataSet["TestLetters"] = {"A", "B", "C", "D", "E"};
	dataSet["TestDoubles"] = {".2", "1.2", "0.6", "3.2", "1"};
	dataSet["TestNominal"] = {"1", "1", "1", "2", "2"};

	prov->loadDataSet(dataSet);

	//A second dataset with its own filters and its own columns: enough for per-list dataset
	//selection (VariablesListBase::dataSetSelectionOption, see tst_dataSetSelectionVariablesList.qml)
	//to select between, and for tests to prove two selecting lists look at *different* data:
	//"TestInts" exists in both datasets with different values, "SecondOnly" only here.
	//The first dataset is shown again right away, so all other QML tests keep looking at their data.
	if(DataSet * first = prov->dataSet())
	{
		Workspace * ws = first->workspace();

		std::map<std::string, stringvec > secondSet;
		secondSet["TestInts"]   = {"100", "200", "300"};
		secondSet["SecondOnly"] = {"x", "y", "z"};
		prov->loadDataSet(secondSet, 10, true, "Second");

		DataSet * second = ws ? ws->dataSetByTitle("Second") : nullptr;

		if(second)
		{
			second->addFilter();
			second->createFilter("ReopenMe", true);
		}

		//A dataset with fewer rows than columns, like the small data sets of module unit tests:
		//the type of a column at or past the row count must still be known
		//(see tst_fewRowsVariableTypes.qml). FewA is scale, the others are ordinal.
		std::map<std::string, stringvec > fewRowsSet;
		fewRowsSet["FewA"] = {"0.5", "1.5", "2.5"};
		fewRowsSet["FewB"] = {"5", "6", "7"};
		fewRowsSet["FewC"] = {"20", "30", "40"};
		fewRowsSet["FewD"] = {"3", "1", "2"};
		fewRowsSet["FewE"] = {"30", "10", "20"};
		prov->loadDataSet(fewRowsSet, 10, true, "FewRows");

		if(ws)
			ws->setShownDataSet(first);

		//Then reopen the database the way File > Open does: the workspace is rebuilt from the
		//stored rows and every test runs against a *reopened file* - the state the eager filter
		//materialisation of DataSet::dbLoad exists for. 'ReopenMe' reaches
		//the dataset/filter dropdown only because dbLoad materialised the stored row; the
		//reopen tests in tst_dataSetSelectionVariablesList.qml assert exactly that.
		prov->reloadWorkspace();
	}
}

void TestQml::applicationAvailable()
{
	// Initialization that only requires the QGuiApplication object to be available
}

void TestQml::qmlEngineAvailable(QQmlEngine *engine)
{
	// Initialization requiring the QQmlEngine to be constructed
	QmlUtils::setupQMLEngine(engine);

	// The multi-dataset fixture workspace (dataset 1 + "Second"), the same object the app
	// exposes as a context property for the data editors. The qualified-column-ref editor
	// tests (tst_qualifiedColumnRefs.qml) drive the picker/validator components
	// against it; the components take the workspace as a property, exactly like the
	// FilterWindow/ComputeColumnWindow/ComputeDataSetPanel wiring does.
	if(Workspace * ws = Workspace::singleton())
		engine->rootContext()->setContextProperty("workspace", ws);

	// Required: this harness never constructs a MainWindow, and the production
	// registration happens in the MainWindow constructor (not at static init).
	qmlRegisterType<ScriptConstructorView>("JASP", 1, 0, "ScriptConstructor");
	qmlRegisterUncreatableMetaObject(ScriptConstructorEnums::staticMetaObject, "JASP", 1, 0, "ScriptConstructorMode", "enums only");
	//The recipe params models: created and owned by Workspace, QML only binds to them (same
	//registrations as the app's - the DataSetWindow tests use the typed properties).
	qmlRegisterUncreatableType<RecipeColumnEntries>("JASP", 1, 0, "RecipeColumnEntries",	"Created by Workspace");
	qmlRegisterUncreatableType<LongToWideParams>	("JASP", 1, 0, "LongToWideParams",		"Created by Workspace");
	qmlRegisterUncreatableType<WideToLongParams>	("JASP", 1, 0, "WideToLongParams",		"Created by Workspace");
	qmlRegisterUncreatableType<MeasureGroup>		("JASP", 1, 0, "MeasureGroup",			"Created by WideToLongParams");
	qmlRegisterUncreatableType<MergeParams>			("JASP", 1, 0, "MergeParams",			"Created by Workspace");
	qmlRegisterUncreatableType<MergeInput>			("JASP", 1, 0, "MergeInput",			"Created by MergeParams");

	// DataSetWindow.qml reads mainWindow / dataSetPackage and the computedDataSetType
	// context ints - all normally registered by the MainWindow constructor. The harness
	// has no MainWindow: the stub carries just the window-visibility flag, while the
	// package stub exposes the harness's real Workspace singleton (so the window binds to
	// actual data and pane-visibility flows can be driven in tests). The enum values are
	// exposed as the same int context properties the app uses, allHelp is the real
	// generated help-texts object (its getters are plain strings), and columnsModel is
	// null: the recipe panes' type icons guard on it (constructing a ColumnsModel here
	// would need a DataSetTableModel + MainWindow singleton).
	engine->rootContext()->setContextProperty("mainWindow",							&_qmlTestMainWindow);
	engine->rootContext()->setContextProperty("dataSetPackage",						&_qmlTestDataSetPackage);
	engine->rootContext()->setContextProperty("helpModel",							&_qmlTestHelpModel);
	engine->rootContext()->setContextProperty("allHelp",							&_qmlTestAllHelp);
	engine->rootContext()->setContextProperty("columnsModel",						static_cast<QObject *>(nullptr));
	engine->rootContext()->setContextProperty("computedDataSetTypeNotComputed",		int(computedDataSetType::notComputed));
	engine->rootContext()->setContextProperty("computedDataSetTypeRCode",			int(computedDataSetType::rCode));
	engine->rootContext()->setContextProperty("computedDataSetTypeConstructorCode",	int(computedDataSetType::constructorCode));
	engine->rootContext()->setContextProperty("computedDataSetTypeLongToWide",		int(computedDataSetType::longToWide));
	engine->rootContext()->setContextProperty("computedDataSetTypeWideToLong",		int(computedDataSetType::wideToLong));
	engine->rootContext()->setContextProperty("computedDataSetTypeMerge",			int(computedDataSetType::merge));
	engine->rootContext()->setContextProperty("columnTypeScale",					int(columnType::scale));
	engine->rootContext()->setContextProperty("columnTypeOrdinal",					int(columnType::ordinal));
	engine->rootContext()->setContextProperty("columnTypeNominal",					int(columnType::nominal));
	engine->rootContext()->setContextProperty("columnTypeUnknown",					int(columnType::unknown));
	engine->rootContext()->setContextProperty("columnTypeNominalText",				int(columnType::nominalText));
	engine->rootContext()->setContextProperty("columnTypeCurrency",					int(columnType::currency));
	engine->rootContext()->setContextProperty("columnTypeDate",						int(columnType::date));
	engine->rootContext()->setContextProperty("columnTypeDatetime",					int(columnType::datetime));
}

void TestQml::cleanupTestCase()
{
}

Workspace * QmlTestDataSetPackageStub::workspace() const
{
	return Workspace::singleton();
}

QUICK_TEST_MAIN_WITH_SETUP(qmltest, TestQml);
// NB: no `#include "testqml.moc"` here: TestQml (and the other Q_OBJECT classes) live in
// testqml.h, whose moc output AUTOMOC compiles separately. Including the (empty) source .moc
// only made AutoMoc warn "includes the moc file, but does not contain a Q_OBJECT".
