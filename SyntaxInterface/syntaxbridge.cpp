//
// Copyright (C) 2013-2025 University of Amsterdam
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

#include "syntaxbridge_interface.h"
#include "syntaxbridge.h"
#include <QQmlApplicationEngine>
#include <QQmlContext>
#include <QFileInfo>
#include <QQmlComponent>
#include <QQuickItem>
#include <QCoreApplication>
#include <QEvent>
#include <QDir>
#include <QThread>
#include <QQmlIncubator>
#include "controls/jaspcontrol.h"
#include "datasetprovider.h"
#include "databridge.h"
#include "rbridge.h"
#include "processinfo.h"
#include "tempfiles.h"
#include "analysisbase.h"
#include "analysisform.h"
#include "rsyntax/rsyntax.h"
#include "preferencesmodelbase.h"
#include "log.h"
#include "utilities/qmlutils.h"
#include "dirs.h"
#include "utilities/appdirs.h"
#include "modules/dynamicmodule.h"
#include "utilities/messageforwarder.h"
#include "archivereader.h"
#include "databaseinterface.h"
#include "columnencoder.h"
#include "columnencodercontext.h"

#include <string>
#include <vector>
#include <cstdlib>
#include <ostream>

#include <QtPlugin>
#ifdef USE_QT_STATIC_LIBS
Q_IMPORT_PLUGIN(QMinimalIntegrationPlugin)
#endif
Q_IMPORT_PLUGIN(JASP_ControlsPlugin)

#define _STRINGIZE(x) #x
#define STRINGIZE(x) _STRINGIZE(x)

static bool									gl_initialized					= false;
static bool									gl_initializedDbInMemory		= false;
static bool									gl_rBridgeInitialized			= false;
static bool									gl_jaspBaseInitialized			= false;
static QGuiApplication			*			gl_application					= nullptr;
static QQmlEngine				*			gl_qmlEngine					= nullptr;
static DataBridge				*			gl_dataBridge					= nullptr;
static QMap<QString, std::pair<QDateTime, AnalysisForm* > >	gl_qmlFormMap;
static QMap<QString, std::pair<QDateTime, Modules::DynamicModule* > >	gl_moduleMap; ///< per module folder, see moduleOfQmlFile
static int									gl_applicationArgc				= 0;
static std::vector<std::string>				gl_applicationArgvStorage;
static std::vector<char*>					gl_applicationArgv;

static bool									gl_verbose						=
#ifdef JASP_DEBUG
	true;
#else
	false;
#endif
static bool									gl_logInitialized				= false;
static bool									gl_qtMessageHandlerInstalled	= false;

static std::string							gl_param_resultFont				=
#ifdef WIN32
	"Arial,sans-serif,freesans,\"Segoe UI\"";
#elif __APPLE__
	"\"Lucida Grande\",Helvetica,Arial,sans-serif,\"Helvetica Neue\",freesans";
#else
	"freesans,sans-serif";
#endif

namespace
{
	bool	gl_loggingInitialized = false;
}

static void configureBridgeLogging(bool verbose)
{
	if(!gl_loggingInitialized)
	{
		Log::init(&Log::nullStream());
		gl_loggingInitialized = true;
	}

	Log::setDefaultDestination(verbose ? logType::cout : logType::null);
	Log::setWhere(verbose ? logType::cout : logType::null);
}

static bool readJaspJsonEntry(Json::Value & root, const char * filePath, const char * entry, std::string * error = nullptr)
{
	try
	{
		if (!filePath || std::string(filePath).empty())
		{
			if (error)
				*error = "Cannot read from an empty JASP archive path.";
			return false;
		}

		ArchiveReader reader(filePath, entry);
		if (!reader.archiveExists())
		{
			if (error)
				*error = std::string("JASP archive ") + filePath + " does not exist.";
			else
				Log::log() << "JASP archive does not exist." << std::endl;
			return false;
		}

		int errorCode = 0;
		std::string json = reader.readAllData(sizeof(char), errorCode);
		if (errorCode != 0)
		{
			if (error)
				*error = std::string("Could not read entry ") + entry + " from JASP archive " + filePath + ".";
			else
				Log::log() << "Could not read JASP archive entry." << std::endl;
			return false;
		}

		Json::Reader parser;
		if (!parser.parse(json, root))
		{
			if (error)
				*error = std::string("Could not parse entry ") + entry + " from JASP archive " + filePath + ".";
			else
				Log::log() << "Could not parse JASP archive entry." << std::endl;
			return false;
		}
		return true;
	}
	catch (const std::exception & exception)
	{
		if (error)
			*error = std::string("Could not read entry ") + entry + " from JASP archive " + (filePath ? filePath : "") + ": " + exception.what();
		else
			Log::log() << "Could not read JASP archive entry." << std::endl;
		return false;
	}
}

static const char* statusResult(Json::Value status)
{
	static std::string result;
	result = status.toStyledString();
	return result.c_str();
}

static bool envFlagEnabled(const char * name)
{
	const char * value = std::getenv(name);
	if (!value)
		return false;

	std::string flag(value);
	return flag == "1" || flag == "true" || flag == "TRUE" || flag == "yes" || flag == "YES";
}

static void syntaxBridgeQtMessageHandler(QtMsgType type, const QMessageLogContext &, const QString & message)
{
	if (gl_verbose || type == QtFatalMsg)
		Log::log() << fq(message) << std::endl;

	if (type == QtFatalMsg)
		std::abort();
}

static void configureLogging()
{
	if (!gl_logInitialized)
	{
		gl_verbose = envFlagEnabled("JASP_SYNTAX_VERBOSE");
		Log::init(&Log::nullStream());
		gl_logInitialized = true;
	}

	if (!gl_qtMessageHandlerInstalled)
	{
		qInstallMessageHandler(syntaxBridgeQtMessageHandler);
		gl_qtMessageHandlerInstalled = true;
	}

	Log::setDefaultDestination(gl_verbose ? logType::cout : logType::null);
	Log::setWhere(gl_verbose ? logType::cout : logType::null);
}

static Json::Value statusBase(const char * operation)
{
	Json::Value status(Json::objectValue);
	status["operation"] = operation;
	status["ok"] = false;
	return status;
}

static const char* statusError(Json::Value status, const std::string & error)
{
	status["ok"] = false;
	status["error"] = error;
	configureLogging();
	Log::log() << error << std::endl;
	return statusResult(status);
}

/// The module a qml form comes from, with its Upgrades.qml loaded: <module>/inst/qml/Form.qml in the sources of a module, <package>/qml/Form.qml in an installed one.
/// Loading a module is not cheap and every wrapper call asks for it, so it is kept until its Upgrades.qml changes.
/// Gives nullptr when there is no module to load there: the options are then simply not upgraded.
static Modules::DynamicModule * moduleOfQmlFile(const QString & qmlFile)
{
	QDir moduleDir = QFileInfo(qmlFile).absoluteDir(); // .../qml

	if (!moduleDir.cdUp())
		return nullptr;

	if (moduleDir.dirName() == "inst" && !moduleDir.exists("DESCRIPTION"))
		moduleDir.cdUp();

	const QString	modulePath	= moduleDir.absolutePath();
	const bool		inInst		= QFileInfo(modulePath + "/inst").isDir(); // same rule as DynamicModule::initialize
	const QDateTime	modified	= QFileInfo(modulePath + (inInst ? "/inst/" : "/") + tq(Modules::DynamicModule::getQmlUpgradesFilename())).lastModified();

	if (gl_moduleMap.contains(modulePath) && gl_moduleMap[modulePath].first == modified)
		return gl_moduleMap[modulePath].second;

	if (gl_moduleMap.contains(modulePath) && gl_moduleMap[modulePath].second)
		gl_moduleMap[modulePath].second->deleteLater();

	Modules::DynamicModule * module = nullptr;

	try
	{
		module = new Modules::DynamicModule(gl_application, gl_qmlEngine->rootContext(), modulePath, false);
		module->initialize(gl_qmlEngine->rootContext());
	}
	catch (const std::exception & e)
	{
		Log::log() << "Could not load the module of " << fq(qmlFile) << " from " << fq(modulePath) << ": " << e.what() << std::endl;

		if (module)
			module->deleteLater();
		module = nullptr;
	}

	gl_moduleMap[modulePath] = std::make_pair(modified, module);

	return module;
}

static ColumnEncoder * extraColumnEncoder()
{
	return gl_dataBridge ? gl_dataBridge->extraEncodings() : nullptr;
}

static ColumnEncoder & requireExtraColumnEncoder()
{
	ColumnEncoder * encoder = extraColumnEncoder();
	if(!encoder)
		throw std::runtime_error("Cannot access extra option encodings without an initialized DataBridge.");

	return *encoder;
}

static Json::Value columnEncoderContextJson()
{
	ColumnEncoder * extraEncoder = extraColumnEncoder();
	//The columns come from the shown dataset; its canonical only mints indices - the tokens are
	//minted by the filter VIEWS - so capture the prefix from the shown filter's view as well
	//(the process-global one only mirrors the dataset namespace after a read redirected it, which
	//made the capture order-dependent).
	DataSet * dataSet = gl_dataBridge ? gl_dataBridge->provideAndUpdateDataSet() : nullptr;

	return ColumnEncoderContext(
		dataSet ? dataSet->getColumnTypesMap() : ColumnEncoder::colTypeMap(),
		extraEncoder ? extraEncoder->currentNames() : ColumnEncoder::colTypeMap(),
		//The tokens ride the shown filter's VIEW namespace (JASPColumn_D<dsId>_F<filterId>_,
		//) - the canonical itself carries no prefix.
		dataSet && dataSet->shownEncoder() ? dataSet->shownEncoder()->encodePrefix() : std::string()
	).toJson();
}

static Json::Value analysisOptionsStatus(const char * filePath, int analysisNr, bool flattenTypes = false)
{
	Json::Value status = statusBase(flattenTypes ? "syntaxBridgeFlattenedAnalysisOptionsFromJaspFile" : "syntaxBridgeAnalysisOptionsFromJaspFile");
	status["analysisNr"] = analysisNr;

	Json::Value analysesJson;
	std::string error;
	if (!readJaspJsonEntry(analysesJson, filePath, "analyses.json", &error))
	{
		status["failure"] = "read";
		status["error"] = error;
		return status;
	}

	const Json::Value & analyses = analysesJson.isArray() ? analysesJson : analysesJson["analyses"];
	if (!analyses.isArray())
	{
		status["failure"] = "schema";
		status["error"] = std::string("JASP archive analyses.json does not contain an analyses array.");
		return status;
	}

	status["analysisCount"] = static_cast<Json::UInt64>(analyses.size());
	if (analysisNr < 0 || analysisNr >= int(analyses.size()))
	{
		status["failure"] = "index";
		status["error"] = std::string("Could not find analysis ") + std::to_string(analysisNr) + " in JASP archive.";
		return status;
	}

	const Json::Value & options = analyses[analysisNr]["options"];
	if (options.isNull())
	{
		status["failure"] = "schema";
		status["error"] = std::string("Analysis ") + std::to_string(analysisNr) + " does not contain options.";
		return status;
	}

	status["ok"] = true;
	status["options"] = options;

	if (flattenTypes)
		ColumnEncoder::flattenTypesInOptions(status["options"]);

	return status;
}

static void clearRequestedDataState()
{
	rbridge_setWantedCols(ColumnEncoder::colsPlusTypes());

	ColumnEncoder::colTypeMap noColumns;
	ColumnEncoder::columnEncoder()->setCurrentNames(noColumns);

	if (ColumnEncoder * encoder = extraColumnEncoder())
		encoder->setCurrentNames(noColumns);
}

static void clearDataBridgeState()
{
	clearRequestedDataState();
	rbridge_clearDataBridge();

	if (gl_dataBridge)
	{
		delete gl_dataBridge;
		gl_dataBridge = nullptr;
	}
}

static void createDataBridge(bool dbInMemory)
{
	gl_dataBridge = new DataBridge(ProcessInfo::currentPID(), dbInMemory);
	rbridge_setDataBridge(gl_dataBridge);
	gl_initializedDbInMemory = dbInMemory;
}

static void clearQmlFormCache()
{
	for (auto value : gl_qmlFormMap.values())
		deleteQuickItem(value.second);

	if (gl_application)
		QCoreApplication::sendPostedEvents(nullptr, QEvent::DeferredDelete);

	gl_qmlFormMap.clear();

	if (gl_qmlEngine)
	{
		gl_qmlEngine->clearSingletons();
		gl_qmlEngine->clearComponentCache();
	}
}

//QmlUtils::setupQMLEngine sets the `dataSetInfo` context property (rowCount, dataAvailable... that
//forms bind to, e.g. `max: dataSetInfo.rowCount`) to the VariableInfo of the Workspace that exists at
//that moment. The Workspace owns that VariableInfo, and the bridge replaces the Workspace on every
//reset (each unnamed loadDataSet, a .jasp load, clearing the dataset state): the property then points
//at a deleted object and reads as null in QML, so such bindings fail and the form rejects valid values.
//Desktop keeps one Workspace for its whole life, which is why it never needed this.
static void syncDataSetInfoContextProperty()
{
	if (!gl_qmlEngine)
		return;

	QObject		* varInfo = Workspace::singleton() ? Workspace::singleton()->varInfo() : nullptr;
	QQmlContext	* context = gl_qmlEngine->rootContext();

	if (context->contextProperty("dataSetInfo").value<QObject*>() != varInfo)
		context->setContextProperty("dataSetInfo", varInfo);
}

static DataSetProvider* resetDataProvider(bool dbInMemory, bool resetDataSet)
{
	bool providerWillBeRecreated = gl_initialized && gl_initializedDbInMemory != dbInMemory;
	//resetDataSet destroys the workspace every cached form may still be bound to (dropdowns
	//point at its Filters, forms at its columns) - so those forms have to go with it, or the
	//next parseOptions touches freed memory and segfaults.
	if (providerWillBeRecreated || resetDataSet)
		clearQmlFormCache();

	DataSetProvider * provider = DataSetProvider::getProvider(dbInMemory, resetDataSet, gl_application);
	gl_initializedDbInMemory = dbInMemory;
	syncDataSetInfoContextProperty();
	return provider;
}

static bool recreateCleanDataBridgeState(bool dbInMemory)
{
	try
	{
		clearDataBridgeState();
		DataSetProvider::getProvider(!dbInMemory, true, gl_application);
		resetDataProvider(dbInMemory, true);
		createDataBridge(dbInMemory);
		return gl_dataBridge != nullptr;
	}
	catch (const std::exception & exception)
	{
		Log::log() << "Could not restore SyntaxInterface native dataset state after failed JASP archive load: " << exception.what() << std::endl;
	}
	catch (...)
	{
		Log::log() << "Could not restore SyntaxInterface native dataset state after failed JASP archive load." << std::endl;
	}

	return false;
}

extern "C" {
void STDCALL syntaxBridgeClearQmlState()
{
	clearQmlFormCache();
}

void STDCALL syntaxBridgeClearDataSetState()
{
	clearDataBridgeState();

	if (gl_initialized)
	{
		resetDataProvider(gl_initializedDbInMemory, true);
		createDataBridge(gl_initializedDbInMemory);
	}
}

void STDCALL syntaxBridgeClearNativeState()
{
	syntaxBridgeClearQmlState();
	syntaxBridgeClearDataSetState();
}

void STDCALL syntaxBridgeCleanup()
{
	syntaxBridgeClearQmlState();
}

void STDCALL syntaxBridgeShutdown()
{
	syntaxBridgeClearQmlState();
	clearDataBridgeState();

	if (gl_initialized)
	{
		DataSetProvider * provider = DataSetProvider::getProvider(gl_initializedDbInMemory, false, gl_application);
		delete provider;
	}

	if (gl_qmlEngine)
	{
		delete gl_qmlEngine;
		gl_qmlEngine = nullptr;
	}

	if (gl_application)
	{
		gl_application->processEvents();
		delete gl_application;
		gl_application = nullptr;
	}

	gl_applicationArgc = 0;
	gl_applicationArgv.clear();
	gl_applicationArgvStorage.clear();
	gl_initialized = false;
	gl_initializedDbInMemory = false;
	gl_rBridgeInitialized = false;
	gl_jaspBaseInitialized = false;
}

int STDCALL syntaxBridgeLoadDataSet(const SyntaxBridgeDataSet* syntaxBridgeDataSet, bool dbInMemory, int threshold, bool orderLabelsByValue)
{
	return syntaxBridgeLoadDataSetWithLevels(syntaxBridgeDataSet, nullptr, dbInMemory, threshold, orderLabelsByValue);
}

int STDCALL syntaxBridgeLoadDataSetWithLevels(const SyntaxBridgeDataSet* syntaxBridgeDataSet, const SyntaxBridgeColumnLevels* columnLevels, bool dbInMemory, int threshold, bool orderLabelsByValue)
{
	if (!init(dbInMemory))
	{
		Log::log() << "Error during initialization" << std::endl;
		return -1;
	}

	DataSetProvider* provider = nullptr;
	if (gl_initializedDbInMemory != dbInMemory)
	{
		clearDataBridgeState();
		provider = resetDataProvider(dbInMemory, true);
		createDataBridge(dbInMemory);
	}
	else
	{
		//Unnamed (legacy) loads replace the data, so they reset - and go through
		//resetDataProvider() so the QML form cache bound to the old workspace is dropped too.
		//Named multi-dataset loads must ACCUMULATE in the workspace - a fresh state is
		//established by clearNativeState() before loadDataSets(), not by each individual load.
		const bool named = syntaxBridgeDataSet->name && *syntaxBridgeDataSet->name;
		provider = named ? DataSetProvider::getProvider(dbInMemory, false, gl_application)
		                 : resetDataProvider(dbInMemory, true);
	}

	std::map<std::string, stringvec >	dataSet,
										levels;

	for (int colNr = 0; colNr < syntaxBridgeDataSet->columnCount; colNr++)
	{
		const SyntaxBridgeColumn& column  = syntaxBridgeDataSet->columns[colNr];
		stringvec values;
		for (int rowNr = 0; rowNr < syntaxBridgeDataSet->rowCount; rowNr++)
			values.push_back(column.values[rowNr]);
		dataSet[column.name] = values;

		if (columnLevels && columnLevels[colNr].levelCount > 0 && columnLevels[colNr].levels)
		{
			stringvec & columnLevelValues = levels[column.name];
			for (int levelNr = 0; levelNr < columnLevels[colNr].levelCount; levelNr++)
				if (columnLevels[colNr].levels[levelNr])
					columnLevelValues.push_back(columnLevels[colNr].levels[levelNr]);
		}
	}

	//Desktop's type-guess threshold IS its thresholdScale preference, so module QML reading
	//preferencesModel.thresholdScale (e.g. a hidden option) sees the threshold this data was imported with.
	PreferencesModelBase::preferences()->setThresholdScale(threshold);

	//A named dataset goes into the workspace as its own DataSet (with id + encoder prefix, titled);
	//an unnamed one keeps the legacy behaviour of filling the shown dataset.
	provider->loadDataSet(dataSet, threshold, orderLabelsByValue,
	                      syntaxBridgeDataSet->name && *syntaxBridgeDataSet->name ? tq(syntaxBridgeDataSet->name) : QString(),
	                      levels);

	//Either way the just-loaded dataset is the shown one: hand its REAL database id back so
	//callers (jaspSyntax, jaspTools) can refer to it by the invariant instead of the title.
	return provider->dataSet() ? provider->dataSet()->id() : -1;
}

void STDCALL syntaxBridgeLoadDataSetFromJaspFile(const char * filePath, bool dbInMemory)
{
	syntaxBridgeLoadDataSetFromJaspFileStatus(filePath, dbInMemory);
}

const char* STDCALL syntaxBridgeLoadDataSetFromJaspFileStatus(const char * filePath, bool dbInMemory)
{
	Json::Value status = statusBase("syntaxBridgeLoadDataSetFromJaspFile");
	status["dbInMemoryRequested"] = dbInMemory;
	status["dbInMemoryUsed"] = false;

	if (!filePath || std::string(filePath).empty())
		return statusError(status, "Cannot load dataset from an empty JASP archive path.");

	if (dbInMemory)
		status["warning"] = "dbInMemory=TRUE is ignored for .jasp archives; SyntaxInterface loads archive databases through file-backed internal.sqlite.";

	if (!init(false))
	{
		return statusError(status, "Error during initialization.");
	}

	bool nativeStateMutated = false;

	try
	{
		Json::Value manifest;
		std::string manifestError;
		if (!readJaspJsonEntry(manifest, filePath, "manifest.json", &manifestError))
			return statusError(status, manifestError);

		std::string jaspVersionStr = manifest.get("jaspVersion", "").asString();
		std::string archiveVersionStr = manifest.get("jaspArchiveVersion", "").asString();
		if (archiveVersionStr.empty())
			return statusError(status, "JASP archive manifest is missing jaspArchiveVersion.");
		if (jaspVersionStr.empty())
			return statusError(status, "JASP archive manifest is missing jaspVersion.");

		status["jaspArchiveVersion"] = archiveVersionStr;
		status["jaspVersion"] = jaspVersionStr;

		Version jaspVersion(jaspVersionStr);

		// Keep SyntaxInterface below Desktop's DataSetPackage/UI ownership while
		// mirroring the archive import steps that matter for backend replay:
		// extract internal.sqlite, upgrade it for the saved JASP version, then
		// expose it through the bridge-owned DataBridge.
		clearDataBridgeState();
		nativeStateMutated = true;
		DataSetProvider * provider = resetDataProvider(false, false);
		provider->closeDatabase();
		ArchiveReader(filePath, DatabaseInterface::singleton()->dbFile(true)).writeEntryToTempFiles([](float) {});
		provider->loadDatabase(jaspVersion);
		syncDataSetInfoContextProperty();   //loadDatabase replaced the Workspace
		status["databaseUpgraded"] = true;
		createDataBridge(false);

		DataSet * dataSet = gl_dataBridge ? gl_dataBridge->provideAndUpdateDataSet() : nullptr;
		if (!dataSet)
		{
			status["nativeStateRestored"] = recreateCleanDataBridgeState(false);
			return statusError(status, std::string("Could not load dataset from JASP archive ") + filePath + ": no dataset was provided by the bridge.");
		}

		status["ok"] = true;
		status["columnCount"] = static_cast<Json::UInt64>(dataSet->columnCount());
		status["rowCount"] = static_cast<Json::UInt64>(dataSet->rowCount());
		return statusResult(status);
	}
	catch (const std::exception & exception)
	{
		if (nativeStateMutated)
			status["nativeStateRestored"] = recreateCleanDataBridgeState(false);
		return statusError(status, std::string("Could not load dataset from JASP archive ") + filePath + ": " + exception.what());
	}
}

const char* STDCALL syntaxBridgeLoadQmlAndParseOptions(const char* moduleName, const char* analysisName, const char* qmlFile, const char* options, const char* version, bool preloadData)
{
	Json::Value status;
	Json::Reader reader;
	if (!reader.parse(syntaxBridgeLoadQmlAndParseOptionsStatus(moduleName, analysisName, qmlFile, options, version, preloadData), status))
		return "";
	if (!status["ok"].asBool())
		return "";

	static std::string result;
	result = status["options"].toStyledString();
	return result.c_str();
}

//An empty dataset selection: nothing given, "" (or only spaces), or a {types, value} with such a value.
static bool isEmptyDataSetSelection(const Json::Value & value)
{
	const Json::Value & inner = value.isObject() && value.isMember("value") ? value["value"] : value;

	return inner.isNull() || (inner.isString() && tq(inner.asString()).trimmed().isEmpty());
}

//forRun false: the options the form gives, e.g. its defaults (jaspSyntax::parseQmlOptions), and no run follows. A dataset
//selection option that names no dataset then stays empty instead of failing, as no dataset needs to be loaded to know
//them, and no multi-dataset run is prepared (no slices are queued). A selection that is given must still resolve.
//The constraints of the controls (min, max...) do not fail the parse either: they may depend on data that is not
//loaded (`max: dataSetInfo.rowCount` is 0 without data, so a field with min 1 rejects its own default), and the run
//checks them anyway, with its data. What they say is given back as status["constraintErrors"].
static const char* loadQmlAndParseOptionsStatus(const char* statusName, const char* moduleName, const char* analysisName, const char* qmlFile, const char* options, const char* version, bool preloadData, bool forRun)
{
	if (!init())
		return statusError(statusBase(statusName), "Error during initialization.");

	//Request boundary, exactly like Engine::receiveAnalysisMessage: a slice queue is only ever
	//valid for the request that filled it. The aware branch below refills it through
	//prepareMultiDataSetRun; anything else (non-aware parse, early error return, an aware run
	//whose R side died before consuming every slice) must leave NOTHING behind - otherwise the
	//next request's dataset reads silently get handed the previous run's dataset/filter/columns.
	if (gl_dataBridge)
		gl_dataBridge->setMultiDataSetQueue({});

	//Whatever replaced the Workspace since the last request, the form must see the current one.
	syncDataSetInfoContextProperty();

	std::string qmlFileStr		= qmlFile,
				versionStr		= version,
				analysisNameStr	= analysisName,
				moduleNameStr	= moduleName;

	AnalysisForm* form = getQmlForm(tq(qmlFileStr), true); // fresh: the options not given get the defaults of the form, not the values of a previous request
	if (!form)
		return statusError(statusBase(statusName), "Cannot create QML Form " + qmlFileStr);

	//Request boundary again (see the queue clear above): raw selection values from a previous
	//parse must never be picked up by a host registering during this one.
	form->setPendingDataSetSelectionRawValues(Json::Value());

	//Dataset selection options carry the syntax surface: human strings only - the
	//bare dataset TITLE for a dataset's default filter, or the dropdown label "title - filterName"
	//for a named one, resolved by EXACT lookup against Workspace::datasetSelectionSurfaceMap()
	//(never parsed or split: titles may contain " - " or ":"). The control contract everywhere
	//carries FILTER ids, so the translation happens here, before anything binds, and the QML side
	//stays byte-identical in desktop and syntax mode. There is no numeric-id path: a number
	//resolves only when a dataset is titled that number (the title-shadows-id confusion went away together
	//with id acceptance). Unknown strings fail loudly, listing what IS selectable. Hosts that did
	//not exist yet when this parse ran (async ComponentsList instantiation) get the still
	//untranslated raw values handed to the form as pending, and resolve their own option the
	//moment they register it. (The bound DropDown itself cannot flag emptiness - it holds
	//unmatched values pending - so this raw check stays the gatekeeper.)
	Json::Value rawOptions;
	Json::Reader rawReader;
	if (!rawReader.parse(options, rawOptions))
		return statusError(statusBase(statusName), "Could not parse the options json");

	std::string optionsToParse = options;
	Json::Value emptySelections(Json::arrayValue);   //without a run: the selection options that name no dataset

	if (const QStringList selectionOptions = form->dataSetSelectionOptionNames(); !selectionOptions.isEmpty())
	{
		Json::Value pending = rawOptions;   //what late hosts may still resolve from

		Workspace * workspace = gl_dataBridge ? gl_dataBridge->workspace() : nullptr;

		for (const QString & option : selectionOptions)
		{
			const std::string key = option.toStdString();

			const Json::Value value = rawOptions.isMember(key) ? rawOptions[key] : Json::Value("");

			if (!forRun && isEmptyDataSetSelection(value))
			{
				rawOptions.removeMember(key);
				pending.removeMember(key);
				emptySelections.append(key);
				continue;
			}

			int	   filterId = -1;
			QString error;

			if (!workspace)
				return statusError(statusBase(statusName),
					"The dataset selection option '" + key + "' must name one of the loaded datasets (none are loaded)");

			if (!workspace->resolveDataSetSelectionValue(option, value, filterId, error))
				return statusError(statusBase(statusName), error.toStdString());

			rawOptions[key]	= std::to_string(filterId);   //strings, exactly like the desktop dropdown writes them
			pending.removeMember(key);                    //resolved; late hosts need nothing of it
		}

		Json::StreamWriterBuilder writer;
		writer["indentation"] = "";
		optionsToParse = Json::writeString(writer, rawOptions);

		form->setPendingDataSetSelectionRawValues(pending);
	}

	Json::Value parsedOptions;
	std::string errorMsg;
	// parseOptions now REPORTS the generated Engine tree (values + send-time .meta
	//minus provenance + the transient .filterIds sidecar), not a stored mirror - the
	//binding below wrote every value through its control, so this is the same state, generated.
	//The wrapper passes the version its syntax was written for: the Upgrades.qml of the module of the form
	//brings options of an older version up to date before they are bound, like the desktop does for a jasp file.
	Modules::UpgradeMsgs		upgradeMsgs;
	Modules::DynamicModule	*	formModule		= moduleOfQmlFile(tq(qmlFileStr)),
							*	module			= versionStr.empty() ? nullptr : formModule;

	//The options are upgraded to the version of the module of the form: that is the version the form is for now
	if (form->analysisObj())
		form->analysisObj()->setModuleAnalysis(moduleNameStr, analysisNameStr, formModule ? formModule->version() : AppInfo::version);

	//Without form errors, the parse failed only on the constraints of controls, after it generated the options:
	//without a run, these options are kept (see above).
	std::string constraintErrors;

	if (!form->parseOptions(optionsToParse.c_str(), parsedOptions, errorMsg, versionStr, module, analysisNameStr, &upgradeMsgs))
	{
		if (forRun || !form->errors().isEmpty())
			return statusError(statusBase(statusName), "Error when parsing options: " + errorMsg);

		constraintErrors = errorMsg;
	}

	//An empty selection stays empty, as the R wrapper's default (""): the form would otherwise give the filter id of
	//whatever dataset it bound to, which depends on what happens to be loaded.
	for (const Json::Value & key : emptySelections)
		if (parsedOptions.isMember(key.asString()))
			parsedOptions[key.asString()] = "";

	//Establish the request context before any encoding happens: provideAndUpdateDataSet() points the
	//process-global ColumnEncoder at the loaded dataset. Without it encodeColumnNamesinOptions() below
	//falls back to the empty default encoder, the options keep their original column names, and the
	//analysis then gets a dataset whose columns *are* encoded - so it finds no data at all.
	if (gl_dataBridge)
		gl_dataBridge->provideAndUpdateDataSet();

	gl_dataBridge->extraEncodings()->setCurrentNamesFromOptionsMeta(parsedOptions);
	gl_dataBridge->updateOptionsAccordingToMeta(parsedOptions);

	Json::Value status = statusBase(statusName);

	const bool multiDataSetAware = form->analysisObj() && form->analysisObj()->multiDataSetAware();

	//Without a run, a multi-dataset aware form gets no dataset slices queued (its selections may be empty anyway)
	if (multiDataSetAware && forRun)
	{
		//Multi-dataset aware run: exactly what Engine::runAnalysis does, through the shared
		//DataBridge preparation. The selection options arrived as filter ids (translated from
		//dataset names above); binding the FilterSelect dropdowns switched each form to its own
		//filter before the lists bound ('depends'), so the .meta stamped per form, the options
		//encode per dataset and the slice queue feeds the R-side reads. Syntax datasets have no
		//user filters; a name resolved to the dataset's default filter. The primary is the first
		//loaded dataset (in the generated wrapper this is the documented
		//no-selection-surface fallback, `datasets[[1L]]`).
		const int primaryId = DataSetProvider::getProvider(gl_initializedDbInMemory, false)->firstLoadedDataSetId();
		const DataBridge::MultiDataSetRunPlan plan = gl_dataBridge->prepareMultiDataSetRun(parsedOptions, primaryId, "", analysisNameStr);

		rbridge_setWantedCols(plan.primaryCols);
		status["multiDataSetJson"] = plan.multiDataSetJson;
	}
	else if (!multiDataSetAware)
	{
		ColumnEncoder::colsPlusTypes analysisColsTypes = ColumnEncoder::encodeColumnNamesinOptions(parsedOptions, preloadData);
		rbridge_setWantedCols(analysisColsTypes);
	}

	// R never sees provenance - strip the transient `.filterIds` sidecar that
	//prepareMultiDataSetRun consumed above (and the classic path left alone) from what goes back
	//into the syntax-bridge caller, exactly like Engine::runAnalysis does before
	//rbridge_runModuleCall.
	DataBridge::stripTransientProvenanceForR(parsedOptions);

	//What the upgrade had to say, per option ("" is the analysis as a whole)
	for (const auto & [optionName, optionMsgs] : upgradeMsgs)
		for (const std::string & msg : optionMsgs)
			if (!msg.empty())
				status["upgradeMsgs"][optionName].append(msg);

	if (!constraintErrors.empty())
		status["constraintErrors"] = constraintErrors;

	status["ok"] = true;
	status["options"] = parsedOptions;
	return statusResult(status);
}

const char* STDCALL syntaxBridgeLoadQmlAndParseOptionsStatus(const char* moduleName, const char* analysisName, const char* qmlFile, const char* options, const char* version, bool preloadData)
{
	return loadQmlAndParseOptionsStatus("syntaxBridgeLoadQmlAndParseOptions", moduleName, analysisName, qmlFile, options, version, preloadData, true);
}

const char* STDCALL syntaxBridgeLoadQmlAndParseFormOptionsStatus(const char* moduleName, const char* analysisName, const char* qmlFile, const char* options, const char* version, bool preloadData)
{
	return loadQmlAndParseOptionsStatus("syntaxBridgeLoadQmlAndParseFormOptions", moduleName, analysisName, qmlFile, options, version, preloadData, false);
}

const char* STDCALL syntaxBridgeGenerateAnalysisSyntaxStatus(const char* moduleName, const char* analysisName, const char* qmlFile, const char* options, const char* version, bool preloadData)
{
	const char * statusName = "syntaxBridgeGenerateAnalysisSyntax";

	//The options are bound to the form as for its defaults: no run follows, and an empty dataset selection may stay empty
	Json::Value status;
	Json::Reader reader;
	if (!reader.parse(loadQmlAndParseOptionsStatus(statusName, moduleName, analysisName, qmlFile, options, version, preloadData, false), status))
		return statusError(statusBase(statusName), "Could not read the status of parsing the options");

	if (!status["ok"].asBool())
		return statusResult(status);

	AnalysisForm * form = getQmlForm(tq(qmlFile)); // the form that just bound the options (cached per qml file)
	if (!form || !form->rSyntax())
		return statusError(statusBase(statusName), std::string("Cannot create QML Form ") + qmlFile);

	status["syntax"] = fq(form->rSyntax()->generateSyntax(false));

	//The parsed options are prepared for a run (encoded column names): not what the syntax is about
	status.removeMember("options");
	status.removeMember("multiDataSetJson");

	return statusResult(status);
}

const char* STDCALL syntaxBridgeAnalysisOptionsFromJaspFile(const char * filePath, int analysisNr)
{
	configureLogging();

	static std::string result;
	result = "";

	Json::Value status = analysisOptionsStatus(filePath, analysisNr);
	if (!status["ok"].asBool())
		return result.c_str();

	result = status["options"].toStyledString();
	return result.c_str();
}

const char* STDCALL syntaxBridgeAnalysisOptionsFromJaspFileStatus(const char * filePath, int analysisNr)
{
	configureLogging();

	Json::Value status = analysisOptionsStatus(filePath, analysisNr);
	return statusResult(status);
}

const char* STDCALL syntaxBridgeFlattenedAnalysisOptionsFromJaspFileStatus(const char * filePath, int analysisNr)
{
	configureLogging();

	Json::Value status = analysisOptionsStatus(filePath, analysisNr, true);
	return statusResult(status);
}


const char* STDCALL syntaxBridgeGenerateModuleWrappers(const char* modulePath)
{
	if (!init())
		return "Error during initialization";

	static std::string result;

	QString modulePathQ = tq(modulePath);

	ModuleInfo description = parseDescription(modulePathQ);

	for (const AnalysisInfo & analysis : description.analyses)
	{
		Log::log() << "Analysis " << analysis.analysisName << " with qml file " << analysis.qmlFileName << std::endl;
		if (!generateWrapper(modulePathQ, analysis.analysisName, analysis.qmlFileName, analysis.analysisTitle, analysis.preloadData))
		{
			result = "Error when generating wrapper of " + fq(analysis.analysisName);
			return result.c_str();
		}
	}

	return "Wrappers generated";
}


const char* STDCALL syntaxBridgeGenerateAnalysisWrapper(const char* modulePath, const char* analysisName)
{
	if (!init())
		return "Error during initialization";

	static std::string result;

	gl_qmlEngine->clearComponentCache();

	Modules::DynamicModule * module = new Modules::DynamicModule(gl_application, gl_qmlEngine->rootContext(), modulePath, false);
	module->initialize(gl_qmlEngine->rootContext());

	std::string analysisNameStr = analysisName,
				modulePathStr	= modulePath;

	for (Modules::AnalysisEntry * analysisEntry : module->menu())
	{
		if (analysisEntry->isAnalysis() && analysisEntry->function() == analysisNameStr)
		{
			if (!generateWrapper(tq(modulePathStr), tq(analysisNameStr), tq(analysisEntry->qml()), tq(analysisEntry->title()), analysisEntry->preloadData()))
			{
				result = "Error when generating wrapper of " + analysisNameStr;
				return result.c_str();
			}

			result = "Wrapper generated for analysis " + analysisNameStr;
			return result.c_str();

		}
	}

	result = "Cannot find analysis " + analysisNameStr + " in module path " + modulePathStr;

	return result.c_str();
}

const char* STDCALL syntaxBridgeParseDescription(const char* modulePath)
{
	if (!init())
	{
		Log::log() << "Error during initialization" << std::endl;
		return "";
	}

	ModuleInfo description = parseDescription(tq(modulePath));

	Json::Value jsonDescription(Json::objectValue);

	jsonDescription["name"]				= fq(description.name);
	jsonDescription["title"]			= fq(description.title);
	jsonDescription["author"]			= fq(description.author);
	jsonDescription["website"]			= fq(description.website);
	jsonDescription["license"]			= fq(description.license);
	jsonDescription["maintainer"]		= fq(description.maintainer);
	jsonDescription["description"]		= fq(description.description);
	jsonDescription["requiresData"]		= description.requiresData;
	jsonDescription["hasWrappers"]		= description.hasWrappers;
	jsonDescription["isCommon"]			= description.isCommon;
	jsonDescription["version"]			= description.version.asString();

	Json::Value	analyses(Json::arrayValue);

	for (const AnalysisInfo & analysis : description.analyses)
	{
		Json::Value jsonAnalysis(Json::objectValue);
		jsonAnalysis["name"]		= fq(analysis.analysisName);
		jsonAnalysis["qml"]			= fq(analysis.qmlFileName);
		jsonAnalysis["title"]		= fq(analysis.analysisTitle);
		jsonAnalysis["preloadData"]	= analysis.preloadData;
		jsonAnalysis["hasWrapper"]	= analysis.hasWrapper;

		analyses.append(jsonAnalysis);
	}

	jsonDescription["analyses"]		= analyses;

	static std::string result;
	result = jsonDescription.toStyledString();

	return result.c_str();
}

const char*	STDCALL syntaxBridgeGetVariableNames()
{
	DataSetProvider* provider = DataSetProvider::getProvider(false, false);
	if (!provider)
		return "";

	static std::string result;

	QStringList names = provider->provideInfo(varInfoType::VariableNames).toStringList();
	Json::Value jsonNames(Json::arrayValue);

	for (const QString & name : names)
		jsonNames.append(fq(name));

	result = jsonNames.toStyledString();

	return result.c_str();
}

void STDCALL syntaxBridgeSetVerbose(bool verbose)
{
	gl_verbose = verbose;
	if (gl_loggingInitialized)
		configureBridgeLogging(verbose);
}

const char* STDCALL syntaxBridgeColumnEncoderContext()
{
	static std::string result;

	result = columnEncoderContextJson().toStyledString();
	return result.c_str();
}

const char* STDCALL syntaxBridgeDecodeColumnText(const char* valuesJson, const char* encoderContextJson)
{
	static std::string result;

	try
	{
		result = decodeColumnJson(valuesJson, encoderContextJson, requireExtraColumnEncoder()).toStyledString();
		return result.c_str();
	}
	catch(const std::exception & exception)
	{
		return statusError(statusBase("syntaxBridgeDecodeColumnText"), exception.what());
	}
	catch(...)
	{
		return statusError(statusBase("syntaxBridgeDecodeColumnText"), "Unknown error while decoding column text.");
	}
}

// Decode a WHOLE json payload (an analysis' results json, say) with the ONE process-global strict
// decode table: a block per live filter of every dataset in the
// bridge workspace, plus the extras and fallback blocks. The old per-encoder sweep (each DataSet's
// own encoder, then the extra-options encoder, then the process-global one) collapsed into this
// single static entry - every encoder only ever replaced the exact tokens it minted, so the sweep
// is order-independent and the table is exactly its union. Aware and non-aware payloads are not
// different here. Payloads that are not valid json are handed back unchanged; the success envelope
// is { ok: true, text: <decoded json> }.
const char* STDCALL syntaxBridgeDecodeJsonText(const char* json)
{
	if (!json || json[0] == '\0')
		return statusError(statusBase("syntaxBridgeDecodeJsonText"), "Cannot decode an empty payload.");

	Json::Value payload;
	Json::Reader reader;
	if (!reader.parse(json, payload))
	{
		Json::Value status = statusBase("syntaxBridgeDecodeJsonText");   // not json at all:
		status["ok"]   = true;                                           // nothing to decode,
		status["text"] = json;                                           // pass the text through
		return statusResult(status);
	}

	try
	{
		//Single choke point, the same context-free global-table sweep the engine's sendString uses
		//but plain (not HTML): every live filter of every dataset + extras + fallback in one walk.
		ColumnEncoder::decodeJson(payload);

		Json::StreamWriterBuilder writer;
		writer["indentation"] = "";

		Json::Value status = statusBase("syntaxBridgeDecodeJsonText");
		status["ok"]   = true;
		status["text"] = Json::writeString(writer, payload);
		return statusResult(status);
	}
	catch(const std::exception & exception)
	{
		return statusError(statusBase("syntaxBridgeDecodeJsonText"), exception.what());
	}
	catch(...)
	{
		return statusError(statusBase("syntaxBridgeDecodeJsonText"), "Unknown error while decoding json text.");
	}
}

} // extern "C"


void blockSignalsRecursive(QObject* item)
{
	for (QObject* obj : item->children())
		blockSignalsRecursive(obj);
	item->blockSignals(true);
}

void deleteQuickItem(QQuickItem* item)
{
	blockSignalsRecursive(item);
	item->setParent(nullptr);
	item->setParentItem(nullptr);
	item->deleteLater();
}

void sendMessage(const char * msg)
{
	if (gl_verbose)
		Log::log() << "Send Message: " << msg << std::endl;
}

bool init(bool dbInMemory)
{
	configureBridgeLogging(gl_verbose);

	if (gl_initialized) return true;
	gl_initialized = true;
	gl_initializedDbInMemory = dbInMemory;

	if (gl_verbose)
	{
		QString qt_install_dir = qgetenv("QT_DIR");
#ifdef QT_DIR
		if (qt_install_dir.isEmpty())
			qt_install_dir = STRINGIZE(QT_DIR);
#endif
		Log::log() << "QT_DIR found in environment: " + fq(qt_install_dir) << std::endl;

		QString rHome = qgetenv("R_HOME");
		Log::log() << "R_HOME: " << fq(rHome) << std::endl;
	}

	//const char*	platformArg = "-platform";
	//const char*	platformOpt = "minimal"; //"cocoa";

	gl_applicationArgvStorage = {"JASP"}; //{qmlR, platformArg, platformOpt};
	gl_applicationArgv.clear();
	for (std::string & argument : gl_applicationArgvStorage)
		gl_applicationArgv.push_back(argument.data());
	gl_applicationArgv.push_back(nullptr);
	gl_applicationArgc = static_cast<int>(gl_applicationArgvStorage.size());

	qputenv("QT_QPA_PLATFORM", "minimal");

	// A module with a broken Upgrades.qml is reported with a warning, and there are no widgets here to show it with
	MessageForwarder::sendWarningsToLog();

	// Qt's incremental QML garbage collector (Qt 6.10, 6.11) can lose an identifier that QQmlContext::setContextProperty
	// adds while a collection is half done (IdentifierHash::add has no write barrier): the "isDynamic" context property of
	// the rows of a ComponentsList (RowControls) then reads as unset, so their controls register as form controls and every
	// next row gets "2 controls have the same name". The bridge has no event loop, so a collection stays half done across
	// the creation of forms (it happened at the 2nd parse of jaspSurvival's Parametric Survival form).
	// A non-incremental collection (time limit 0) never leaves a collection half done. Desktop's engine has installQmlGcRescan.
	if (!qEnvironmentVariableIsSet("QV4_GC_TIMELIMIT"))
		qputenv("QV4_GC_TIMELIMIT", "0");

	gl_application = new QGuiApplication(gl_applicationArgc, gl_applicationArgv.data());
	gl_qmlEngine = new QQmlEngine();

	Dirs::setLocalAppdataDir(AppDirs::appData(false).toStdString());
	TempFiles::init(ProcessInfo::currentPID());
	DataSetProvider::getProvider(dbInMemory, false, gl_application); // Create the DataSetProvider in case the loadDataSet was not already called

	QmlUtils::setupQMLEngine(gl_qmlEngine);
	QmlUtils::registerQmlModuleTypes();

	createDataBridge(dbInMemory);

	rbridge_init(gl_dataBridge, sendMessage, [](){ return false; }, gl_param_resultFont.c_str(), false);
	gl_rBridgeInitialized = true;

	return true;
}

void ensureRBridgeInitialized()
{
	if (gl_rBridgeInitialized)
		return;

	rbridge_init(gl_dataBridge, sendMessage, [](){ return false; }, gl_param_resultFont.c_str(), false);
	gl_rBridgeInitialized = true;
}

void ensureJaspBaseInitialized()
{
	if (gl_jaspBaseInitialized)
		return;

	// Option parsing and dataset replay do not need jaspBase. Load it only for
	// the less common path where QML explicitly asks to evaluate R code.
	ensureRBridgeInitialized();
	jaspRCPP_init_jaspBase();
	gl_jaspBaseInitialized = true;
}

void sendRScriptHandler(AnalysisForm* form, QString script, QString controlName, bool whiteListedVersion)
{
	if (gl_verbose)
		Log::log() << "R Script " << fq(script) << " sent by " << controlName << std::endl;

	ensureJaspBaseInitialized();

	bool hasError = false;
	std::string result = rbridge_evalRCodeWhiteListed(fq(script).c_str(), whiteListedVersion);

	if (result == "")
	{
		hasError = true;
		result = jaspRCPP_getLastErrorMsg();
	}

	if (gl_verbose)
		Log::log() << "R Script result " << (hasError ? "has error" : "") << ": " << result << std::endl;

	form->runScriptRequestDone(tq(result), controlName, hasError);
}

//The form is cached per qml file, and it keeps the values bound to it. With fresh, a new form is created, as the desktop
//does for a new analysis or a reset: the options it is given then get their values on top of the defaults of the form,
//not on top of whatever a previous request bound to it (a wrapper passes only the arguments of its call).
AnalysisForm* getQmlForm(const QString& qmlFileStr, bool fresh)
{
	AnalysisForm* qmlForm = nullptr;

	QFileInfo	qmlFileInfo(qmlFileStr);
	if (!qmlFileInfo.exists())
	{
		Log::log() << "File not found: " << fq(qmlFileStr) << std::endl;
		return nullptr;
	}

	if (fresh && gl_qmlFormMap.contains(qmlFileStr))
	{
		deleteQuickItem(gl_qmlFormMap.take(qmlFileStr).second);
		QCoreApplication::sendPostedEvents(nullptr, QEvent::DeferredDelete); // There is no event loop to run the deleteLater
	}

	if (gl_qmlFormMap.contains(qmlFileStr) && gl_qmlFormMap[qmlFileStr].first == qmlFileInfo.lastModified())
		qmlForm = gl_qmlFormMap[qmlFileStr].second;
	else
	{
		QUrl urlFile = QUrl::fromLocalFile(qmlFileInfo.absoluteFilePath());

		QQmlIncubator localIncubator(QQmlIncubator::Synchronous);
		QQmlComponent qmlComp( gl_qmlEngine, urlFile, QQmlComponent::PreferSynchronous);
		QQmlContext* context = gl_qmlEngine->rootContext();

		qmlComp.create(localIncubator, context);

		switch (localIncubator.status())
		{
		case QQmlIncubator::Null:
		case QQmlIncubator::Loading:
		{
			Log::log() << "Could not load QML component!" << std::endl;
			// Try it with QQmlComponent::create: this gives a better error
			qmlForm = qobject_cast<AnalysisForm*>(qmlComp.create(context));
			if (qmlForm)
				Log::log() << "Form could be loaded via QQmlComponent::create instead of QQmlIncubator::created. Quite weird!" << std::endl;
			else
			{
				for(const auto & error : qmlComp.errors())
					Log::log() << "Error when creating component at " << fq(QString::number(error.line())) << "," << fq(QString::number(error.column())) << " in file " << error.url().toString() << ": " << fq(error.description()) << std::endl;

				return nullptr;
			}
		}
		case QQmlIncubator::Error:
			Log::log() << "Error when creating component!" << std::endl;
			for(const auto & error : localIncubator.errors())
				Log::log() << "Error when creating component at " << fq(QString::number(error.line())) << "," << fq(QString::number(error.column())) << " in file " << error.url().toString() << ": " << fq(error.description()) << std::endl;
			return nullptr;
		case QQmlIncubator::Ready:
		{
			Log::log() << "QML form created" << std::endl;
			qmlForm = qobject_cast<AnalysisForm*>(localIncubator.object());
			if (!qmlForm)
			{
				Log::log() << "Object created is not an AnalysisForm object!!" << std::endl;
				return nullptr;
			}

			break;
		}
		}


		AnalysisBase* analysis = qmlForm->analysisObj();
		if (!analysis)
		{
			analysis = new AnalysisBase(qmlForm); // Make dummy analysis
			qmlForm->setAnalysis(analysis);
		}

		QObject::connect(analysis,	&AnalysisBase::sendRScriptSignal,	[qmlForm](QString script, QString controlName, bool whiteListedVersion, QString module) { sendRScriptHandler(qmlForm, script, controlName, whiteListedVersion); });

		if (gl_qmlFormMap.contains(qmlFileStr))
			deleteQuickItem(gl_qmlFormMap[qmlFileStr].second); // delete old version of the form
		gl_qmlFormMap[qmlFileStr] = std::make_pair(qmlFileInfo.lastModified(), qmlForm);

		gl_application->processEvents();

	}

	return qmlForm;
}


bool generateWrapper(const QString& modulePath, const QString& analysisName, const QString& qmlFileName, const QString& analysisTitle, bool preloadData)
{
	if (analysisName.endsWith("Internal"))
	{
		//...Internal is the analysis entry point of a wrapped analysis (and may be pointed at directly
		//by unwrapped ones); generating a wrapper named after it would shadow the analysis body itself.
		Log::log() << "generateWrapper: refusing to generate a wrapper for '" << fq(analysisName) << "'" << std::endl;
		return true;
	}

	QString qmlFilePath = modulePath + "/inst/qml/" + qmlFileName;

	AnalysisForm* form = getQmlForm(qmlFilePath, true); // fresh: the defaults of the wrapper are those of the form, not values bound by a previous request
	if (!form)
	{
		Log::log() << "Cannot create the QML form " << qmlFilePath << std::endl;
		return false;
	}

	//MultiDataSetAwareness is decided by the loaded form, nowhere else: a control that registers a
	//dataset selection (HostFilterSelection, through dataSetSelectionOption) flipped the dummy
	//analysis' flag while the form was set up in getQmlForm. So the wrapper style (datasets vs
	//data parameter) follows the form too - no Description.qml declaration is involved.
	const bool multiDataSetAware = form->analysisObj() && form->analysisObj()->multiDataSetAware();

	//An aware analysis always preloads: its datasets ride the same engine read/queue machinery.
	const bool effectivePreloadData = preloadData || multiDataSetAware;

	QString returnedValue = form->generateWrapper(QDir(modulePath).dirName(), analysisName, qmlFileName, analysisTitle, effectivePreloadData, multiDataSetAware);

	QFile file(modulePath + "/R/" + analysisName + "Wrapper.R");
	file.resize(0); // Empty the file
	if (file.open(QIODevice::ReadWrite)) {
		QTextStream stream(&file);
		stream << returnedValue;
	}

	return true;
}

ModuleInfo parseDescription(const QString & modulePath)
{
	QDir moduleDir(modulePath);

	if (!moduleDir.exists())
	{
		Log::log() << "Module path not found: " + modulePath << std::endl;
		return ModuleInfo();
	}

	Modules::DynamicModule * module = new Modules::DynamicModule(gl_application, gl_qmlEngine->rootContext(), modulePath, false);
	module->initialize(gl_qmlEngine->rootContext());

	ModuleInfo moduleInfo(module->nameQ(), module->titleQ(), module->author(), module->website().toString(), module->license(), module->maintainer(), module->description(),
						  module->requiresData(), module->isCommon(), module->hasWrappers(), module->version());

	for (Modules::AnalysisEntry * analysisEntry : module->menu())
	{
		if (analysisEntry->isAnalysis())
			moduleInfo.analyses.push_back(AnalysisInfo(tq(analysisEntry->function()), tq(analysisEntry->qml()), tq(analysisEntry->title()), analysisEntry->preloadData(), analysisEntry->hasWrapper()));
	}

	return moduleInfo;
}






