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
#include <QDir>
#include <algorithm>

#include <QFile>
#include <QUrl>
#include <QShortcut>
#include <QDesktopServices>
#include <QQmlContext>
#include <QQuickItem>
#include <QQuickStyle>
#include <QQuickWindow>
#include <QtWebEngineQuick/qtwebenginequickglobal.h>
#include <QtWebEngineQuick/qquickwebengineprofile.h>
#include <QtWebEngineQuick/qquickwebenginedownloadrequest.h>
#include <QAction>
#include <QMenuBar>
#include <exception>
#include <iostream>

#include "log.h"
#include "widgets/filemenu/datalibraryfilesystem.h"
#include "timers.h"
#include "appinfo.h"
#include "tempfiles.h"
#include "processinfo.h"
#include "mainwindow.h"
#include <QTextDocumentFragment>
#include <QTextDocument>

#include "gui/preferencesmodel.h"
#include "data/exporters/jaspexporter.h"
#include "data/importers/database/clickhousesqldriver.h"
#include "utilities/application.h"
#include "gui/jaspversionchecker.h"
#include "ALTNavigation/altnavcontrol.h"
#include "utilities/messageforwarder.h"

#include "modules/installedmodules.h"
#include "modules/dynamicmodules.h"
#include "utilities/reporter.h"
#include "modules/menumodel.h"

#include "qquick/datasetview.h"
#include "qquick/rcommander.h"
#include "qquick/scriptconstructorview.h"
#include "recipeparamsmodel.h"

#include "resultstesting/compareresults.h"

#include "qutils.h"
#include "utilities/appdirs.h"
#include <QMessageBox>
#include "utilities/settings.h"
#include "utilities/qmlutils.h"
#include "utilities/qmlgcrescan.h"
#include "utilities/reporter.h"
#include "utilities/allhelp.h"

#include "widgets/filemenu/filemenu.h"
#include "rsyntax/formulabase.h"
#include "utilities/desktopcommunicator.h"

#include "rpc/jasprpcdispatcher.h"
#include "rpc/jasprpcserver.h"
#include "ai/agentstatetracker.h"
#include "autostatreport/autostatreportmanager.h"

#include "communitydefs.h"

using namespace std;
using namespace Modules;

MainWindow * MainWindow::_singleton	= nullptr;

//MainWindow-level tests (JASPTest) only exercise the data/sync chain, for which neither the QML
//user interface nor the R engines (and thus no analyses) are needed - and both add a small fleet
//of flaky threads to the test process. The environment variable also keeps loadQML's full QML
//engine from starting up. Note this is about running without any backend (R/engine), not about
//being headless: the tests still run under a display via xvfb.
static bool backendlessTestMode()
{
	return !qEnvironmentVariableIsEmpty("JASP_TEST_BACKENDLESS");
}

//Test mode that loads the full QML user interface (so the real DataSetView and the rest of the UI
//exist and can be queried/driven by tests) but never starts the R engines: data editing does not
//need them, and everything that does depend on engines (analysis re-runs, filter re-runs, computed
//columns) simply stays inert in such a test.
static bool noEngineTestMode()
{
	return !qEnvironmentVariableIsEmpty("JASP_TEST_NOENGINE");
}

MainWindow::MainWindow(Application * application, bool batchRun) : QObject(application), _application(application), _batchRunning(batchRun)
{
	std::cout << "MainWindow constructor started" << std::endl;
	connect(this, &MainWindow::exitSignal, this, &QApplication::exit, Qt::QueuedConnection);

	assert(!_singleton);
	_singleton = this;
	JASPTIMER_START(MainWindowConstructor);

	
	QQuickStyle::setStyle("JASP.Style");
	QQuickStyle::setFallbackStyle("Basic");
	QQuickWindow::setTextRenderType(Settings::value(Settings::GUI_USE_QT_TEXTRENDER).toBool() ?
										QQuickWindow::QtTextRendering : QQuickWindow::NativeTextRendering);

	TempFiles::init(ProcessInfo::currentPID()); // needed here so that the LRNAM can be passed the session directory

	ClickHouseSqlDriver::registerDriver(); //Before any database connection (import or a synched jasp-file) is made

	makeAppleMenu(); //Doesnt do anything outside of magical apple land
	
	std::cout << "Going to construct the necessary models for JASP to function." << std::endl;

	//The order of these constructors is deliberate (up to some extent anyway). If you change the order you might find that stuff explodes randomly (although most likely during startup)
	_rpcDispatcher 		= new JaspRpcDispatcher();
	_rpcServer 			= new JaspRpcServer(*_rpcDispatcher, this,
		PreferencesModel::prefs()->rpcServerIp(),
		PreferencesModel::prefs()->rpcServerPort());
	_qml					= new QQmlApplicationEngine(this);
	installQmlGcRescan(_qml); //Qt's incremental GC frees live QML objects otherwise, see qmlgcrescan.h
	_languageModel			= new LanguageModel(application, _qml, this);
	_loader					= new AsyncLoader(nullptr);
	_preferences			= new PreferencesModel(this);
	_aiConfigModel			= new AIConfigModel(this);
	_package				= new DataSetPackage(this);
	_dynamicModules			= new DynamicModules(this);
	_upgrader				= new Upgrader(this);
	_analyses				= new Analyses();
	_engineSync				= new EngineSync(this);
	_datasetTableModel		= new DataSetTableModel(this);
	_columnModel			= new ColumnModel();

	initLog(); //initLog needs _preferences and _engineSync!

	Log::log() << "JASP " << AppInfo::version.asString() << " from commit " << AppInfo::gitCommit << " and branch " << AppInfo::gitBranch << " is continuing initialization." << std::endl;

	_aiBridge				= new AiBridge(this);

		_resultsJsInterface		= new ResultsJsInterface();
	_odm					= new OnlineDataManager(this);
	_columnsModel			= new ColumnsModel(_datasetTableModel);			// We do not want filtered-out columns/levels to be selectable in other guis, see: https://github.com/jasp-stats/INTERNAL-jasp/issues/2322
	_workspaceModel			= new WorkspaceModel(this);
	_filterModel			= new FilterModel(this);
	_ribbonModel			= new RibbonModel();
	_ribbonModelFiltered	= new RibbonModelFiltered(this, _ribbonModel);
	_ribbonModelUncommon	= new RibbonModelUncommon(this, _ribbonModel);
	_fileMenu				= new FileMenu(this);
	_helpModel				= new HelpModel(this);
	_allHelp				= new AllHelp(this);
	_aboutModel				= new AboutModel(this);
	_encryptionModel		= new EncryptionSettingsModel(this);
	_resultMenuModel		= new ResultMenuModel(this);
	_plotEditorModel		= new PlotEditorModel();
	_columnTypesModel		= new ColumnTypesModel(this);
	_jaspConfiguration		= JASPConfiguration::getInstance(this);
	_moduleLibrary			= new ModuleLibrary();
	_csvPreviewModel		= new CsvPreviewModel(this);

#ifdef WIN32
	_windowsWorkaroundCPs	= new CodePagesWindows(this);
#endif

	_msgForwarder = new MessageForwarder(this);

	startOnlineDataManager();

	makeConnections();

	qmlRegisterUncreatableType<MessageForwarder>				("JASP",			1, 0, "MessageForwarder",	"You can't touch this"				);

	qmlRegisterType<DataSetView>								("JASP",			1, 0, "DataSetView"						);
	qmlRegisterType<JaspTheme>									("JASP",			1, 0, "JaspTheme"						);
	qmlRegisterType<RCommander>									("JASP",			1, 0, "RCommander"						);
	qmlRegisterType<ResultsJsInterface>							("JASP",			1, 0, "ResultsJsInterface"				);
	qmlRegisterType<ColumnModel>								("JASP",			1, 0, "ColumnModel"						);
	qmlRegisterType<ScriptConstructorView>						("JASP",			1, 0, "ScriptConstructor"				);
	qmlRegisterUncreatableMetaObject(ScriptConstructorEnums::staticMetaObject, "JASP", 1, 0, "ScriptConstructorMode", "enums only");
	//The recipe params models: created and owned by Workspace, QML only binds to them.
	qmlRegisterUncreatableType<RecipeColumnEntries>				("JASP",			1, 0, "RecipeColumnEntries",	"Created by Workspace"	);
	qmlRegisterUncreatableType<LongToWideParams>				("JASP",			1, 0, "LongToWideParams",		"Created by Workspace"	);
	qmlRegisterUncreatableType<WideToLongParams>				("JASP",			1, 0, "WideToLongParams",		"Created by Workspace"	);
	qmlRegisterUncreatableType<MeasureGroup>					("JASP",			1, 0, "MeasureGroup",			"Created by WideToLongParams"	);
	qmlRegisterUncreatableType<MergeParams>						("JASP",			1, 0, "MergeParams",			"Created by Workspace"	);
	qmlRegisterUncreatableType<MergeInput>						("JASP",			1, 0, "MergeInput",				"Created by MergeParams"	);
	qmlRegisterUncreatableType<PlotEditor::AxisModel>			("JASP.PlotEditor",	1, 0, "AxisModel",					"Can't make it");
	qmlRegisterUncreatableType<PlotEditor::PlotEditorModel>		("JASP.PlotEditor",	1, 0, "PlotEditorModel",			"Can't make it");

	ALTNavControl::ctrl()->enableAlTNavigation(_preferences->ALTNavModeActive());
	QmlUtils::setGlobalPropertiesInQMLContext(_qml->rootContext());
	QmlUtils::registerQmlModuleTypes();

	QTimer::singleShot(0, this, [&]() { if(!backendlessTestMode()) loadQML(); });

	_languageModel->setApplicationEngine(_qml);

	if(!backendlessTestMode() && !noEngineTestMode())
		_engineSync->start();
	
	checkForUpdates();

	QTimer::singleShot(0, this, [&]() { _jaspConfiguration->processConfiguration();  });
	
	_progressBarTimer = new QTimer(this);
	_progressBarTimer->setSingleShot(true);
	
	connect(_progressBarTimer, &QTimer::timeout, this, [this](){ _setProgressBarVisible(false); });
	
	_languageModel->setDefaultLocaleFromCurrent(); //Make sure (Q)ColumnUtils knows whats up

	Log::log() << "JASP Desktop started and Engines initalized." << std::endl;

	// Ensure the agent state tracker is initialized (also done by AiBridge,
	// but this covers the case where the AI feature is not yet active).
	AgentStateTracker::init();

	// Initialize the Autostat Report manager (deterministic R-script reports).
	AutostatReportManager::init(this);

	registerRpcHandlers();

	// Read the preference back instead of trusting the signal's value: forced.json can refuse the change.
	auto applyRpcAllowBrowsers = [this]() { _rpcServer->setAllowBrowsers(PreferencesModel::prefs()->rpcServerAllowBrowsers()); };
	applyRpcAllowBrowsers();
	connect(_preferences, &PreferencesModel::rpcServerAllowBrowsersChanged, this, applyRpcAllowBrowsers);

	if (PreferencesModel::prefs()->rpcServerEnabled() && !_rpcServer->start())
		Log::log() << "JASP-RPC server failed to start." << std::endl;

	//The toggle must do what it promises at runtime: switching OFF stops the listener
	//(a user disabling remote control for security reasons does not get "still listening
	//until restart"), switching ON starts it without a restart. Host/port changes still
	//need a restart (the listener rebinds only here).
	auto applyRpcEnabled = [this]()
	{
		const bool enabled = PreferencesModel::prefs()->rpcServerEnabled();
		const bool listening = _rpcServer->isListening();

		if(enabled && !listening)
		{
			if(!_rpcServer->start())
				Log::log() << "JASP-RPC server failed to start on enable." << std::endl;
		}
		else if(!enabled && listening)
			_rpcServer->stop();
	};
	applyRpcEnabled();
	connect(_preferences, &PreferencesModel::rpcServerEnabledChanged, this, applyRpcEnabled);
	

	JASPTIMER_FINISH(MainWindowConstructor);
}


void MainWindow::checkForUpdates()
{
	if(_batchRunning || resultXmlCompare::compareResults::theOne()->testMode() || QCoreApplication::applicationName() == "JASPTest")
		return;
	
	if(PreferencesModel::prefs()->checkUpdatesAskUser())
	{
		bool answer = MessageForwarder::showYesNo(
					tr("Check for updates"), 
					tr(R"MultiLine(Should JASP check for updates at our server and let you know if there is a new version?

JASP doesn't share any of your data when it gets updates, not even which version of JASP you are using.
It does share your IP-address with our server but that is required for internet to function.

This setting can always be changed in the Interface Preferences.)MultiLine"), 
					tr("Yes"), 
					tr("No"));
		
		PreferencesModel::prefs()->setCheckUpdatesAskUser(false);
		PreferencesModel::prefs()->setCheckUpdates(answer);
	}
	
	if(PreferencesModel::prefs()->checkUpdates() && JASPVersionChecker::timeForDailyCheck())
	{
		JASPVersionChecker * jaspVersionChecker = new JASPVersionChecker(this);
		
		connect(jaspVersionChecker, &JASPVersionChecker::showDownloadButton, this, &MainWindow::setDownloadNewJASPUrl);
	}
}

MainWindow::~MainWindow()
{
	MessageForwarder::setWarningHandler({});
	Log::log() << "MainWindow::~MainWindow()" << std::endl;

	delete _aiBridge;
	_aiBridge = nullptr;
	delete _rpcServer;
	_rpcServer = nullptr;
	delete _rpcDispatcher;
	_rpcDispatcher = nullptr;

	_engineSync->killProcessTimer();

	try
	{
		_analyses->destroyAllForms();
	}
	catch(...) {}

	//Delete it, don't just destroy the forms: the leaked object would leave
	//Analyses::analyses() dangling for any late cleanup that touches it. ~Analyses only
	//nulls the static, so this is safe (the house pattern: DataSetPackage and ColumnsModel
	//do the same in their dtors).
	delete _analyses;
	_analyses = nullptr;

	_singleton = nullptr;

	try
	{
		//Clean up all QML to get rid of warnings and hopefully fix https://github.com/jasp-stats/jasp-issues/issues/667
		//Going backwards to make sure the theme isnt deleted before everything that depends on it
		for(int i=_qml->rootObjects().size() - 1; i >= 0; i--)
			delete _qml->rootObjects().at(i);

		delete _qml;

	}
	catch(...)	{}

	try
	{
		_odm->clearAuthenticationOnExit(OnlineDataManager::OSF);

		delete _resultsJsInterface;
	}
	catch(...)	{}

	//The database interface must outlive the QObjects destroyed below (DataSetPackage and its
	//DataSets still write to it while they go away). Closing it earlier made any later database
	//access lazily recreate the interface against a session database that is already gone.
	//_package is deleted explicitly so it cannot outlive the interface via ~QObject.
	delete _package;

	try
	{
		DatabaseInterface::closeInterfaces();
	}
	catch(...) {}
	// Only logs when PROFILE_JASP is defined (JASP_TIMER_USED=ON).
	JASPTIMER_PRINTALL();
}

QString MainWindow::windowTitle() const
{
	return _package->windowTitle();
}

QString MainWindow::currentFileUserReadable() const
{
	QString name	= '"' + QFileInfo(_package->currentFile()).fileName() + '"',
			folder	= _package->folder();
	
	if(DataLibraryFileSystem::isExample(folder))
		folder = "";

	
	if(folder != "")
		return tq("%1 in %2").arg(name).arg('"'+folder+'"');
	else
		return name;
}

const QStringList & MainWindow::commThankYou() const
{
	static QStringList thankYou = [](){
		QStringList thankThese = Coop::goldTier();
		for(const QString & silver : Coop::silverTier())
			thankThese.append(silver);
		return thankThese;
	}();
	
	return thankYou;
}


const QString MainWindow::commConcatter(QStringList listIn, const QString & name) const
{
	if(listIn.size() == 0)
		return "Something is wrong with " + name;

	if(listIn.size() > 1)
		listIn[listIn.size()-1] = tr("and %1").arg(listIn[listIn.size()-1]);

	return listIn.join(", ");
}

const QString & MainWindow::commGold() const
{
	static QString golds = commConcatter(Coop::goldTier(), "Coop::goldTier()");
	return golds;
}

const QString & MainWindow::commSilver() const
{
	static QString silvers = commConcatter(Coop::silverTier(), "Coop::silverTier()");
	return silvers;
}

const QString & MainWindow::commBronze() const
{
	static QString bronzes = commConcatter(Coop::bronzeTier(), "Coop::bronzeTier()");
	return bronzes;
}

const QString MainWindow::commHowToSupport() const
{
	return Coop::howToSupport();
}

const QString MainWindow::commUrl() const
{
	return Coop::communityUrl();
}

const QString MainWindow::commUrlMembers() const
{
	return Coop::communityMembersUrl();
}

bool MainWindow::externalLinksEnabled() const
{
	// Settings-sourced: policy > forced.json > user INI > defaults.json >
	// built-in (true). CONSTANT, so a change needs a restart.
	return Settings::value(Settings::EXTERNAL_LINKS_ENABLED).toBool();
}

const QString MainWindow::contactUrlFeatures() const
{
	// Settings-sourced (name `contactUrlFeatures`): community default in
	// settings.cpp, enterprise MSIs override it through forced.json or group
	// policy — one binary serves every customer.
	return Settings::value(Settings::CONTACT_URL_FEATURES).toString();
}

const QString MainWindow::contactUrlBugs() const
{
	// Settings name `contactUrlBugs` — see contactUrlFeatures().
	return Settings::value(Settings::CONTACT_URL_BUGS).toString();
}

const QString MainWindow::contactUrlCrashReport() const
{
	// Settings name `contactUrlCrashReport` — see contactUrlFeatures().
	return Settings::value(Settings::CONTACT_URL_CRASH_REPORT).toString();
}

const QString MainWindow::questionsUrl() const
{
	// Settings name `questionsUrl` — see contactUrlFeatures().
	return Settings::value(Settings::QUESTIONS_URL).toString();
}

const QString MainWindow::enterpriseSupportUrl() const
{
	// Settings name `enterpriseSupportUrl` — see contactUrlFeatures(). Follows
	// externalLinksEnabled; an empty string hides the welcome-page link too.
	return Settings::value(Settings::ENTERPRISE_SUPPORT_URL).toString();
}

const QString MainWindow::howToUseUrl() const
{
	// Settings name `howToUseUrl` — see contactUrlFeatures(). Exempt from
	// externalLinksEnabled; ships empty (hidden) and deployments opt in.
	return Settings::value(Settings::HOW_TO_USE_URL).toString();
}

QString MainWindow::companyLogoUrl() const
{
	// Settings name `companyLogoPath` — see contactUrlFeatures() for the tier
	// chain. Empty means "no logo". A relative path is resolved beside the
	// executable and in its Resources/ subfolder (mirroring how forced.json
	// and defaults.json are found; on macOS also in the bundle's Resources
	// folder, where the per-client DMG layer stages CustomAssets/); an
	// absolute path is taken as-is. A configured-but-missing file logs a
	// warning and yields "" so the UI hides the logo instead of showing a
	// broken image.
	const QString raw = Settings::value(Settings::COMPANY_LOGO_PATH).toString();
	if (raw.isEmpty())
		return "";

	QString found;
	if (QDir::isAbsolutePath(raw))
	{
		if (QFile::exists(raw))
			found = raw;
	}
	else
	{
		const QString appDir = QCoreApplication::applicationDirPath();
		QStringList candidates = {
			appDir + "/" + raw,
			appDir + "/Resources/" + raw
		};
#ifdef __APPLE__
		// applicationDirPath() is JASP.app/Contents/MacOS here, so the bundle's
		// Resources folder is a sibling — the per-client DMG layer stages
		// CustomAssets/ there, next to forced.json and defaults.json (same
		// extra candidate as shippedSettings()).
		candidates += appDir + "/../Resources/" + raw;
#endif
		for (const QString& candidate : candidates)
			if (QFile::exists(candidate))
			{
				found = candidate;
				break;
			}
	}

	if (found.isEmpty())
	{
		qWarning() << "Settings: companyLogoPath" << raw << "does not point to an existing file; company logo not shown";
		Log::log() << "Settings: companyLogoPath " << raw.toStdString() << " does not point to an existing file; company logo not shown" << std::endl;
		return "";
	}

	return QUrl::fromLocalFile(QDir::cleanPath(found)).toString();
}

int MainWindow::companyLogoHeight() const
{
	// Settings name `companyLogoHeight` (default 35). Clamped so a policy
	// typo cannot blow up the welcome-page layout.
	return std::clamp(Settings::value(Settings::COMPANY_LOGO_HEIGHT).toInt(), 0, 200);
}

const QString MainWindow::contactText() const
{
#ifdef PRO
	return tr(
		"<h3>Contact</h3>\n"
		"The following links will bring you directly to your company's own issue tracker.\n"
		"<ul><li><a href=\"%1\">Feature requests</a>, when you would like something added to JASP.</li>"
		"<li><a href=\"%2\">Bug reports</a>, when a feature in JASP doesn't work as it should.</li>"
		"<li><a href=\"%3\">Crash reports</a>, for the unfortunate situation where JASP crashes.</li>"
		"</ul>\n"
		"There you will be in direct contact with the JASP software developers.\n"
		"\n"
		"You can find out more about JASP Services BV at <a href=\"%4\">our website</a>."
	)
	.replace("&", "&amp;").replace(", ", ",&nbsp;").replace("\n", "<br>")
	.arg(	contactUrlFeatures()
	,		contactUrlBugs()
	,		contactUrlCrashReport()
	,		"https://jasp-services.com");
#else
	return tr(
		"<h3>Contact</h3>\n"
		"For <a href=\"%1\">feature requests</a> and <a href=\"%2\">bug reports</a>: please post an issue on our GitHub page, <a href=\"%3\">as explained here.</a>\n"
		"This will bring you in direct contact with the JASP software developers.\n"
		"\n"
		"For statistical questions: please post an issue <a href=\"%4\">on the JASP Forum.</a>\n"
		"\n"
		"For information on the JASP Community: please read <a href=\"%5\">the information on the JASP website</a>\n"
		"\n"
		"For suggesting we add your institution to the <a href=\"%6\">JASP World Map</a> please send an email to <a href=\"%7\">communications@jasp-stats.org</a>.\n"
		"\n"
		"For individual donations: please visit <a href=\"%8\">the JASP website</a>.\n"
	)
	.replace("&", "&amp;").replace(", ", ",&nbsp;").replace("\n", "<br>")
	.arg(	contactUrlFeatures()
	,		contactUrlBugs()
	,		"https://jasp-stats.org/2018/03/29/request-feature-report-bug-jasp/"
	,		"https://forum.cogsci.nl/index.php?p=/categories/jasp-bayesfactor"
	,		commUrl()
	,		"https://jasp-stats.org/world-map/"
	,		"mailto:communications@jasp-stats.org"
	,		"https://jasp-stats.org/donate/");
#endif
}


void MainWindow::showAnalysis()
{
	_ribbonModel->showStatistics();
	emit hideDataPanel();
	_analyses->setVisible(true);
}

bool MainWindow::checkDoSync()
{
	if (_batchRunning)
		return !checkAutomaticSync(); //Only the explicit command-line data source may be imported.
	//Only do this if we are *not* running in reporting mode. 
	if (!_reporter && checkAutomaticSync() && !MessageForwarder::showYesNo(tr("Datafile changed"), tr("The datafile that was used by this JASP file was modified. Do you want to reload the analyses with this new data?")))
	{
		setCheckAutomaticSync(false);
		//DataSetPackage::pkg()->setSynchingExternally(false);
		return false;
	}

	return true;
}

void MainWindow::startOnlineDataManager()
{
	_loader->moveToThread(&_loaderThread);
	_loaderThread.start();
	_loader->setOnlineDataManager(_odm);

	_fileMenu->setOnlineDataManager(_odm);

}

Q_DECLARE_METATYPE(columnType)

void MainWindow::makeConnections()
{
	connect(this,					&MainWindow::saveJaspFile,							this,					&MainWindow::saveJaspFileHandler,							Qt::QueuedConnection);
	connect(this,					&MainWindow::editImageCancelled,					_resultsJsInterface,	&ResultsJsInterface::cancelImageEdit						);
	connect(this,					&MainWindow::screenPPIChanged,						_preferences,			&PreferencesModel::setDefaultPPI							);
	connect(this,					&MainWindow::dataAvailableChanged,					_dynamicModules,		&DynamicModules::setDataLoaded								);
	connect(this,					&MainWindow::dataAvailableChanged,					_ribbonModel,			&RibbonModel::dataLoadedChanged								);
	connect(this,					&MainWindow::dataAvailableChanged,					this,					&MainWindow::checkEmptyWorkspace							);
	connect(this,					&MainWindow::analysesAvailableChanged,				this,					&MainWindow::checkEmptyWorkspace							);
	connect(this,					&MainWindow::resetVariableTypes,					_package,				&DataSetPackage::resetVariableTypes							);

	connect(_package,				&DataSetPackage::synchingExternallyChanged,			_ribbonModel,			&RibbonModel::synchronisationChanged						);
	connect(_package,				&DataSetPackage::datasetChanged,					_columnsModel,			&ColumnsModel::datasetChanged								);
	connect(_package,				&DataSetPackage::isModifiedChanged,					this,					&MainWindow::packageChanged									);
	connect(_package,				&DataSetPackage::workspaceChanged,					this,					&MainWindow::onWorkspaceChanged								);
	connect(_package,				&DataSetPackage::isModifiedChanged,					_fileMenu,				&FileMenu::workspaceModified								);
	connect(_package,				&DataSetPackage::windowTitleChanged,				this,					&MainWindow::windowTitleChanged								);
	connect(_package,				&DataSetPackage::checkDoSync,						_loader,				&AsyncLoader::checkDoSync,									Qt::DirectConnection); //Force DirectConnection because the signal is called from Importer which means it is running in AsyncLoaderThread...
	connect(_package,				&DataSetPackage::newDataLoaded,						this,					[this](){ populateUIfromDataSet(); }						); //Through a lambda because a default argument is not part of the type of &MainWindow::populateUIfromDataSet, so it cannot fill in for the argument the signal does not carry.
	connect(_package,				&DataSetPackage::newDataLoaded,						_fileMenu,				[&](){ _fileMenu->enableButtonsForOpenedWorkspace(); }		);
	connect(_package,				&DataSetPackage::dataModeChanged,					_analyses,				&Analyses::dataModeChanged									);
	connect(_package,				&DataSetPackage::dataModeChanged,					_engineSync,			&EngineSync::dataModeChanged								);
	connect(_package,				&DataSetPackage::dataModeChanged,					this,					&MainWindow::onDataModeChanged								);
	connect(_package,				&DataSetPackage::askUserForExternalDataFile,		this,					&MainWindow::startDataEditorHandler							);
	connect(_package,				&DataSetPackage::makeAnAutoSave,					this,					&MainWindow::saveTmpFileHandler								); 
	connect(_package,				&DataSetPackage::showWarning,						_msgForwarder,			&MessageForwarder::showWarningQML,							Qt::QueuedConnection);
	connect(_package,				&DataSetPackage::workspaceEmptyValuesChanged,		_analyses,				&Analyses::refreshAllAnalyses								);
	connect(_package,				&DataSetPackage::refreshAllAnalyses,				_analyses,				&Analyses::refreshAllAnalysesOfFilter,						Qt::QueuedConnection);
	connect(_package,				&DataSetPackage::sendFilter,						_engineSync,			&EngineSync::sendFilter										);
	connect(_package,				&DataSetPackage::sendFilterByName,					_engineSync,			&EngineSync::sendFilterByName								);
	connect(_package,				&DataSetPackage::shownDataSetChanged,				_datasetTableModel,		&DataSetTableModel::handleDataSetChange						);
	connect(_package,				&DataSetPackage::shownDataSetChanged,				this,					&MainWindow::updateShownFilterInQmlContext					);
	//Deleting the last dataset leaves the workspace alive with no shown dataset: clear the data
	//state so the (now empty) data panel does not linger, returning to the welcome page when no
	//analysis is left either. A dataset becoming populated again after such a deletion restores
	//the data state (the 0-column placeholder created by a reset does not: FileClose keeps its
	//welcome page).
	connect(_package,				&DataSetPackage::shownDataSetChanged,				this,					[this](DataSet * dataSet)
	{
		if(dataSet)
		{
			if(dataSet->rowCount() > 0 && dataSet->columnCount() > 0)
			{
				setDataAvailable(true);
				setWelcomePageVisible(false);
			}
			return;
		}

		setDataAvailable(false);
		if(_package->workspace() && !analysesAvailable())
			setWelcomePageVisible(true);
	});
	//A REAL dataset swap (the signal also re-fires from Workspace::refresh with an UNCHANGED
	//pointer, so track it): the Flickable scroll position and the current cell belong to the
	//PREVIOUS dataset, so reset both to the origin on a swap - otherwise a new dataset opens
	//panned to wherever the old one was scrolled (rows/columns half off-screen). The
	//per-column reset storm of an import used to re-anchor this as a side effect; with the
	//batch's single end-of-load rebuild it needs to be explicit. setCurrentCell ends in
	//ensureCurrentCellVisible(), which scrolls the origin back into view on both axes.
	connect(_package,				&DataSetPackage::shownDataSetChanged,				this,					[this, lastSeen = (DataSet *)nullptr](DataSet * dataSet) mutable
	{
		if(dataSet && dataSet != lastSeen && DataSetView::mainDataViewer())
			DataSetView::mainDataViewer()->setCurrentCell(0, 0, false);

		lastSeen = dataSet;
	});
	//Every dataset (not just the currently shown one) must trigger its own reload when it needs to sync.
	//Qt::UniqueConnection is required because wireDataSetSync is re-run on every shownDataSetChanged
	//(emitted from both setShownDataSet and refresh) and on dataSetCreated; without it the same
	//(sender, signal) -> loader connection would accumulate, fanning one logical sync out to many reloads.
	auto wireDataSetSync = [this](DataSet * ds) {
		if(ds)
			connect(ds, &DataSet::syncRequired, _loader, &AsyncLoader::onSyncRequired, static_cast<Qt::ConnectionType>(Qt::QueuedConnection | Qt::UniqueConnection));
	};
	//Datasets that already exist (e.g. loaded from a file/db before connections were made) and any created later.
	wireDataSetSync(_package->workspace() ? _package->workspace()->shownDataSet() : nullptr);
	for(DataSet * ds : _package->workspace() ? _package->workspace()->dataSets() : DataSets())
		wireDataSetSync(ds);
	connect(_package,				&DataSetPackage::shownDataSetChanged,				this,					[wireDataSetSync](DataSet * ds){ wireDataSetSync(ds); });
	connect(_package,				&DataSetPackage::dataSetCreated,					this,					[this](int dataSetId){
		DataSet * ds = _package->workspace() ? _package->workspace()->dataSetById(dataSetId) : nullptr;
		if(ds)
			connect(ds, &DataSet::syncRequired, _loader, &AsyncLoader::onSyncRequired, static_cast<Qt::ConnectionType>(Qt::QueuedConnection | Qt::UniqueConnection));
	});
	//The worker thread finishes the sync; route the completion back to the dataset's syncer on the main
	//thread (via a QueuedConnection, since syncCompleted is emitted from the loader worker) so its
	//re-entrancy guard (_isSyncing) is released exactly once for whichever dataset syncs.
	//A (non-sync) load added a dataset to the workspace on the worker thread; refresh the workspace
	//table model here, on the GUI thread, so views bound to it (dataset tabbuttons) pick it up.
	connect(_loader,				&AsyncLoader::dataSetsChanged,						this,					[this](){
	  if(_package->workspace())
		  _package->workspace()->refresh();
	}, Qt::QueuedConnection);

	connect(_loader,				&AsyncLoader::syncCompleted,						this,					[this](int dataSetId, bool success, const QString & errorMessage){
		Log::log() << "[MainWindow::syncCompleted] Received: dataSetId=" << dataSetId << ", success=" << success << std::endl;
		DataSet * ds = _package->workspace() ? _package->workspace()->dataSetById(dataSetId) : nullptr;
		Log::log() << "[MainWindow::syncCompleted] dataSetById returned: " << (ds ? QString::number(ds->id()) : "NULL") << std::endl;
		if(ds)
		{
		  Log::log() << "[MainWindow::syncCompleted] Calling setSyncingResult for datasetId=" << ds->id() << std::endl;
		  ds->syncer().setSyncingResult(success, _batchRunning ? QString() : errorMessage);
		  Log::log() << "[MainWindow::syncCompleted] setSyncingResult returned" << std::endl;
		}
	}, Qt::QueuedConnection);

	connect(_package,				&DataSetPackage::shownFilterChanged,				this,					&MainWindow::updateShownFilterInQmlContext					);
	connect(_package,				&DataSetPackage::shownFilterChanged,				_filterModel,			&FilterModel::filterChanged,								Qt::QueuedConnection);
	connect(_package,				&DataSetPackage::filtersCountChanged,				_filterModel,			&FilterModel::dataSetTabListChanged						);
	connect(_package,				&DataSetPackage::runComputedColumn,					_engineSync,			&EngineSync::computeColumn,									Qt::QueuedConnection);
	connect(_package,				&DataSetPackage::runComputedDataSet,				_engineSync,			&EngineSync::computeDataSet,								Qt::QueuedConnection);
	connect(_package,				&DataSetPackage::checkForDependentAnalyses,			_analyses,				&Analyses::checkForDependentAnalyses);
	connect(_package,				&DataSetPackage::workspaceEmptyValuesChanged,		_datasetTableModel,		&DataSetTableModel::emptyValuesChanged			);

	connect(_engineSync,			&EngineSync::engineTerminated,						this,					&MainWindow::fatalError										);
	connect(_engineSync,			&EngineSync::refreshAllPlotsExcept,					_analyses,				&Analyses::refreshAllPlots									);
	connect(_engineSync,			&EngineSync::plotEditorRefresh,						_plotEditorModel,		&PlotEditorModel::refresh									);
	connect(_engineSync,			&EngineSync::checkDataSetForUpdates,				_package,				&DataSetPackage::checkDataSetForUpdates,					Qt::QueuedConnection);

	qRegisterMetaType<columnType>();
	qRegisterMetaType<ListModel*>();
	qRegisterMetaType<DbType>();
	qRegisterMetaType<PlotEditor::References::ReferenceType>();

	
	connect(_package,				&DataSetPackage::showAnalysis,						_analyses,				&Analyses::selectAnalysisById								);
	connect(_package,				&DataSetPackage::showAnalysis,						this,					&MainWindow::showAnalysis									);
	
			
	connect(_languageModel,			&LanguageModel::currentLanguageChanged,				_columnModel,			&ColumnModel::languageChangedHandler,						Qt::QueuedConnection);
	connect(_languageModel,			&LanguageModel::currentLocaleChanged,				_resultsJsInterface,	&ResultsJsInterface::setLocale,								Qt::QueuedConnection);
	connect(_languageModel,			&LanguageModel::currencyChanged,					_resultsJsInterface,	&ResultsJsInterface::setCurrency,							Qt::QueuedConnection);
	connect(_languageModel,			&LanguageModel::currencyChanged,					this,					[]
	{
		//The results page gets the new currency through setCurrency above; the data editor's
		//currency columns that have no code of their own render through the preference as well,
		//so they must re-render and re-measure (else they keep the old symbol until scrolled).
		if(DataSetPackage::pkg()->workspace())
			DataSetPackage::pkg()->workspace()->currencyPreferenceChanged();
	},																													Qt::QueuedConnection);
	connect(_languageModel,			&LanguageModel::currentLanguageChanged,				_allHelp,				&AllHelp::helpChanged,										Qt::QueuedConnection);

	connect(_resultsJsInterface,	&ResultsJsInterface::packageModified,				this,					&MainWindow::setPackageModified								);
	connect(_resultsJsInterface,	&ResultsJsInterface::analysisChangedDownstream,		this,					&MainWindow::analysisChangedDownstreamHandler				);
	connect(_resultsJsInterface,	&ResultsJsInterface::saveTextToFileRequested,		this,					&MainWindow::saveTextToFileHandler							);
	connect(_resultsJsInterface,	&ResultsJsInterface::analysisSaveImage,				this,					&MainWindow::analysisSaveImageHandler						);
	connect(_resultsJsInterface,	&ResultsJsInterface::analysisResizeImage,			this,					&MainWindow::analysisEditImageHandler						);
	connect(_resultsJsInterface,	&ResultsJsInterface::refreshAllAnalyses,			this,					&MainWindow::refreshKeyPressed								);
	connect(_resultsJsInterface,	&ResultsJsInterface::removeAllAnalyses,				this,					&MainWindow::removeAllAnalyses								);
	connect(_resultsJsInterface,	&ResultsJsInterface::openFileTab,					_fileMenu,				&FileMenu::showFileOpenMenu									);
	connect(_resultsJsInterface,	&ResultsJsInterface::removeAnalysisRequest,			_analyses,				&Analyses::removeAnalysisById								);
	connect(_resultsJsInterface,	&ResultsJsInterface::analysisSelected,				_analyses,				&Analyses::analysisIdSelectedInResults						);
	connect(_resultsJsInterface,	&ResultsJsInterface::analysisUnselected,			_analyses,				&Analyses::analysesUnselectedInResults						);
	connect(_resultsJsInterface,	&ResultsJsInterface::analysisTitleChangedInResults,	_analyses,				&Analyses::analysisTitleChangedInResults					);
	connect(_resultsJsInterface,	&ResultsJsInterface::duplicateAnalysis,				_analyses,				[this](int id){ _analyses->duplicateAnalysis(size_t(id)); });
	connect(_resultsJsInterface,	&ResultsJsInterface::showDependenciesInAnalysis,	_analyses,				&Analyses::showDependenciesInAnalysis						);
	connect(_resultsJsInterface,	&ResultsJsInterface::showPlotEditor,				_plotEditorModel,		&PlotEditorModel::showPlotEditor							);
	connect(_resultsJsInterface,	&ResultsJsInterface::resultsMetaChanged,			_analyses,				&Analyses::resultsMetaChanged								);
	connect(_resultsJsInterface,	&ResultsJsInterface::allUserDataChanged,			_analyses,				&Analyses::allUserDataChanged								);
	connect(_resultsJsInterface,	&ResultsJsInterface::resultsPageLoadedSignal,		_languageModel,			&LanguageModel::resultsPageLoaded,							Qt::QueuedConnection);
	connect(_resultsJsInterface,	&ResultsJsInterface::showRSyntaxInResults,			_analyses,				&Analyses::showRSyntaxInResults								);

	//Whatever the results page downloads by itself (the plotly menu offers to save a plot as png for
	//instance) is cancelled by webengine unless someone accepts it, so ask the user where to put it.
	//This is the default profile on purpose: the plot/img/jaspPersona scheme handlers are installed
	//there as well, so the results view cannot be given a profile of its own without losing those.
	connect(QQuickWebEngineProfile::defaultProfile(),	&QQuickWebEngineProfile::downloadRequested,	this,	&MainWindow::webEngineDownloadRequested						);

	connect(_columnModel,			&ColumnModel::columnNameForIndex,					_datasetTableModel,		&DataSetTableModel::columnName								);

	connect(_analyses,				&Analyses::countChanged,							this,					&MainWindow::analysesCountChangedHandler					);
	connect(_analyses,				&Analyses::analysisResultsChanged,					this,					&MainWindow::analysisResultsChangedHandler					);
	connect(_analyses,				&Analyses::analysisResultsChanged,					this,					&MainWindow::waitForAllAnalysesFinishedBeforeStartingEvent	);
	connect(_analyses,				&Analyses::analysisStatusChanged,					this,					&MainWindow::waitForAllAnalysesFinishedBeforeStartingEvent	);
	connect(_analyses,				&Analyses::analysisImageSaved,						this,					&MainWindow::analysisImageSavedHandler						);
	connect(_analyses,				&Analyses::emptyQMLCache,							this,					&MainWindow::resetQmlCache									);
	connect(_analyses,				&Analyses::analysisAdded,							this,					&MainWindow::analysisAdded									);
	connect(_analyses,				&Analyses::analysisAdded,							_fileMenu,				&FileMenu::analysisAdded									);
	connect(_analyses,				&Analyses::analysesExportResults,					_fileMenu,				&FileMenu::analysesExportResults							);
	connect(_analyses,				&Analyses::analysisStatusChanged,					_resultsJsInterface,	&ResultsJsInterface::setStatus								);
	connect(_analyses,              &Analyses::analysisTitleChanged,                    _resultsJsInterface,    &ResultsJsInterface::changeTitle							);
	connect(_analyses,              &Analyses::analysisDataSpecChanged,                 _resultsJsInterface,    &ResultsJsInterface::changeDataSpec							);
	connect(_analyses,				&Analyses::analysisOverwriteUserdata,				_resultsJsInterface,	&ResultsJsInterface::overwriteUserdata						);
	connect(_analyses,				&Analyses::showAnalysisInResults,					_resultsJsInterface,	&ResultsJsInterface::showAnalysis							);
	connect(_analyses,				&Analyses::unselectAnalysisInResults,				_resultsJsInterface,	&ResultsJsInterface::unselect								);
	connect(_analyses,				&Analyses::analysisImageEdited,						_resultsJsInterface,	&ResultsJsInterface::analysisImageEditedHandler				);
	connect(_analyses,				&Analyses::analysisRemoved,							_resultsJsInterface,	&ResultsJsInterface::removeAnalysis							);
	connect(_analyses,				&Analyses::setResultsMeta,							_resultsJsInterface,	&ResultsJsInterface::setResultsMeta							);
	connect(_analyses,				&Analyses::moveAnalyses,							_resultsJsInterface,	&ResultsJsInterface::moveAnalyses							);
	connect(_analyses,				&Analyses::developerMode,							_preferences,			&PreferencesModel::developerMode							);
	connect(_analyses,				&Analyses::somethingModified,						[&](){					if(_package) _package->setModified(true); }					);
	connect(_analyses,				&Analyses::analysisImageEdited,						_plotEditorModel,		&PlotEditorModel::updateOptions								);

	connect(_fileMenu,				&FileMenu::exportSelected,							_resultsJsInterface,	&ResultsJsInterface::exportSelected							);
	connect(_fileMenu,				&FileMenu::showAbout,								this,					&MainWindow::showAbout										);
	connect(_fileMenu,				&FileMenu::showContact,								this,					&MainWindow::showContact									);
	connect(_fileMenu,				&FileMenu::showCommunity,							this,					&MainWindow::showCommunity								);

	connect(_odm,					&OnlineDataManager::progress,						this,					&MainWindow::setProgressStatus,								Qt::QueuedConnection);

	connect(_loader,				&AsyncLoader::progress,								this,					&MainWindow::setProgressStatus,								Qt::QueuedConnection);
	connect(_loader,				&AsyncLoader::checkDoSync,							this,					&MainWindow::checkDoSync,									Qt::BlockingQueuedConnection);

	connect(_preferences,			&PreferencesModel::dataLabelNAChanged,				_package,				&DataSetPackage::refresh,									Qt::QueuedConnection);
	connect(_preferences,			&PreferencesModel::plotBackgroundChanged,			this,					&MainWindow::setImageBackgroundHandler						);
	connect(_preferences,			&PreferencesModel::plotPPIChanged,					this,					&MainWindow::plotPPIChangedHandler							);
	connect(_preferences,			&PreferencesModel::exactPValuesChanged,				_resultsJsInterface,	&ResultsJsInterface::setExactPValuesHandler					);
	connect(_preferences,			&PreferencesModel::normalizedNotationChanged,		_resultsJsInterface,	&ResultsJsInterface::setNormalizedNotationHandler			);
	connect(_preferences,			&PreferencesModel::showInteractiveDefaultChanged,	_resultsJsInterface,	&ResultsJsInterface::setShowInteractiveDefaultHandler		);
	connect(_preferences,			&PreferencesModel::fixedDecimalsChangedString,		_resultsJsInterface,	&ResultsJsInterface::setFixDecimalsHandler					);
	connect(_preferences,			&PreferencesModel::uiScaleChanged,					_resultsJsInterface,	&ResultsJsInterface::uiScaleChangedHandler					);
	connect(_preferences,			&PreferencesModel::developerModeChanged,			_analyses,				&Analyses::refreshAllAnalyses								);
	connect(_preferences,			&PreferencesModel::currentJaspThemeChanged,			this,					&MainWindow::setCurrentJaspTheme							);
	connect(_preferences,			&PreferencesModel::currentThemeNameChanged,			_resultsJsInterface,	&ResultsJsInterface::setThemeCss							);
	connect(_preferences,			&PreferencesModel::currentThemeNameChanged,			_fileMenu,				&FileMenu::refresh											);
	connect(_preferences,			&PreferencesModel::uiScaleChanged,					_fileMenu,				&FileMenu::refresh											);
	connect(_preferences,			&PreferencesModel::resultFontChanged,				_resultsJsInterface,	&ResultsJsInterface::setFontFamily							);
	connect(_preferences,			&PreferencesModel::resultFontChanged,				_engineSync,			&EngineSync::refreshAllPlots								);
	connect(_preferences,			&PreferencesModel::restartAllEngines,				_engineSync,			&EngineSync::haveYouTriedTurningItOffAndOnAgain				);
	connect(_preferences,			&PreferencesModel::showRSyntaxInResultsChanged,		_analyses,				&Analyses::showRSyntaxInResults								);
	connect(_preferences,			&PreferencesModel::ALTNavModeActiveChanged,			ALTNavControl::ctrl(),	&ALTNavControl::enableAlTNavigation							);
	connect(_preferences,			&PreferencesModel::remoteConfigurationChanged,		_jaspConfiguration,		&JASPConfiguration::remoteChanged							);
	connect(_preferences,			&PreferencesModel::remoteConfigurationURLChanged,	_jaspConfiguration,		&JASPConfiguration::remoteChanged							);
	connect(_preferences,			&PreferencesModel::useConfigurationFileChanged,		_jaspConfiguration,		&JASPConfiguration::processConfiguration					);
	connect(_preferences,			&PreferencesModel::orderByValueByDefaultChanged,	[&](){	Column::setAutoSortByValuesByDefault(PreferencesModel::prefs()->orderByValueByDefault()); });

	Column::setAutoSortByValuesByDefault(PreferencesModel::prefs()->orderByValueByDefault());
	
	auto * dCSingleton = DesktopCommunicator::singleton();

	//Needed to allow for a hard split between Desktop/QMLComps:
	connect(_preferences,			&PreferencesModel::uiScaleChanged,					dCSingleton,			&DesktopCommunicator::uiScaleChanged			);
	connect(_preferences,			&PreferencesModel::interfaceFontChanged,			dCSingleton,			&DesktopCommunicator::interfaceFontChanged		);
	connect(_preferences,			&PreferencesModel::currentJaspThemeChanged,			dCSingleton,			&DesktopCommunicator::currentJaspThemeChanged	);
	connect(dCSingleton,			&DesktopCommunicator::useNativeFileDialogSignal,	_preferences,			&PreferencesModel::useNativeFileDialog			);
	connect(dCSingleton,			&DesktopCommunicator::engineSandboxSignal,			_preferences,			&PreferencesModel::engineSandbox				);
	connect(dCSingleton,			&DesktopCommunicator::queryEncryptionSettingsSignal, _encryptionModel,		&EncryptionSettingsModel::queryEncryptionSettings);
	connect(_encryptionModel,		&EncryptionSettingsModel::queryComplete,			dCSingleton,			&DesktopCommunicator::encryptionSettingsQueryComplete);
	connect(dCSingleton,			&DesktopCommunicator::askCsvDelimiterSignal,		_csvPreviewModel,		&CsvPreviewModel::preparePreview);

	connect(_ribbonModel,			&RibbonModel::analysisClickedSignal,				_analyses,				&Analyses::analysisClickedHandler							);
	connect(_ribbonModel,			&RibbonModel::showRCommander,						this,					&MainWindow::showRCommander									);
	connect(_ribbonModel,			&RibbonModel::dataModeChanged,						_package,				&DataSetPackage::dataModeChanged							);
	connect(_ribbonModel,			&RibbonModel::setDataSynchronisation,				_package,				&DataSetPackage::setSynchingExternallyFriendly				);

	connect(_dynamicModules,		&DynamicModules::dynamicModuleUnloadBegin,			_analyses,				&Analyses::removeAnalysesOfDynamicModule					);
	connect(_dynamicModules,		&DynamicModules::dynamicModuleChanged,				_analyses,				&Analyses::refreshAnalysesOfDynamicModule						);
	connect(_dynamicModules,		&DynamicModules::dynamicModuleQmlChanged,			_analyses,				&Analyses::reloadQmlAnalysesDynamicModule						);
	connect(_dynamicModules,		&DynamicModules::dynamicModuleReplaced,				_analyses,				&Analyses::replaceAnalysesOfDynamicModule,					Qt::DirectConnection);
	connect(_dynamicModules,		&DynamicModules::descriptionReloaded,				_analyses,				&Analyses::rescanAnalysisEntriesOfDynamicModule,			Qt::QueuedConnection);
	connect(_dynamicModules,		&DynamicModules::moduleEnabledChanged,				_preferences,			&PreferencesModel::moduleEnabledChanged						);
	connect(_dynamicModules,		&DynamicModules::loadModuleTranslationFile,			_languageModel,			&LanguageModel::loadModuleTranslationFiles					);
	connect(_dynamicModules,		&DynamicModules::reloadQmlImportPaths,				this,					&MainWindow::setQmlImportPaths,								Qt::QueuedConnection); //If this is queued this should make the loadingprocess of qml a bit less weird I think.
	connect(_dynamicModules,		&DynamicModules::dynamicModuleUnloadBegin,			_engineSync,			&EngineSync::killModuleEngine								);
	connect(_dynamicModules,		&DynamicModules::isModuleInstallRequestActive,		_engineSync,			&EngineSync::isModuleInstallRequestActive					);
	
	connect(_dynamicModules,		&DynamicModules::storeAnalysesJson,					_analyses,				&Analyses::saveAnalysesJsonForReload						);
	connect(_dynamicModules,		&DynamicModules::reloadAnalysesJson,				_analyses,				&Analyses::reloadSavedAnalysesJson,							Qt::QueuedConnection);

	connect(_languageModel,			&LanguageModel::currentLanguageChanged,				_fileMenu,				&FileMenu::refresh											);
	connect(_languageModel,			&LanguageModel::currentLanguageChanged,				_csvPreviewModel,		&CsvPreviewModel::updateLocale,							Qt::QueuedConnection);
	connect(_languageModel,			&LanguageModel::aboutToChangeLanguage,				_analyses,				&Analyses::prepareForLanguageChange							);
	connect(_languageModel,			&LanguageModel::aboutToChangeLanguage,				_package,				&DataSetPackage::prepareForLanguageChange					);
	connect(_languageModel,			&LanguageModel::languageChangeDone,					_package,				&DataSetPackage::languageChangeDone							);
	connect(_languageModel,			&LanguageModel::currentLanguageChanged,				_analyses,				&Analyses::languageChangedHandler,							Qt::QueuedConnection);
	connect(_languageModel,			&LanguageModel::currentLanguageChanged,				_helpModel,				&HelpModel::generateJavascript,								Qt::QueuedConnection);
	connect(_languageModel,			&LanguageModel::currentLanguageChanged,				this,					&MainWindow::contactTextChanged,							Qt::QueuedConnection); //Probably not necessary but we can check once there actually are translations
	connect(_languageModel,			&LanguageModel::stopEngines,						_engineSync,			&EngineSync::stopEngines									);
	connect(_languageModel,			&LanguageModel::resumeEngines,						_engineSync,			&EngineSync::resumeEngines,									Qt::QueuedConnection);

	connect(_qml,					&QQmlApplicationEngine::warnings,					this,					&MainWindow::printQmlWarnings								);

	connect(_plotEditorModel,		&PlotEditorModel::saveImage,						this,					&MainWindow::analysisSaveImageHandler						);
	connect(_jaspConfiguration,		&JASPConfiguration::configurationProcessed,			this,					&MainWindow::loadModulesFromUserConfiguration				);
}

void MainWindow::onWorkspaceChanged()
{
	_qml->rootContext()->setContextProperty("workspace", Workspace::singleton());
}


void MainWindow::printQmlWarnings(const QList<QQmlError> &warnings)
{
	Log::log()		<< "Received QML warnings:\n";
	for(const QQmlError & warning : warnings)
		Log::log(false)	<< "\t" << warning.toString() << "\n";
	Log::log(false) << std::endl;
}

void MainWindow::updateShownFilterInQmlContext()
{
	_qml->rootContext()->setContextProperty("shownFilter",								DataSetPackage::pkg()->filter()					);	
}


void MainWindow::loadQML()
{
	Log::log() << "Initializing QML" << std::endl;

	_qml->rootContext()->setContextProperty("mainWindow",								this											);
	_qml->rootContext()->setContextProperty("columnModel",								_columnModel									);
	_qml->rootContext()->setContextProperty("aboutModel",								_aboutModel										);
	_qml->rootContext()->setContextProperty("encryptionModel",							_encryptionModel								);
	_qml->rootContext()->setContextProperty("dataSetModel",								_datasetTableModel								);
	_qml->rootContext()->setContextProperty("columnsModel",								_columnsModel									);
	_qml->rootContext()->setContextProperty("workspaceModel",							_workspaceModel									);
	_qml->rootContext()->setContextProperty("analysesModel",							_analyses										);
	_qml->rootContext()->setContextProperty("dynamicModules",							_dynamicModules									);
	_qml->rootContext()->setContextProperty("plotEditorModel",							_plotEditorModel								);
	_qml->rootContext()->setContextProperty("preferencesModel",							_preferences									);
	_qml->rootContext()->setContextProperty("resultsJsInterface",						_resultsJsInterface								);
	_qml->rootContext()->setContextProperty("aiBridge",									_aiBridge										);
	_qml->rootContext()->setContextProperty("aiConfigModel",							_aiConfigModel									);
	_qml->rootContext()->setContextProperty("messages",									_msgForwarder									);
	_qml->rootContext()->setContextProperty("dataSetPackage",							DataSetPackage::pkg()							);
	_qml->rootContext()->setContextProperty("ribbonModelFiltered",						_ribbonModelFiltered							);
	_qml->rootContext()->setContextProperty("windowsCodePagesHelper",					_windowsWorkaroundCPs							); //is nullptr on not-windows!
	_qml->rootContext()->setContextProperty("ribbonModelUncommon",						_ribbonModelUncommon							);
	_qml->rootContext()->setContextProperty("columnTypesModel",							_columnTypesModel								);
	_qml->rootContext()->setContextProperty("resultMenuModel",							_resultMenuModel								);
	_qml->rootContext()->setContextProperty("fileMenuModel",							_fileMenu										);
	_qml->rootContext()->setContextProperty("filterModel",								_filterModel									);
	_qml->rootContext()->setContextProperty("shownFilter",								DataSetPackage::pkg()->filter()					);
	_qml->rootContext()->setContextProperty("ribbonModel",								_ribbonModel									);
	_qml->rootContext()->setContextProperty("engineSync",								_engineSync										);
	_qml->rootContext()->setContextProperty("helpModel",								_helpModel										);
	_qml->rootContext()->setContextProperty("allHelp",									_allHelp										);
	_qml->rootContext()->setContextProperty("jaspTheme",								nullptr											); //Will be set from jaspThemeChanged()!
	_qml->rootContext()->setContextProperty("qmlUtils",									new QmlUtils(this)								);

	_qml->rootContext()->setContextProperty("baseBlockDim",								20												); //should be taken from Theme
	_qml->rootContext()->setContextProperty("baseFontSize",								16												);
	_qml->rootContext()->setContextProperty("languageModel",							_languageModel									);
	_qml->rootContext()->setContextProperty("jaspTmpDir",                               tq(Dirs::tempDir())      						);

	_qml->rootContext()->setContextProperty("columnTypeScale",							int(columnType::scale)							);
	_qml->rootContext()->setContextProperty("columnTypeOrdinal",						int(columnType::ordinal)						);
	_qml->rootContext()->setContextProperty("columnTypeNominal",						int(columnType::nominal)						);
	_qml->rootContext()->setContextProperty("columnTypeUnknown",						int(columnType::unknown)						);
	_qml->rootContext()->setContextProperty("columnTypeNominalText",					int(columnType::nominalText)					);
	_qml->rootContext()->setContextProperty("columnTypeCurrency",						int(columnType::currency)						);
	_qml->rootContext()->setContextProperty("columnTypeDate",							int(columnType::date)							);
	_qml->rootContext()->setContextProperty("columnTypeDatetime",						int(columnType::datetime)						);
	
	_qml->rootContext()->setContextProperty("computedColumnTypeRCode",					int(computedColumnType::rCode)					);
	_qml->rootContext()->setContextProperty("computedColumnTypeAnalysis",				int(computedColumnType::analysis)				);
	_qml->rootContext()->setContextProperty("computedColumnTypeNotComputed",			int(computedColumnType::notComputed)			);
	_qml->rootContext()->setContextProperty("computedColumnTypeConstructorCode",		int(computedColumnType::constructorCode)		);
	_qml->rootContext()->setContextProperty("computedColumnTypeAnalysisNotComputed",	int(computedColumnType::analysisNotComputed)	);

	_qml->rootContext()->setContextProperty("computedDataSetTypeNotComputed",			int(computedDataSetType::notComputed)			);
	_qml->rootContext()->setContextProperty("computedDataSetTypeRCode",					int(computedDataSetType::rCode)					);
	_qml->rootContext()->setContextProperty("computedDataSetTypeConstructorCode",		int(computedDataSetType::constructorCode)		);
	_qml->rootContext()->setContextProperty("computedDataSetTypeLongToWide",			int(computedDataSetType::longToWide)			);
	_qml->rootContext()->setContextProperty("computedDataSetTypeWideToLong",			int(computedDataSetType::wideToLong)			);
	_qml->rootContext()->setContextProperty("computedDataSetTypeMerge",					int(computedDataSetType::merge)					);
	_qml->rootContext()->setContextProperty("moduleLibrary",							_moduleLibrary									);
	_qml->rootContext()->setContextProperty("csvPreviewModel",							_csvPreviewModel								);
	_qml->rootContext()->setContextProperty("autostatreportManager",					AutostatReportManager::manager()						);

	_qml->setOutputWarningsToStandardError(true);

	setQmlImportPaths();

	QMetaObject::Connection exitOnFailConnection = connect(_qml, &QQmlApplicationEngine::objectCreated, [&](QObject * obj, QUrl url)
	{
		if(obj == nullptr)
		{
			std::cerr << "Could not load QML: " + url.toString().toStdString() << std::endl;
			emit exitSignal(10);
		}
		else
			Log::log() << "QML loaded, url: '" << url.toString() << "' and obj name: '" << obj->objectName() << "'" << std::endl;
	});

	Log::log() << "Loading Themes" << std::endl;

	// load chosen theme first
	if(_preferences->currentThemeName() == "lightTheme")
	{
		_qml->load(QUrl("qrc:///components/JASP/Theme/Theme.qml"));
		_qml->load(QUrl("qrc:///components/JASP/Theme/DarkTheme.qml"));
	}
	else
	{
		_qml->load(QUrl("qrc:///components/JASP/Theme/DarkTheme.qml"));
		_qml->load(QUrl("qrc:///components/JASP/Theme/Theme.qml"));
	}

	setCurrentJaspTheme();

	JaspTheme::initializeUIScales();

	for(const auto & keyval : JaspTheme::themes())
	{
		connect(keyval.second,		&JaspTheme::currentThemeNameChanged,			_preferences,		&PreferencesModel::currentThemeNameHandler	);
		connect(keyval.second,		&JaspTheme::currentThemeReady,					_preferences,		&PreferencesModel::currentThemeReady		);
		connect(_preferences,		&PreferencesModel::uiScaleChanged,				keyval.second,		&JaspTheme::uiScaleHandler					);
		connect(_preferences,		&PreferencesModel::maxFlickVelocityChanged, 	keyval.second,		&JaspTheme::maxFlickVeloHandler				);
	}

	_fileMenu->refresh(); //Now that the theme is loaded we can determine the proper width for the buttons in the filemenu


    Log::log() << "Loading AIChatWindow"					<< std::endl; _qml->load(QUrl("qrc:///components/JASP/Widgets/ChatWindow.qml"));

	// Find the ChatWindow and track its active state for the toggle button
	for (QObject* obj : _qml->rootObjects())
	{
		if (obj->objectName() == "chatWindow")
		{
			_chatWindow = qobject_cast<QWindow*>(obj);
			if (_chatWindow)
				{
					connect(_chatWindow, &QWindow::activeChanged, this, &MainWindow::checkChatWindowActive);
					Log::log() << "ChatWindow found and connected." << std::endl;
				}
			break;
		}
	}

    Log::log() << "Loading HelpWindow"					<< std::endl; _qml->load(QUrl("qrc:///components/JASP/Widgets/HelpWindow.qml"));
	Log::log() << "Loading AboutWindow"					<< std::endl; _qml->load(QUrl("qrc:///components/JASP/Widgets/AboutWindow.qml"));
	Log::log() << "Loading ContactWindow"				<< std::endl; _qml->load(QUrl("qrc:///components/JASP/Widgets/ContactWindow.qml"));
	Log::log() << "Loading CommunityWindow"				<< std::endl; _qml->load(QUrl("qrc:///components/JASP/Widgets/CommunityWindow.qml"));
	Log::log() << "Loading EncryptionSettingsWindow"	<< std::endl; _qml->load(QUrl("qrc:///components/JASP/Widgets/EncryptionSettingsWindow.qml"));
	Log::log() << "Loading CSV Preview"				<< std::endl; _qml->load(QUrl("qrc:///components/JASP/Widgets/CsvPreview.qml"));
	Log::log() << "Loading MainWindow"					<< std::endl; _qml->load(QUrl("qrc:///components/JASP/Widgets/MainWindow.qml"));

	if(!DataSetView::mainDataViewer())
		throw std::runtime_error("The main data viewer did not load, without which JASP cannot run.");
	
	//To make sure we connect to the "main datasetview":
	connect(_preferences, &PreferencesModel::uiScaleChanged,			DataSetView::mainDataViewer(),	&DataSetView::viewportChangedDelayed);
	connect(_preferences, &PreferencesModel::interfaceFontChanged,		DataSetView::mainDataViewer(),	&DataSetView::viewportChangedDelayed);
	connect(_ribbonModel, &RibbonModel::dataInsertComputedColumnBefore,	DataSetView::mainDataViewer(),	&DataSetView::columnComputedInsertBefore);
	connect(_ribbonModel, &RibbonModel::dataInsertComputedColumnAfter,	DataSetView::mainDataViewer(),	&DataSetView::columnComputedInsertAfter);
	connect(_ribbonModel, &RibbonModel::dataInsertColumnBefore,			DataSetView::mainDataViewer(),	&DataSetView::columnInsertBefore);
	connect(_ribbonModel, &RibbonModel::dataInsertColumnAfter,			DataSetView::mainDataViewer(),	&DataSetView::columnInsertAfter);
	connect(_ribbonModel, &RibbonModel::finishCurrentEdit,				DataSetView::mainDataViewer(),	&DataSetView::commitLastEdit);
	connect(_ribbonModel, &RibbonModel::dataInsertRowBefore,			DataSetView::mainDataViewer(),	&DataSetView::rowInsertBefore);
	connect(_ribbonModel, &RibbonModel::dataInsertRowAfter,				DataSetView::mainDataViewer(),	&DataSetView::rowInsertAfter);
	connect(_ribbonModel, &RibbonModel::dataRemoveColumn,				DataSetView::mainDataViewer(),	&DataSetView::columnsDeleteSelected);
	connect(_ribbonModel, &RibbonModel::dataRemoveRow,					DataSetView::mainDataViewer(),	&DataSetView::rowsDeleteSelected);
	connect(_ribbonModel, &RibbonModel::cellsClear,						DataSetView::mainDataViewer(),	[view = DataSetView::mainDataViewer()](){ view->cellsClear(); });
	connect(_ribbonModel, &RibbonModel::dataUndo,						DataSetView::mainDataViewer(),	&DataSetView::undo);
	connect(_ribbonModel, &RibbonModel::dataRedo,						DataSetView::mainDataViewer(),	&DataSetView::redo);

	//The reverse direction: an editing action invoked while the analyses mode is showing (a
	//context-menu entry, the fill shortcuts, ...) asks for the data (editing) mode, which the
	//ribbon owns. AutoConnection = direct (same thread), so the switch completes synchronously
	//inside the emitting action, which then runs with editability and the virtual area in place.
	connect(DataSetView::mainDataViewer(), &DataSetViewBase::dataModeRequested, this, [this]()
	{
		_ribbonModel->setDataMode(true);
	});
	connect(this,		  &MainWindow::resizeData,						DataSetView::mainDataViewer(),	&DataSetView::resizeData);
	connect(_ribbonModel, &RibbonModel::showNewData,					this,							&MainWindow::showNewData);
	connect(_ribbonModel, &RibbonModel::addNewDataSet,					this,							&MainWindow::addNewDataSet);
	

	//connect(DataSetView::lastInstancedDataSetView(), &DataSetView::selectionStartChanged,	_columnModel,	&ColumnModel::changeSelectedColumn);

	Log::log() << "QML Initialized!"  << std::endl;

	//And now we disconnect the exit on fail lambda because we won't be needing it later
	disconnect(exitOnFailConnection);

	//Load the ribbonmodel modules now because we have an actual qml context to do so in.
	_ribbonModel->loadModules(InstalledModules::getModules());
	
	qmlLoaded();	
}


void MainWindow::showEnginesWindow()
{
	Log::log() << "Showing EnginesWindow"  << std::endl;
	_qml->load(QUrl("qrc:///components/JASP/Widgets/EnginesWindow.qml"));
}

void MainWindow::setDefaultWorkspaceEmptyValues()
{
	DataSetPackage::pkg()->setDefaultWorkspaceEmptyValues();
}

void MainWindow::toggleChat()
{
	if (!PreferencesModel::prefs()->aiEnabled()) return;
	// Find the ChatWindow if not already cached (handles edge case of late load)
	if (!_chatWindow)
	{
		for (QObject* obj : _qml->rootObjects())
		{
			if (obj->objectName() == "chatWindow")
			{
				_chatWindow = qobject_cast<QWindow*>(obj);
				if (_chatWindow)
					connect(_chatWindow, &QWindow::activeChanged, this, &MainWindow::checkChatWindowActive);
				break;
			}
		}
	}

	if (!_chatWindow)
	{
		// Fallback: if chat window not found, just toggle visibility
		setAiChatVisible(!_aiChatVisible);
		return;
	}

	if (!_chatWindow->isVisible())
	{
		// Chat is hidden → show it and bring to front
		setAiChatVisible(true);
		_chatWindow->raise();
		_chatWindow->requestActivate();
	}
	else if (_chatWindow->visibility() == QWindow::Minimized)
	{
		// Chat is minimized → restore and bring to front
		_chatWindow->setVisibility(QWindow::Windowed);
		_chatWindow->raise();
		_chatWindow->requestActivate();
	}
	else if (!_chatWindow->isActive())
	{
		// Chat is visible but behind other windows → bring to front
		_chatWindow->raise();
		_chatWindow->requestActivate();
	}
	else
	{
		// Chat is visible and in front → hide it
		setAiChatVisible(false);
	}
}

void MainWindow::checkChatWindowActive()
{
	bool active = _chatWindow && _chatWindow->isActive();
	if (_chatWindowActive != active)
	{
		_chatWindowActive = active;
		emit chatWindowActiveChanged();
	}
}

void MainWindow::annotateAnalysis()
{
	if (!PreferencesModel::prefs()->aiEnabled()) return;

	AIPersonaModel *pm = PreferencesModel::prefs()->aiPersonaModel();
	if (!pm->activePersonaAllowAnnotation())
		return;

	// Find the ChatWindow if not already cached
	if (!_chatWindow)
	{
		for (QObject* obj : _qml->rootObjects())
		{
			if (obj->objectName() == "chatWindow")
			{
				_chatWindow = qobject_cast<QWindow*>(obj);
				if (_chatWindow)
					connect(_chatWindow, &QWindow::activeChanged, this, &MainWindow::checkChatWindowActive);
				break;
			}
		}
	}

	if (!_chatWindow) return;

	// Always open and bring to front (never close)
	setAiChatVisible(true);
	if (_chatWindow->visibility() == QWindow::Minimized)
		_chatWindow->setVisibility(QWindow::Windowed);
	_chatWindow->raise();
	_chatWindow->requestActivate();

	// Always use the stored annotation prompt (default or custom)
	QString prompt = PreferencesModel::prefs()->aiAnnotationPrompt();


	// Delegate to the QML ChatWindow's submit function
	QMetaObject::invokeMethod(_chatWindow.data(), "submitUserMessage",
		Qt::QueuedConnection, Q_ARG(QVariant, QVariant(prompt)));
}

void MainWindow::setQmlImportPaths()
{
	static QStringList originalImportPaths = _qml->importPathList();

	QStringList newImportPaths = originalImportPaths;

	newImportPaths.append(":/jasp-stats.org/imports");
	newImportPaths.append("qrc:///components");
	newImportPaths.append(_dynamicModules->importPaths());

	if(_qml->importPathList() == newImportPaths)
		return;

	_qml->setImportPathList(newImportPaths);

	if(_preferences->developerMode())
	{
		
		QString importLog = "QML has the following import paths:" + _qml->importPathList().join("\n\t") + "\n";
		static QString previous;
		
		if(previous != importLog)
		{
			Log::log() << importLog << std::endl;
			previous = importLog;
		}
	}
}

QObject * MainWindow::loadQmlData(QString data, QUrl url)
{
	QObject *	createdObject = nullptr;
	bool		lambdaCalled = false;

	QMetaObject::Connection returnTheObjectConn = connect(_qml, &QQmlApplicationEngine::objectCreated, [&](QObject * obj, QUrl url)
	{
			//ignore the warnings about the out of scope thing, the lambda is disconnected in this function itself and crashes it on purpose if it didn't et a response by then.
			createdObject = obj;
			lambdaCalled = true;
	});

	Log::log() << "Loading QML data from url '" << url.toString() << "'" << std::endl;
	_qml->loadData(data.toUtf8(), url);

	//The lambda is called now and createdObject filled

	disconnect(returnTheObjectConn);

	if(lambdaCalled)
		return createdObject;

	throw std::runtime_error("loadQmlData did not get a response from the lambda on time!");

}

void MainWindow::showRCommander()
{
	if(RCommander::opened())
	{
		Log::log() << "RCommander already loaded, making it active now." << std::endl;
		RCommander::makeActive();
	}
	else
	{
		Log::log() << "Loading RCommander"  << std::endl;
		_qml		-> load(QUrl("qrc:///components/JASP/Widgets/RCommanderWindow.qml"));

		//To reload page because of https://github.com/jasp-stats/INTERNAL-jasp/issues/1280
		reloadResults();
	}
}

void MainWindow::reloadResults() const
{
	_resultsJsInterface->resetResults();//To reload page

	QTimer::singleShot(500, this, &MainWindow::resendResultsToWebEngine);

}

void MainWindow::resendResultsToWebEngine()
{
	//Make sure the result are reloaded after triggering a qml wipe
	_analyses	-> applyToAll([&](Analysis * a){ emit a->resultsChangedSignal(a); });
}

void MainWindow::setCurrentJaspTheme()
{
	_qml->rootContext()->setContextProperty("jaspTheme", JaspTheme::currentTheme());
}

void MainWindow::onDataModeChanged(bool dataMode)
{
	if(dataMode && welcomePageVisible())
		setWelcomePageVisible(false);
}

void MainWindow::initLog()
{
	assert(_engineSync != nullptr && _preferences != nullptr);

	Log::logFileNameBase = (AppDirs::logDir() + "JASP "  + getSortableTimestamp()).toStdString();
	Log::init(&Log::nullStream());
	Log::setLogFileName(Log::logFileNameBase + " Desktop.log");
	Log::setLoggingToFile(_preferences->logToFile());
	logRemoveSuperfluousFiles(_preferences->logFilesMax());

	connect(_preferences, &PreferencesModel::logToFileChanged,		this,			&MainWindow::logToFileChanged									); //Not connecting preferences directly to Log to keep it Qt-free (for Engine/R-Interface)
	connect(_preferences, &PreferencesModel::logToFileChanged,		_engineSync,	&EngineSync::logToFileChanged,			Qt::QueuedConnection	);
	connect(_preferences, &PreferencesModel::logFilesMaxChanged,	this,			&MainWindow::logRemoveSuperfluousFiles							);
}

void MainWindow::logToFileChanged(bool logToFile)
{
	Log::setLoggingToFile(logToFile);
}

void MainWindow::logRemoveSuperfluousFiles(int maxFilesToKeep)
{
	QDir logFileDir(AppDirs::logDir());

	QFileInfoList logs = logFileDir.entryInfoList({"*.log"}, QDir::Filter::Files, QDir::SortFlag::Name | QDir::SortFlag::Reversed);

	if(logs.size() < maxFilesToKeep)
		return;

	for(int i=logs.size() - 1; i >= maxFilesToKeep; i--)
		logFileDir.remove(logs[i].fileName());
}

void MainWindow::openFolderExternally(QDir folder) const
{
	QDesktopServices::openUrl(QUrl::fromLocalFile(folder.absolutePath()));
}

void MainWindow::showLogFolder() const
{
	openFolderExternally(AppDirs::logDir());
}

bool MainWindow::openURLFile(QString fileURLPath)
{
	QUrl fileUrl = fileURLPath.startsWith("file:", Qt::CaseInsensitive) ? QUrl(fileURLPath) : QUrl::fromLocalFile(fileURLPath);
	if (!fileUrl.isLocalFile())
	{
		MessageForwarder::showWarning(tr("Open file"), tr("Cannot access file %1").arg(fileURLPath));
        return false;
	}

	QString filePath = fileUrl.toLocalFile();
	QFileInfo fileInfo(filePath);

	if (!fileInfo.exists())
	{
		MessageForwarder::showWarning(tr("Open file"), tr("File %1 is not found.").arg(filePath));
        return false;
	}

    Utils::FileType fileType = Utils::getTypeFromFileName(fq(filePath));

    if (fileType == Utils::FileType::empty || fileType == Utils::FileType::unknown || fileType == Utils::FileType::html ||  fileType == Utils::FileType::pdf)
	{
		MessageForwarder::showWarning(tr("Open file"), tr("JASP does not support this file type %1.").arg(filePath));
        return false;
	}

	if (_preferences->syncDroppedDatafile() && _package->isLoaded() && fileType != Utils::FileType::jasp)
	{
		FileEvent * syncEvent = new FileEvent(this, FileEvent::FileSyncData);
		syncEvent->setPath(filePath);
		syncEvent->setDataSet(_package->dataSet());

		syncEvent->starts();
	}
	else
        open(filePath);

    return true;
}

void MainWindow::open(const QString & mainFilePath, const QString & inputDataFile, const QString & exportFile, bool keepJASPOpen, bool save)
{
	if(resultXmlCompare::compareResults::theOne()->testMode())
		resultXmlCompare::compareResults::theOne()->setFilePath(mainFilePath);

	_openedUsingArgs = true;
	if (_resultsJsInterface->resultsLoaded())
		_open(mainFilePath, inputDataFile, exportFile, keepJASPOpen, save);
	else
		connect(_resultsJsInterface, &ResultsJsInterface::resultsPageLoadedSignal, this, [this, mainFilePath, inputDataFile, exportFile, keepJASPOpen, save](){_open(mainFilePath, inputDataFile, exportFile, keepJASPOpen, save); }, Qt::SingleShotConnection);
}

void MainWindow::_open(const QString & mainFilePath, const QString & inputDataFile, const QString & exportFile, bool keepJASPOpen, bool save)
{
	FileEvent * openEvent = _fileMenu->open(mainFilePath);
	if (!inputDataFile.isEmpty())
	{
		_batchKeepOpen = keepJASPOpen;
		openEvent->setSilent(_batchRunning);
		FileEvent * syncEvent = new FileEvent(this, FileEvent::FileSyncData);
		syncEvent->setSilent(_batchRunning);
		syncEvent->setPath(inputDataFile);
		syncEvent->chain(openEvent, true);

		//Import failures finish this worker; otherwise wait for analyses before reporting or exporting.
		connect(syncEvent, &FileEvent::finalized, this, [this, syncEvent, exportFile, save]()
		{
			if (!syncEvent->isSuccessful())
			{
				_batchResult.addError(tr("Could not import data: %1").arg(syncEvent->message()));
				finishBatchRun();
				return;
			}

			bool hasValues = false;
			for (Column * column : _package->dataSet()->columns())
			{
				if (!column->isComputed())
					for (size_t row = 0; row < column->rowCount() && !hasValues; ++row)
						hasValues = !column->isEmptyValue(column->getValue(row));
				if (hasValues) break;
			}
			if (!hasValues)
			{
				_batchResult.addError(tr("Cannot analyse this file: imported %1 rows, but all data values are blank or marked as missing. Check the file and JASP's missing-value settings.").arg(_package->dataSet()->rowCount()));
				finishBatchRun();
				return;
			}

			if (!exportFile.isEmpty())
			{
				FileEvent * exportEvent = new FileEvent(this, save ? FileEvent::FileSave : FileEvent::FileExportResults);
				exportEvent->setPath(exportFile);
				exportEvent->setSilent(true);
				connect(exportEvent, &FileEvent::finalized, this, [this, exportEvent]() {
					if (!exportEvent->isSuccessful())
						_batchResult.addError(tr("Could not export results: %1").arg(exportEvent->message()));
					finishBatchRun();
				});
				_waitingEvent = exportEvent;
			}
			_batchWaitingForAnalyses = true; //Also wait and inspect errors when --exportType=No is used.
			waitForAllAnalysesFinishedBeforeStartingEvent();
		} );
	}
}

void MainWindow::checkForRecoveryFile()
{
	//Called once the startup QML has loaded and no file was requested on the command line: offer to
	//recover an autosave left behind by an earlier session. Our own live autosave file is excluded,
	//and so are files another running JASP instance might still be autosaving to.
	if (_openedUsingArgs)
		return;

	//The whole prompt can be turned off ("Don't show again" in the dialog itself, or the
	//preference in File > Preferences): then autosaves are silently left in place.
	if (!PreferencesModel::prefs()->askRecoveryFiles())
	{
		Log::log() << "[Recovery] Recovery prompt disabled by preference; not offering to recover autosaves." << std::endl;
		return;
	}

	const QString platform = QGuiApplication::platformName();
	if (platform == "offscreen" || platform == "minimal")
	{
		Log::log() << "[Recovery] Not offering a recovery prompt on platform '" << platform << "' (headless run)." << std::endl;
		return;
	}

	const QString		liveAutoSave	= FileEvent::pathTmp();
	QFileInfoList		autoSaveFiles	= QDir(AppDirs::autoSaveDir()).entryInfoList(QDir::Filter::Files | QDir::Filter::NoDotAndDotDot | QDir::Filter::NoSymLinks, QDir::SortFlag::Time);

	QFileInfo			recovery;
	QDateTime			recoveryModified;

	for(const QFileInfo & autoSaveFile : autoSaveFiles)
	{
		if (autoSaveFile.absoluteFilePath() == liveAutoSave)
			continue; //our own live autosave, not a recovery candidate

		int secsAgo = autoSaveFile.lastModified().secsTo(QDateTime::currentDateTime());
		if (PreferencesModel::prefs()->autoSaveAtAll() && secsAgo <= 60 + PreferencesModel::prefs()->autoSaveIntervalSec())
			continue; //modified recently enough that another JASP instance may still be running on it

		if (!recovery.exists() || autoSaveFile.lastModified() > recoveryModified)
		{
			recovery			= autoSaveFile;
			recoveryModified	= autoSaveFile.lastModified();
		}
	}

	if (!recovery.exists())
	{
		Log::log() << "[Recovery] No recovery file found at startup." << std::endl;
		return;
	}

	Log::log() << "[Recovery] Found recovery file '" << recovery.absoluteFilePath() << "' saved at " << recoveryModified.toString() << std::endl;

	const MessageForwarder::DialogResponse answer = MessageForwarder::showYesNoNever(
				tr("Recovery file found"),
				tr("A recovery file from a previous session was found (saved at %1).\n\nDo you want to load it?").arg(recoveryModified.toString()),
				"", "", tr("Don't show again"));

	if (answer == MessageForwarder::DialogResponse::Never)
	{
		//"Don't show again": remember the choice and treat it as declined for this file.
		PreferencesModel::prefs()->setAskRecoveryFiles(false);
		Log::log() << "[Recovery] User chose not to be asked again; recovery prompting is now disabled." << std::endl;
	}

	if (answer == MessageForwarder::DialogResponse::Yes)
	{
		Log::log() << "[Recovery] User chose to load " << recovery.absoluteFilePath() << std::endl;
		_fileMenu->open(recovery.absoluteFilePath());
	}
	else
		Log::log() << "[Recovery] User declined to recover " << recovery.absoluteFilePath() << "; the file is left in place." << std::endl;
}

void MainWindow::waitForAllAnalysesFinishedBeforeStartingEvent()
{
	if (!_batchWaitingForAnalyses)
		return;

	//The analyses may all look finished *right now*, but the sync (or open) that led here can
	//schedule analysis refreshes deferred: queued filter-refresh connections and EngineSync's
	//100ms poll only run on later event-loop passes. A refresh started after the export begins
	//would set the analyses to Empty/Running and wipe the results page to its intermediate empty
	//state *while* the export captures it (compareResults avoids this by forcing a refresh first
	//and waiting it out). So debounce: (re)start a settle timer that only starts the event once
	//the analyses have gone a full settle interval without a single status change. Every status
	//change and every new result re-enters this slot (analysisStatusChanged and
	//analysisResultsChanged below) and postpones the start; a refresh that never finishes is
	//caught by _waitingEventTimeoutTimer.
	if (!_waitingEventStartTimer)
	{
		_waitingEventStartTimer = new QTimer(this);
		_waitingEventStartTimer->setSingleShot(true);
		_waitingEventStartTimer->setInterval(1000);
		connect(_waitingEventStartTimer, &QTimer::timeout, this, &MainWindow::_startWaitingEventIfAnalysesStillFinished);
	}
	_waitingEventStartTimer->start(); //restarting a running timer postpones the pending start
}

void MainWindow::_startWaitingEventIfAnalysesStillFinished()
{
	if (!_batchWaitingForAnalyses || !_analyses->allFinished())
		return;

	//Stop waiting before inspecting results: setErrorInResults() emits analysisResultsChanged,
	//which re-enters the waiting slot. Clearing the flag prevents a second export without
	//disconnecting the status/result signals needed by later operations.
	FileEvent * waitingEvent = _waitingEvent;
	_waitingEvent            = nullptr;
	_batchWaitingForAnalyses = false;

	_analyses->applyToAll([&](Analysis * a)
	{
		//An analysis whose form never got instantiated (a module that failed to load for instance)
		//has no error to report either, so leave it alone instead of dereferencing nothing.
		if (a->form() && a->form()->hasError())
			a->setErrorInResults(fq(tr("Validation error: %1").arg(a->form()->getError(true))));
		if (_batchRunning)
		{
			if (a->isReport())
				_batchResult.addWarning(tr("%1: frozen report was not re-run with the new batch data.").arg(tq(a->title())));
			const auto errorCount = _batchResult.errors.size();
			_batchResult.collect(a->results(), tq(a->title()));
			if (a->status() != Analysis::Complete && !a->isReport() && _batchResult.errors.size() == errorCount)
				_batchResult.addError(tq(a->title()) + ": " + a->statusQ());
		}
	});

	if (waitingEvent) waitingEvent->starts();
	else finishBatchRun();
}

void MainWindow::waitingEventTimedOut()
{
	_batchResult.addError(tr("Timed out waiting for the batch data file to finish."));
	finishBatchRun();
}

///This function assumes there should afterwards be only 1 DataSet!
void MainWindow::showNewData()
{
	_ribbonModel->showData();
	_package->generateEmptyData();
}


void MainWindow::addNewDataSet()
{
	//createDataSet() (re)creates the workspace if it is null (e.g. right after a reset on a fresh
	//JASP), so obtain the new DataSet first and never dereference workspace() before it exists.
	DataSet * newSet = _package->createDataSet();

	_package->workspace()->setShownDataSet(newSet);

	newSet->setColumnCount(1);
	newSet->setRowCount(1, false);
	newSet->column(0)->initFromLookups(newSet->freeNewColumnName(0), 1, [](size_t){return "";}, [](size_t){return "";}, "", columnType::scale, {}, PreferencesModel::prefs()->thresholdScale(), PreferencesModel::prefs()->orderByValueByDefault());
	
	setDataAvailable(true);
	setWelcomePageVisible(false);
	setDataSetWindowVisible(true);

}

void MainWindow::addNewComputedDataSet(int dataSetType)
{
	//Only the computed dataset types have a recipe to set up: anything else (an out-of-range
	//value or notComputed, which the menu never offers) is logged and ignored.
	computedDataSetType type = static_cast<computedDataSetType>(dataSetType);

	switch(type)
	{
	case computedDataSetType::rCode:
	case computedDataSetType::constructorCode:
	case computedDataSetType::longToWide:
	case computedDataSetType::wideToLong:
	case computedDataSetType::merge:			break;
	default:
		Log::log() << "MainWindow::addNewComputedDataSet: invalid dataSetType " << dataSetType << ", ignoring." << std::endl;
		return;
	}

	//createDataSet() (re)creates the workspace if it is null (e.g. right after a reset on a
	//fresh JASP) - createComputedDataSet() then reuses the empty shown dataset it leaves behind.
	if(!_package->workspace())
		_package->createDataSet();

	//The computed dataset starts from the SHOWN dataset's default filter, if there is one.
	DataSet * shown = _package->dataSet();
	int inputFilterId = shown && shown->defaultFilter() ? shown->defaultFilter()->id() : -1;

	//The per-type title reuses the exact user-facing wording of Workspace::dataSetTypeOptions().
	QString title;
	for(const QVariant & option : _package->workspace()->dataSetTypeOptions())
		if(option.toMap()["value"].toInt() == dataSetType)
		{
			title = option.toMap()["label"].toString();
			break;
		}

	DataSet * newSet = _package->workspace()->createComputedDataSet(fq(title), inputFilterId, type);

	if(newSet)
		setDataSetWindowVisible(true);
}

void MainWindow::open(const Json::Value & dbJson)
{
	_openedUsingArgs = true;
	if (_resultsJsInterface->resultsLoaded())	_fileMenu->open(dbJson);
	else										_openOnLoadDbJson = dbJson;
}

void MainWindow::saveKeyPressed()
{
	if (_package->isModified()) _fileMenu->save();
}

void MainWindow::saveAsKeyPressed()
{
	if (_package->isLoaded()) _fileMenu->saveAs();
}

void MainWindow::openKeyPressed()
{
	_fileMenu->showFileOpenMenu();
}

void MainWindow::refreshKeyPressed()
{
	_analyses->refreshAllAnalyses();
}

void MainWindow::zoomInKeyPressed()
{
	_preferences->zoomIn();
}

void MainWindow::zoomOutKeyPressed()
{
	_preferences->zoomOut();
}

void MainWindow::zoomResetKeyPressed()
{
	_preferences->zoomReset();
}

void MainWindow::undo()
{
	if (UndoStack::singleton())
		UndoStack::singleton()->undo();
}

void MainWindow::redo()
{
	if (UndoStack::singleton())
		UndoStack::singleton()->redo();
}

void MainWindow::syncKeyPressed()
{
	_fileMenu->sync();
}

void MainWindow::packageChanged()
{
	emit windowTitleChanged();
}


void MainWindow::setImageBackgroundHandler(QString)
{
	refreshPlotsHandler();
}


void MainWindow::plotPPIChangedHandler(int, bool wasUserAction)
{
	refreshPlotsHandler(wasUserAction);
}

void MainWindow::refreshPlotsHandler(bool askUserForRefresh)
{
	if (_analyses->allFresh())
		_engineSync->refreshAllPlots();
	else if (askUserForRefresh && MessageForwarder::showYesNo(tr("Version incompatibility"), tr("Your analyses were created in an older version of JASP, to change the PPI of the images they must be refreshed first.\n\nRefresh all analyses?")))
		_analyses->refreshAllAnalyses();
}

void MainWindow::checkEmptyWorkspace()
{
	if (!analysesAvailable() && !dataAvailable())
	{
		if(DataSetPackage::pkg()->hasAnalysesWithoutData())
			_fileMenu->close();

	}
}

void MainWindow::analysisResultsChangedHandler(Analysis *analysis)
{
	static bool showInstructions = true;

	if (showInstructions)
	{
		if (Settings::value(Settings::INSTRUCTIONS_SHOWN).toBool() == false)
		{
			Settings::setValue(Settings::INSTRUCTIONS_SHOWN, true);
			_resultsJsInterface->showInstruction();
		}

		showInstructions = false;
	}

	_resultsJsInterface->setLocale(_languageModel->currentLocale().bcp47Name(), _languageModel->useThousandSeps());
	_resultsJsInterface->setCurrency(_languageModel->currencyCode(), _languageModel->currencySymbol());
	_resultsJsInterface->analysisChanged(analysis);

	setPackageModified();

	if(resultXmlCompare::compareResults::theOne()->testMode())
		analysesForComparingDoneAlready();
	
	if(_reporter && _analyses->allFinished())
		_reporter->analysesFinished();
}

void MainWindow::webEngineDownloadRequested(QQuickWebEngineDownloadRequest * download)
{
	if(!download)
		return;

	//Without a name of its own fall back on what the page suggested, and on something recognizable
	//after that, so the dialog never opens on an empty file name.
	QString suggested = download->downloadFileName();

	if(suggested.isEmpty())
		suggested = download->suggestedFileName();

	if(suggested.isEmpty())
		suggested = "download";

	QFileInfo	suggestedInfo(suggested);
	QString		extension	= suggestedInfo.suffix(),
				filter		= extension.isEmpty()
							? tr("All Files") + " (*)"
							: tr("%1 Files").arg(extension.toUpper()) + " (*." + extension + ");;" + tr("All Files") + " (*)",
				finalPath	= MessageForwarder::browseSaveFile(tr("Save File"), suggested, filter);

	if(finalPath.isEmpty())
	{
		download->cancel();
		return;
	}

	QFileInfo finalInfo(finalPath);

	//browseSaveFile hands back the whole path while the request wants it split, and it overwrites
	//itself, so remove whatever is there instead of letting webengine pick "file (1).png".
	if(finalInfo.exists())
		QFile::remove(finalPath);

	download->setDownloadDirectory(finalInfo.absolutePath());
	download->setDownloadFileName(finalInfo.fileName());
	download->accept();

	Log::log() << "Accepted a download from the webengine, storing it as '" << finalPath << "'" << std::endl;
}

void MainWindow::analysisSaveImageHandler(int id, QString options)
{
	Analysis *analysis = _analyses->get(id);
	if (analysis == nullptr)
		return;

	if (analysis->needsRefresh())
	{
		if(		analysis->storedWithoutState() 
			?	MessageForwarder::showYesNo(tr("Stored without state"), tr("This analysis was saved without state, to save the image it must be refreshed first.\n\nRefresh the analysis?"))
			:	MessageForwarder::showYesNo(tr("Version incompatibility"), tr("This analysis was created in an older version of JASP, to save the image it must be refreshed first.\n\nRefresh the analysis?"))
				
		)
			analysis->refresh();
	}
	else
		_analysisSaveImageHandler(analysis, options);
}

void MainWindow::_analysisSaveImageHandler(Analysis* analysis, QString options)
{
	Json::Value root;
	Json::Reader().parse(fq(options), root);

	QString selectedExtension,
			finalPath			= MessageForwarder::browseSaveFile(tr("Save JASP Image"), "", tr("Portable Network Graphics (*.png);;Portable Document Format (*.pdf);;Encapsulated PostScript (*.eps);;300 dpi Tagged Image File (*.tiff);;PowerPoint (*.pptx);;Scalable Vector Graphics (*.svg)"), &selectedExtension);

	if (!finalPath.isEmpty())
	{
		root["type"] = fq(selectedExtension);

		if(root["type"].asString() != "png")
		{
			root["finalPath"] = finalPath.toStdString();
			analysis->saveImage(root);
		}
		else
		{
			QString imagePath = QString::fromStdString(TempFiles::sessionDirName()) + "/" + root.get("data", Json::nullValue).asCString();

			if (QFile::exists(finalPath))
				QFile::remove(finalPath);

			//Streamed copy: QFile::copy is CopyFile-based and fails against EFS-encrypted session files (jasp-issues#4566)
			std::string copyError;
			if (!Utils::copyFileStreamed(imagePath.toStdString(), finalPath.toStdString(), copyError))
				Log::log() << "Could not save image to '" << finalPath.toStdString() << "': " << copyError << std::endl;
		}
	}
}


void MainWindow::analysisImageSavedHandler(Analysis *analysis)
{
	Json::Value results = analysis->imgResults();
	if (results.isNull())
		return;

	Json::Value inputOptions	= results.get("inputOptions", Json::nullValue);
	QString		imagePath		= QString::fromStdString(TempFiles::sessionDirName()) + "/" + results.get("name", Json::nullValue).asCString(),
				finalPath		= QString::fromStdString(inputOptions.get("finalPath", Json::nullValue).asCString());

	if (!finalPath.isEmpty())
	{
		Log::log() << "analysisImageSavedHandler, imagePath: " << imagePath.toStdString() << ", finalPath: " << finalPath.toStdString() << std::endl;

		if (QFile::exists(finalPath))
			QFile::remove(finalPath);

		//Streamed copy: QFile::copy is CopyFile-based and fails against EFS-encrypted session files (jasp-issues#4566)
		std::string copyError;
		if (!Utils::copyFileStreamed(imagePath.toStdString(), finalPath.toStdString(), copyError))
			Log::log() << "Could not save image to '" << finalPath.toStdString() << "': " << copyError << std::endl;
	}
}

void MainWindow::analysisEditImageHandler(int id, QString options)
{

	Analysis *analysis = _analyses->get(id);
	if (analysis == nullptr)
		return;

	if (analysis->needsRefresh())
	{
		if (	analysis->storedWithoutState() 
			?	MessageForwarder::showYesNo(tr("Stored without state"), tr("This analysis was stored without state, to resize the image it must be refreshed first.\n\nRefresh the analysis?"))
			:	MessageForwarder::showYesNo(tr("Version incompatibility"), tr("This analysis was created in an older version of JASP, to resize the image it must be refreshed first.\n\nRefresh the analysis?"))
		)
			analysis->refresh();
		else
		{
			Json::Value opts;
			Json::Reader().parse(fq(options), opts);
			emit editImageCancelled(id, tq(opts.get("name", "").asString()));
		}
	}
	else
	{
		string utf8 = fq(options);
		Json::Value root;
		Json::Reader().parse(utf8, root);

		// the image request carries the analysis' CURRENT send-time `.meta`,
		//generated from the components (never held provenance keys; the mirror's were
		//documented-dead input for the engine since the sidecar flip) instead of the mirror's tree.
		Json::Value generatedOptions = analysis->createOptionsJson(BoundControl::Engine);
		if (generatedOptions.isMember(".meta"))
			root[".meta"] = generatedOptions[".meta"];

		analysis->editImage(root);
	}
}

void MainWindow::registerRpcHandlers()
{
	auto* disp = JaspRpcDispatcher::singleton();
	if (!disp)
		return;

	// Shared helper — builds the dataset metadata portion used by
	// data_load (on success), data_load_status (on complete), and data_info.
	auto resolveDataSet = [](const Json::Value& params) -> DataSet *
	{
		Workspace * ws = DataSetPackage::pkg() ? DataSetPackage::pkg()->workspace() : nullptr;
		if (!ws)
			return nullptr;

		if (params.isMember("dataSetId"))
			return ws->dataSetById(params["dataSetId"].asInt());

		return ws->shownDataSet();
	};

	auto buildDataInfo = [](DataSet * ds) -> Json::Value
	{
		Json::Value info;

		if (!ds)
		{
			info["loaded"] = false;
			return info;
		}

		info["loaded"]      = true;
		info["dataSetId"]   = ds->id();
		info["path"]        = tq(ds->dataFilePath()).toStdString();
		info["rowCount"]    = static_cast<int>(ds->rowCount());

		auto colTypes = ds->getColumnTypesMap();
		info["columnCount"] = static_cast<int>(colTypes.size());

		Json::Value columns(Json::arrayValue);
		for (const auto& [name, type] : colTypes)
		{
			Json::Value col;
			col["name"] = name;
			col["type"] = columnTypeToString(type);

			if (type == columnType::nominal || type == columnType::nominalText || type == columnType::ordinal)
			{
				Column * column = ds->column(name);
				if (column)
					col["distinctCount"] = static_cast<int>(column->labelsNonEmptyCount());
			}
			else if (type == columnType::currency || type == columnType::datetime)
			{
				Column * column = ds->column(name);
				if (column)
				{
					if (type == columnType::currency && !column->currencyCode().empty())
						col["currencyCode"] = column->currencyCode();
					if (type == columnType::datetime && !column->timezone().empty())
						col["timezone"] = column->timezone();
				}
			}

			columns.append(col);
		}
		info["columns"] = columns;

		//Every filter of this dataset, so an RPC client can bind analyses to a specific dataset/filter
		//("selecting a dataset is selecting one of its filters") via analysis_create's filterId.
		Json::Value filters(Json::arrayValue);

		auto appendFilter = [&filters](const Filter * filter, bool isDefault)
		{
			Json::Value f;
			f["filterId"] = filter->id();
			f["name"]     = fq(filter->title());
			f["isDefault"] = isDefault;
			filters.append(f);
		};

		if (ds->defaultFilter())
			appendFilter(ds->defaultFilter(), true);
		for (const Filter * f : ds->filters())
			if (f != ds->defaultFilter())
				appendFilter(f, false);

		info["filters"] = filters;

		return info;
	};

	// --- data_load ---
	disp->registerMethodByName("data_load", [this, buildDataInfo](const Json::Value& params) -> Json::Value
	{
		// Reject if a load is already in progress - but demote a job that has been "running"
		// for over 10 minutes: if its FileEvent never emitted completed (torn-down event, lost
		// signal), the latch would otherwise refuse every future data_load until restart.
		for (auto& [id, job] : _rpcJobs)
		   if (job.status == "running")
		   {
			   if (job.started && time(nullptr) - job.started > 600)
			   {
				   job.status = "error";
				   job.error  = "timeout: the load never reported completion";
				   Log::log() << "data_load job " << id << " was stuck running for >10min; demoted to error" << std::endl;
			   }
			   else
				   return JaspRpcDispatcher::errorResult(
					   "A data load is already in progress (job " + std::to_string(id) + ").");
		   }

		bool wait      = params.get("wait", true).asBool();
		int  timeoutMs = params.get("timeoutMs", 30000).asInt();

		// Set CSV delimiter before load to skip interactive preview popup
		std::string delimStr = params.get("delimiter", ",").asString();
		if (!delimStr.empty())
		   DesktopCommunicator::singleton()->setKnownCsvDelimiter(delimStr[0]);

		std::string path = params["path"].asString();

		int jobId = _nextRpcJobId++;

		// Prune oldest-FINISHED jobs once the map grows past a cap. Entries are retained so
		// data_load_status can poll by jobId, but in long automation sessions one entry per
		// load grows _rpcJobs unboundedly. Ids are monotonic (_nextRpcJobId++), so erasing
		// the smallest finished ids first removes the oldest; "running" jobs are never touched.
		constexpr size_t maxRetainedRpcJobs = 50;
		while (_rpcJobs.size() > maxRetainedRpcJobs)
		{
			int oldestFinished = -1;
			for (const auto& [id, job] : _rpcJobs)
				if ((job.status == "complete" || job.status == "error") && (oldestFinished < 0 || id < oldestFinished))
					oldestFinished = id;

			if (oldestFinished < 0)
				break; // only "running" jobs left; they must stay pollable

			_rpcJobs.erase(oldestFinished);
		}

		_rpcJobs[jobId] = {"running", "", time(nullptr)};

		auto* event = new FileEvent(this, FileEvent::FileOpen);
		event->setSilent(true);
		event->setPath(QString::fromStdString(path));

		connect(event, &FileEvent::completed, this, [this, jobId, event]()
				{
					auto it = _rpcJobs.find(jobId);
					//A demoted (timed-out) job whose event completes late must not touch
					//state: announcing new data for a load the caller already gave
					//up on would be wrong, and operator[] here would re-insert the pruned
					//entry. The only non-running writer is the demote itself.
					if (it == _rpcJobs.end() || it->second.status != "running")
						return;

					auto& job = it->second;

					if (event->isSuccessful())
					{
					   //The current file is set in fileEventRequestFinalize, which knows whether these data were added to a .jasp file
					   emit DataSetPackage::pkg()->newDataLoaded();

					   job.status = "complete";
					}
					else
					{
					   job.status = "error";
					   job.error  = event->message().toStdString();
					}
				}
		);

		event->starts();

		// Fast path: non-blocking — return jobId immediately
		if (!wait)
		{
		   Json::Value response = JaspRpcDispatcher::successResult();
		   response["status"] = "accepted";
		   response["jobId"]  = jobId;
		   return response;
		}

	   // Blocking wait — poll until complete, error, or timeout
		JaspRpcDispatcher::waitAndProcessEvents(timeoutMs,
											   [&](QEventLoop& loop, QTimer&) {
												   auto* pollTimer = new QTimer(&loop);
												   QObject::connect(pollTimer, &QTimer::timeout, &loop, [&]() {
													   auto it = _rpcJobs.find(jobId);
													   if (it == _rpcJobs.end() || it->second.status != "running")
														   loop.quit();
												   });
												   pollTimer->start(100);
											   });

	   // Build response based on final job state
	   auto it = _rpcJobs.find(jobId);
	   if (it == _rpcJobs.end())
		   return JaspRpcDispatcher::errorResult("Job vanished: " + std::to_string(jobId));

	   const auto& job = it->second;

	   if (job.status == "error")
	   {
		   Json::Value response = JaspRpcDispatcher::errorResult(job.error);
		   response["jobId"]  = jobId;
		   response["status"] = "error";
		   return response;
	   }

	   if (job.status == "running")
	   {
		   Json::Value response = JaspRpcDispatcher::successResult();
		   response["jobId"]  = jobId;
		   response["status"] = "running";
		   return response;
	   }

	   // job.status == "complete" — return full metadata
	   {
		   Json::Value response = buildDataInfo(DataSetPackage::pkg() && DataSetPackage::pkg()->workspace() ? DataSetPackage::pkg()->workspace()->shownDataSet() : nullptr);
		   response["status"] = "success";
		   response["jobId"]  = jobId;

		   // Agent just loaded new data — clear data dirty flags
		   AgentStateTracker::notifyDataObserved();

		   return response;
	   }
	});

	// --- data_load_status ---
	disp->registerMethodByName("data_load_status", [this, buildDataInfo](const Json::Value& params) -> Json::Value
	{
	   int jobId = params["jobId"].asInt();

	   auto it = _rpcJobs.find(jobId);
	   if (it == _rpcJobs.end())
		   return JaspRpcDispatcher::errorResult(
			   "Unknown jobId: " + std::to_string(jobId));

	   bool wait      = params.get("wait", true).asBool();
	   int  timeoutMs = params.get("timeoutMs", 30000).asInt();

	   // Fast path: already done or not waiting
	   if (!wait || it->second.status != "running")
	   {
		   const auto& job = it->second;

		   if (job.status == "error")
		   {
			   Json::Value response = JaspRpcDispatcher::errorResult(job.error);
			   response["jobId"]  = jobId;
			   response["status"] = "error";
			   return response;
		   }

		   if (job.status == "complete")
		   {
			   Json::Value response = buildDataInfo(DataSetPackage::pkg() && DataSetPackage::pkg()->workspace() ? DataSetPackage::pkg()->workspace()->shownDataSet() : nullptr);
			   response["status"] = "complete";
			   response["jobId"]  = jobId;
			   AgentStateTracker::notifyDataObserved();
			   return response;
		   }

		   Json::Value response = JaspRpcDispatcher::successResult();
		   response["jobId"]  = jobId;
		   response["status"] = "running";
		   return response;
	   }

	   // Blocking wait
	   JaspRpcDispatcher::waitAndProcessEvents(timeoutMs,
											   [&](QEventLoop& loop, QTimer&) {
												   auto* pollTimer = new QTimer(&loop);
												   QObject::connect(pollTimer, &QTimer::timeout, &loop, [&]() {
													   auto it2 = _rpcJobs.find(jobId);
													   if (it2 == _rpcJobs.end() || it2->second.status != "running")
														   loop.quit();
												   });
												   pollTimer->start(100);
											   });

	   // Re-read after wait
	   it = _rpcJobs.find(jobId);
	   if (it == _rpcJobs.end())
		   return JaspRpcDispatcher::errorResult("Job vanished: " + std::to_string(jobId));

	   const auto& job = it->second;

	   if (job.status == "error")
	   {
		   Json::Value response = JaspRpcDispatcher::errorResult(job.error);
		   response["jobId"]  = jobId;
		   response["status"] = "error";
		   return response;
	   }

	   if (job.status == "complete")
	   {
		   Json::Value response = buildDataInfo(DataSetPackage::pkg() && DataSetPackage::pkg()->workspace() ? DataSetPackage::pkg()->workspace()->shownDataSet() : nullptr);
		   response["status"] = "complete";
		   response["jobId"]  = jobId;
		   AgentStateTracker::notifyDataObserved();
		   return response;
	   }

	   Json::Value response = JaspRpcDispatcher::successResult();
	   response["jobId"]  = jobId;
	   response["status"] = "running";
	   return response;
	});

	// --- data_info ---
	disp->registerMethodByName("data_info", [buildDataInfo, resolveDataSet](const Json::Value& params) -> Json::Value
	{
	   Json::Value response = buildDataInfo(resolveDataSet(params));
	   response["status"] = "success";

	   // Agent just observed the dataset — clear data dirty flags
	   AgentStateTracker::notifyDataObserved();

	   return response;
	});

	// --- data_close ---
	disp->registerMethodByName("data_close", [resolveDataSet](const Json::Value& params) -> Json::Value
	{
		Workspace * ws = DataSetPackage::pkg() ? DataSetPackage::pkg()->workspace() : nullptr;
		DataSet * ds = resolveDataSet(params);

		if (!ws || !ds)
			return JaspRpcDispatcher::errorResult("No dataset to close (workspace empty or dataSetId unknown)");

		//Mirror the UI's tab-close path exactly: deleteShownDataSet tears down the shown
		//dataset completely (computed-dataset dependents get their input cleared with an
		//error, sqlite tables are deleted, the undo stack reset, the memory freed). For a
		//background dataset: select it first, exactly like the user clicking its tab.
		//Automation closes deliberately, so there is no confirmation dialog here - the
		//UI's red-cross button keeps asking.
		if (ds != ws->shownDataSet())
			ws->setShownDataSet(ds);

		const int closedId = ds->id();
		ws->deleteShownDataSet();
		AgentStateTracker::notifyDataObserved();

		Json::Value response = JaspRpcDispatcher::successResult();
		response["closedDataSetId"] = closedId;
		return response;
	});

	Log::log() << "[RPC] Registered data_load, data_load_status, data_info, and data_close handlers." << std::endl;
}

bool MainWindow::startDetached(const QString & applicationPath, const QStringList & args) const
{
	QProcess detachMe;

	detachMe.setProgram(applicationPath);
	detachMe.setArguments(args);
#ifdef __unix__
	detachMe.setUnixProcessParameters(QProcess::UnixProcessFlag::IgnoreSigPipe | QProcess::UnixProcessFlag::CreateNewSession | QProcess::UnixProcessFlag::ResetSignalHandlers | QProcess::UnixProcessFlag::DisconnectControllingTerminal);
#endif
	detachMe.setStandardErrorFile(QProcess::nullDevice());
	detachMe.setStandardInputFile(QProcess::nullDevice());
	detachMe.setStandardOutputFile(QProcess::nullDevice());

	qint64 pidResult;
	bool worked = detachMe.startDetached(&pidResult);


	Log::log() << (worked ? "Started" : "Failed to start" ) << " application " << applicationPath << " with args: (" << args.join(", ") << ") and got pid: " << pidResult << std::endl;

	return worked;
}

void MainWindow::fileEventRequestHandler(FileEvent *event)
{
	if (event->operation() == FileEvent::FileNew)
	{
		if (_package->isLoaded())
			MainWindow::startDetached(QCoreApplication::applicationFilePath(), QStringList("--newData"));
		else
			showNewData();

		//Nothing downstream completes this event (there is no loader phase): it must complete here,
		//or the file menu never sees it finalized and stays open.
		event->setComplete();
	}
	else if (event->operation() == FileEvent::FileOpen)
	{
		//A .jasp file contains an entire workspace, so opening one while a workspace is already loaded
		//must happen in a separate instance (that instance opens it for real). Datafiles and database
		//connections, in contrast, add a dataset to the current workspace (creating the workspace on
		//first use), so they always open in this instance.
		bool isJaspFile = (event->type() == Utils::FileType::jasp);

		if (_package->isLoaded() && isJaspFile)
		{
			// If this instance has a valid OSF connection save this setting for a new instance
			_odm->savePasswordFromAuthData(OnlineDataManager::OSF);

			// begin new instance
			MainWindow::startDetached(QCoreApplication::applicationFilePath(), QStringList(event->path()));
		}
		else
		{
			setWelcomePageVisible(false);

			_loader->io(event);
			showProgress();
		}
	}
	else if (event->operation() == FileEvent::FileSave)
	{
		_resultsJsInterface->exportPreviewHTML();
		_package->setAnalysesData(_analyses->asJson());

		std::string snapshotError;
		if (!JASPExporter::createSnapshot(event->isTmp() ? "jasp_autosave_snapshot_" : "jasp_snapshot_", &snapshotError))
		{
			event->setComplete(false, tr("Could not prepare the data for saving: %1").arg(tq(snapshotError)));
			return;
		}

		_loader->io(event);
	}
	else if (event->operation() == FileEvent::FileExportResults)
	{
		_loader->io(event);
		showProgress();
	}
	else if (event->operation() == FileEvent::FileExportData || event->operation() == FileEvent::FileGenerateData)
	{
		_loader->io(event);
		showProgress();
	}
	else if (event->operation() == FileEvent::FileSyncData)
	{
		//Without a dataset there is nothing to synchronize into; failing the event (instead of
		//silently dropping it) makes whoever waits for it, e.g. the command-line export chain,
		//finish with a clear error instead of hanging.
		if (!_package->hasDataSet())
		{
			Log::log() << "[MainWindow::fileEventRequestHandler] FileSyncData without a dataset; failing the event." << std::endl;
			event->setComplete(false, tr("There is no dataset to synchronize with."));
			return;
		}

		_loader->io(event);
		showProgress();
	}
	else if (event->operation() == FileEvent::FileClose)
	{
		if (_package->isModified() && (dataAvailable() || analysesAvailable()))
		{
			switch(MessageForwarder::showSaveDiscardCancel(tr("%1 has been modified").arg(currentFileUserReadable()), tr("Would you like to save your changes?")))
			{
			default:
			case MessageForwarder::DialogResponse::Cancel:
				event->setComplete(false);
				return;

			case MessageForwarder::DialogResponse::Save:
				event->chain(_fileMenu->save()); // event will be set completed when the save event is first completed.
				break;

			case MessageForwarder::DialogResponse::Discard:
				FileEvent::removeAutoSaveIfItExists();
				event->setComplete(true);
				break;
			}
		}
		else
		{
			event->setComplete();
		}
	}
}

///Returns true if the caller can go ahead and close up shop.
bool MainWindow::checkPackageModifiedBeforeClosing()
{
	if(_savingForClose)
		return false; //Come on user, be patient!

	if(!_package->isModified())
		return true;

	switch(MessageForwarder::showSaveDiscardCancel(tr("%1 has been modified").arg(currentFileUserReadable()), tr("Would you like to save your changes?")))
	{
	case MessageForwarder::DialogResponse::Save:
	{
		FileEvent * saveEvent = _fileMenu->save();

		if(saveEvent->isCompleted())	return saveEvent->isSuccessful();
		else							_savingForClose = true;
	}
	[[fallthrough]];

	case MessageForwarder::DialogResponse::Cancel:			return false;

	default:												[[fallthrough]];
	case MessageForwarder::DialogResponse::Discard:			
	{
		FileEvent::removeAutoSaveIfItExists();	
		return true;
	}
	}
}

void MainWindow::closeVariablesPage()
{
	_columnModel->setVisible(false);
}

void MainWindow::fileEventRequestFinalize(FileEvent *event)
{
	hideProgress(event->isTmp() && event->operation() == FileEvent::FileSave);
	
	if (event->operation() == FileEvent::FileNew)
	{
	}
	else if (event->operation() == FileEvent::FileOpen)
	{
		if (event->isSuccessful())
		{
			populateUIfromDataSet(event->type() == Utils::FileType::jasp);
			if (_batchRunning)
				_package->dataSet()->setDataFileSynch(false);

			if(event->type() != Utils::FileType::jasp && _fileMenu->getCurrentFileType() == Utils::FileType::jasp)
				_package->setModified(true); //These data were added to the .jasp file that is open
			else
				_package->setCurrentFile(event->path());

			if(_package->currentFile().startsWith(AppDirs::autoSaveDir()))
				_package->setModified(true); //Its autosaved after all

			if(event->osfPath() != "" && _package->currentFile() == event->path())
				_package->setFolder("OSF://" + event->osfPath()); //It is also set by setCurrentPath, but then we get some weirdlooking OSF path

			if (event->type() == Utils::FileType::jasp && !_batchRunning)
			{
				if(!_package->dataSet()->dataFilePath().empty() && !_package->isReadOnlyFile() && strncmp("http", _package->dataSet()->dataFilePath().c_str(), 4) != 0)
				{
					QString dataFilePath = QString::fromStdString(_package->dataSet()->dataFilePath());
					if (QFileInfo::exists(dataFilePath))
					{
						qint64 currentDataFileTimestamp = QFileInfo(dataFilePath).lastModified().toSecsSinceEpoch();
						if (currentDataFileTimestamp > _package->dataSet()->dataFileTimestamp())
						{
							//The data file changed while JASP was closed. That only leads to a reload
							//when the saved state has the synching on (the file leads): then offer to
							//reload it. A workspace saved with hand edits has the synching off *by
							//choice* - reopening it must not silently switch the synching back on
							//(nor re-import the file over those edits), exactly like DataSetSyncer::
							//fileChanged honours a synching that was switched off.
							if (_package->dataSet()->dataFileSynch())
							{
								setCheckAutomaticSync(true);
								_package->dataSet()->syncer().startFileSyncing(dataFilePath);
							}
						}
						else if (_package->dataSet()->dataFileSynch())
							//This workspace was saved while synching, but the watcher died with the previous
							//session and the file has not changed since. Re-arm it anyway, or the
							//Synchronisation button would (rightly) show "not synching" while the saved
							//state promises the data file is leading.
							_package->dataSet()->syncer().startFileSyncing(dataFilePath);
					}
					else
					{
						_package->dataSet()->setDataFile("");
					}
				}
				
				if(_package->dataSet()->databaseJson() != Json::nullValue)
					_package->dataSet()->syncer().startDatabaseSyncing(_package->dataSet()->databaseJson(), true);
			}
			else if(event->isDatabase())
				_package->dataSet()->syncer().startDatabaseSyncing(event->database(), false);

			if (resultXmlCompare::compareResults::theOne()->testMode())
			{				
				//Give it like 3secs to have the ribbon load and the engines to load the data
				QTimer::singleShot(3000, this, &MainWindow::startComparingResults);
			}
			else if(_reporter && !_reporter->isJaspFileNotDabaseOrSynching())
					emit exitSignal(12);
		}
		else
		{
			//A cancelled Open dialog must NOT reset the workspace: the user merely dismissed the dialog and expects their current
			//data/analyses to survive. A cancel from inside the loader itself (the csv preview, the encryption question) leaves the
			//workspace intact as well, so the same holds there. Only an unloaded workspace still on its empty placeholder dataset
			//is reset, so it returns to the welcome page just as before.
			//A failed open still has to reset the workspace since the loader already tore the workspace down.
			//Analyses that run without data survive though, and as long as there are some the welcome page stays hidden.
			if (!event->isCancelled() || !_package->hasDataSet() || !_package->isLoaded())
			{
				_package->reset();
				if (!_analysesAvailable)
					setWelcomePageVisible(true);
			}

			if (!event->isCancelled()) //The user knows they cancelled, no need to tell them it failed
			{
				if (!event->isSilent())
					MessageForwarder::showWarning(tr("Unable to open file because:\n%1").arg(event->message()));

				if (_batchRunning)
				{
					_batchResult.addError(tr("Unable to open template: %1").arg(event->message()));
					finishBatchRun();
				}
				else if (_openedUsingArgs) emit exitSignal(3);
			}
		}
	}
	else if (event->operation() == FileEvent::FileSave)
	{
		bool testingAndSaving = resultXmlCompare::compareResults::theOne()->testMode() && resultXmlCompare::compareResults::theOne()->shouldSave();

		if (event->isSuccessful())
		{
			if(!event->isTmp())
			{
				{ //Before changing the currentfile in DataSetPackage we first check this was a recovery file and if so delete it now. The user succesfully saved after all
					QFileInfo	curFileI	( _package->currentFile());
					bool		wasRecovery = curFileI.dir() == QDir(AppDirs::autoSaveDir());

					if(wasRecovery && curFileI.exists())
					{
						QFile removeRecoveryFile(curFileI.absoluteFilePath());
						if(!removeRecoveryFile.moveToTrash())
							removeRecoveryFile.remove();
					}
				}

				_package->setCurrentFile(event->path());
				if(event->osfPath() != "")
					_package->setFolder("OSF://" + event->osfPath()); //It is also set by setCurrentPath, but then we get some weirdlooking OSF path
	
				_package->setModified(false);
				
				FileEvent::removeAutoSaveIfItExists();	
	
				if(testingAndSaving)
					std::cerr << "Tested and saved " << event->path().toStdString() << " succesfully!" << std::endl;
	
				if(_savingForClose)
					emit exitSignal(0);
			}
			else
				_package->setModifiedAfterAutoSave(false);

		}
		else
		{
			if (!event->isCancelled() && !event->isSilent())
				MessageForwarder::showWarning(tr("Save failed"), tr("Unable to save file.\n\n%1").arg(event->message()));

			if(testingAndSaving)
				std::cerr << "Tested " << event->path().toStdString() << " but saving failed because of: " << event->message().toStdString() << std::endl;

			_savingForClose = false; //User should get to try again.
		}

		if(testingAndSaving)
			finishSavingComparedResults();
	}
	else if (event->operation() == FileEvent::FileClose)
	{
		if (event->isSuccessful())
		{

			setDataAvailable(false);
			setWelcomePageVisible(true);
			closeVariablesPage();

			_resultsJsInterface->resetResults();
			_analyses->setVisible(false);
			_analyses->clear();
			_package->dbDelete();
			_package->reset(true);
			_ribbonModel->showStatistics();
			_fileMenu->buttonsForEmptyWorkspace();
			_filterModel->reset();

			if(!_applicationExiting)
				_engineSync->cleanRestart();
			else
				emit exitSignal();
		}
		else
			_applicationExiting = false;

	}
	else if (event->operation() == FileEvent::FileExportResults)
	{
		if(!event->path().endsWith(".pdf", Qt::CaseInsensitive) && _preferences->currentThemeName() != "lightTheme")
			_resultsJsInterface->setThemeCss(_preferences->currentThemeName());
	}
	//FileSyncData completion is handled solely via AsyncLoader::syncCompleted -> DataSetSyncer::setSyncingResult
	//(see wireDataSetSync), which covers both the automatic and file-menu initiated syncs exactly once.
	//Routing it also through FileEvent::completed here would double-release the syncer's guard.
}




void MainWindow::populateUIfromDataSet(bool loadAnalyses)
{
	JASPTIMER_SCOPE(MainWindow::populateUIfromDataSet);
	bool errorFound = false;
	stringstream errorMsg;
	const bool hadWork = _package->isLoaded() || _analyses->count() > 0; //Then this adds a data set to what was already there

	_resultsJsInterface->setScrollAtAll(false);

	if (loadAnalyses)
		// hand the file's archive version to the analysis loader (do019Fix-style
		//threading) - it gates the one-time best-effort decode of legacy bare-prefix result
		//tokens in stored results trees.
		_analyses->loadAnalysesFromDatasetPackage(errorFound, errorMsg, _ribbonModel, _package->archiveVersion());

	if (_analyses->count() == 1 && !resultXmlCompare::compareResults::theOne()->testMode()) //I do not want to see QML forms in unit test mode to make sure stuff breaks when options are changed
		(*_analyses)[0]->expandAnalysis(); //Show options for only analysis

	bool hasAnalyses = _analyses->count() > 0;

	hideProgress();
	setWelcomePageVisible(false);
	
	setDataAvailable(_package->dataSet() && (_package->dataSet()->rowCount() > 0 && _package->dataSet()->columnCount() > 0));

	_analyses->setVisible(hasAnalyses && !resultXmlCompare::compareResults::theOne()->testMode());

	if (_package->warningMessage() != "")	MessageForwarder::showWarning(_package->warningMessage());
	else if (errorFound)
	{
		if (_batchRunning) _batchResult.addError(tq(errorMsg.str()));
		else MessageForwarder::showWarning(errorMsg.str());
	}

	_package->setLoaded(true);
	checkUsedModules();
	
	_resultsJsInterface->setScrollAtAll(true);

	if(!hadWork) //Changes that were already there are still not saved
		_package->setModified(false);
}

void MainWindow::checkUsedModules()
{
	_analyses->applyToAll([&](Analysis * analysis)
	{
		if(_ribbonModel->isModuleName(analysis->module()))
			_ribbonModel->ribbonButtonModel(analysis->module())->setEnabled(true);
	});
}

void MainWindow::qmlLoaded()
{
	Log::log() << "MainWindow::qmlLoaded()" << std::endl;
	emit qmlLoadedChanged();

	QTimer::singleShot(0, this, [this]()
	{
		//Never in test/batch modes: the editing tests drive a real MainWindow with QML and
		//would hang on the modal dialog until their timeout kills the whole test run.
		if(_batchRunning || backendlessTestMode() || noEngineTestMode()
		 || resultXmlCompare::compareResults::theOne()->testMode()
		 || QCoreApplication::applicationName() == "JASPTest")
			return;

		offerOldModulesCleanup();
	});

	if(!_openOnLoadDbJson.isNull())
		QTimer::singleShot(0, this, &MainWindow::_openDbJson);
}

void MainWindow::offerOldModulesCleanup()
{
	//1.0 moved the user-modules dir to a version-scoped folder (Modules/<minCompatVersion>/):
	//modules installed by an older JASP live directly under Modules/ and are NOT compatible
	//with this build (different R, different bundles). They are deliberately not migrated -
	//but silently leaving them on disk is confusing, so offer to clean them up. The check
	//is self-cleaning: once removed (or never present) the question never comes back.
	const QString modulesRoot	= AppDirs::appData() + "/Modules/";
	const QString oldLibs		= modulesRoot + "module_libs";
	const QString oldManifests	= modulesRoot + "manifests";

	//Only the leftovers, never the version-scoped dirs of any JASP version (including this one).
	if(!QDir(oldLibs).exists() && !QDir(oldManifests).exists())
		return;

	const bool hasInstalledModules = QDir(oldLibs).exists() && !QDir(oldLibs).entryList(QDir::Dirs | QDir::NoDotAndDotDot).isEmpty();

	QMessageBox cleanupQuestion(QMessageBox::Question,
		tr("Modules from an older JASP version"),
		hasInstalledModules
			?	tr("This version of JASP keeps its modules in a new location, and modules installed with an older version are not compatible with it: they will have to be installed again from the module library.\n\nRemove the old installed modules from disk?")
			:	tr("This version of JASP keeps its modules in a new location. Leftover files from an older JASP version were found on disk.\n\nRemove them?"),
		QMessageBox::Yes | QMessageBox::No);

	if(cleanupQuestion.exec() != QMessageBox::Yes)
		return;

	std::error_code error;
	std::filesystem::remove_all(fq(oldLibs), error);
	std::error_code errorManifests;
	std::filesystem::remove_all(fq(oldManifests), errorManifests);

	if(error || errorManifests)
		Log::log() << "Removing old user modules failed: " << error.message() << " / " << errorManifests.message() << std::endl;
	else
		Log::log() << "Old user modules directory cleaned up at the user's request." << std::endl;
}

void MainWindow::_openDbJson()
{
	_fileMenu->open(_openOnLoadDbJson);
	_openOnLoadDbJson = Json::nullValue;
}

void MainWindow::openGitHubBugReport() const
{
	static bool alreadyOpened = false;

	if (alreadyOpened) return;
	alreadyOpened = true;

	bool	openGitHubUserRegistration = false,
			openBrowseFolder = false;

	if(!Settings::value(Settings::USER_HAS_GITHUB_ACCOUNT).toBool())
	{
		if(MessageForwarder::showYesNo(tr("Do you have a GitHub account?"), tr("To be able to report the bug you need to have a GitHub account, do you have such an account?")))
			Settings::setValue(Settings::USER_HAS_GITHUB_ACCOUNT, true);
		else
		{
			openGitHubUserRegistration = true;
			MessageForwarder::showWarning(tr("Join GitHub"),
				tr("We will open two pages for you in your webbrowser.\n"
				"The second will be the 'Join GitHub' page where you can register for an account with GitHub."
				"\n"
				"The first will be a login page that leads to a partly filled bug report after you sign in with your new GitHub account.\n\n"
				"Please fill in all missing information there."));
		}
	}

	std::stringstream systemInfo, debugInfo;

	try			{ systemInfo << "* JASP version: " << AppInfo::version.asString()	<< std::endl; }
	catch(...)	{ systemInfo << "* JASP version: ???" << std::endl; }

	try			{ systemInfo <<	"* OS name and version: " << QSysInfo::prettyProductName() << std::endl; }
	catch(...)	{ systemInfo << "* OS name and version: ???" << std::endl; }

	try			{ systemInfo << "* Commit used: " << AboutModel::commitUrl() << std::endl; }
	catch(...)	{ systemInfo << "Commit couldn't be found\n"; }

	try
	{
		if (!_preferences->logToFile())
			debugInfo << tr("No log files are available. To get more information, please turn logging on. For this: open the file menu (the blue hamburger button left top), navigate to Advanced Preferences and check the 'Log to file' checkbox.") << std::endl;
		else
		{
			QDir logDir(AppDirs::logDir());
			QFileInfoList files = logDir.entryInfoList(QDir::Files, QDir::Time);

			debugInfo << tr("Please drag and drop these log files into this issue: ") << std::endl;
			for (const QFileInfo& file : files)
			{
				debugInfo << "* " << file.fileName() << std::endl;
				if (file.fileName().contains("Desktop")) // The Engine log files are newer, the Desktop file is the oldest log file
					break;
			}
			debugInfo << std::endl;
			openBrowseFolder = true;
		}
	}
	catch(...)	{ debugInfo << "No Log files path found"; }

	try			{ debugInfo << "Debug information: " << _engineSync->currentStateForDebug() << std::endl; }
	catch(...)	{ debugInfo << "No debug information found"; }

	try
	{
		QString systemInfoStr	= QUrl::toPercentEncoding(tq(systemInfo.str())),
				debugInfoStr	= QUrl::toPercentEncoding(tq(debugInfo.str()));

		QString baseIssueUrl = "https://github.com/jasp-stats/jasp-issues/issues/new?template=crash-report.yml&title=JASP+crashed";

		QUrl issueUrl = baseIssueUrl + "&system-info=" + systemInfoStr + "&log=" + debugInfoStr;

		QDesktopServices::openUrl(issueUrl);

		if(openGitHubUserRegistration)
			QTimer::singleShot(0, []()
			{
				QDesktopServices::openUrl(QUrl("https://github.com/join"));
			});

		if(openBrowseFolder)
			showLogFolder();
	}
	catch(...)
	{
		MessageForwarder::showWarning(tr("GitHub couldn't be openend for you"), tr("Something went wrong with leading you to GitHub..\nYou can still report the bug by going to https://github.com/jasp-stats/jasp-issues/issues"));
	}
	
	emit exitSignal(1);
}

void MainWindow::fatalError()
{
	if (_batchRunning)
	{
		_batchResult.addError(tr("JASP internal error: %1").arg(_fatalError));
		finishBatchRun();
		return;
	}
	static bool exiting = false;

	if (exiting == false)
	{
		exiting = true;
		
		_engineSync->killProcessTimer();
		
		MessageForwarder::DialogResponse response = MessageForwarder::showYesNoCancel(
					tr("Error"), 
					tr("JASP has experienced an unexpected internal error:\n%1").arg(_fatalError) + "\n\n" +
					tr("JASP had a serious error and cannot calculate anymore.\n\nWe would be grateful if you could report this error to the JASP team."), 
					tr("Report"), tr("Salvage"), tr("Exit"), QMessageBox::Icon::Critical);
		
		switch(response)
		{
		case MessageForwarder::DialogResponse::Yes:
			openGitHubBugReport();
			break;
			
		case MessageForwarder::DialogResponse::Cancel:
			exit(2);
			break;
			
		default:
			break;
		}

		MessageForwarder::showWarning(tr("Salvaging"), tr("We're very sorry JASP has had a fatal error.\n"
														  "To allow you to salvage or recover something out of this mess JASP will stay partly functional.\n\n"
														  "You can for instance save your current workspace, or try changing a setting to perhaps prevent the problem next time.\n\n"
														  "Analyses or computed columns and the like will not function anymore until you restart JASP."),
									  QMessageBox::Critical);
		
		
		_hadFatalError = true;
		emit hadFatalErrorChanged();
	}
}

void MainWindow::saveTextToFileHandler(const QString &filename, const QString &data)
{
	if (filename == "%PREVIEW%" || filename == "%EXPORT%")
	{
		_package->setAnalysesHTML(data);
		_package->setAnalysesHTMLReady();

		finishComparingResults();
	}
	else
	{
		QFile file(filename);
		if (!file.open(QIODevice::WriteOnly | QIODevice::Truncate))
		{
			Log::log() << "Cannot open file: " << file.fileName() << "with error: " << file.errorString() << std::endl;
			MessageForwarder::showWarning(tr("Export failed"), tr("The results could not be written to '%1': %2").arg(filename).arg(file.errorString()));
			return;
		}

		QTextStream stream(&file);

		stream << data;
		stream.flush();
		file.close();
	}
}

void MainWindow::analysesCountChangedHandler()
{
	setAnalysesAvailable(_analyses->count() > 0);
}

void MainWindow::setPackageModified()
{
	_package->setModified(true);
}

void MainWindow::analysisChangedDownstreamHandler(int id, QString options)
{
	Analysis *analysis = _analyses->get(id);
	if (analysis == nullptr)
		return;

	string utf8 = fq(options);

	Json::Value root;

	Json::Reader parser;
	parser.parse(utf8, root);

	// JSON->state goes through the controls, never through a direct mirror write.
	//Since the sidecar flip the run request is GENERATED from component state, so a bare
	//setBoundValues here would be written but never read - the downstream change would silently
	//vanish. parseOptions is the same applier the RPC analysis_run uses (bindTo walks the bound
	//controls; each write re-stamps and refreshes the mirror on the way). Without a form the
	//options park as pending JSON: setAnalysisUp applies them exactly once at attach.
	if (AnalysisForm * form = analysis->form())
	{
		Json::Value parsed;
		std::string errorMsg;

		if (!form->parseOptions(utf8, parsed, errorMsg) && !errorMsg.empty())
			Log::log() << "MainWindow::analysisChangedDownstreamHandler: options for analysis " << id
					   << " could not be applied: " << errorMsg << std::endl;
	}
	else
		analysis->setPendingOptions(root);	//pending-options parking only (no form to apply through yet)
}

bool MainWindow::startDataEditorHandler()
{
	setCheckAutomaticSync(false);
	QString dataFilePath = _package->dataSet() ? QString::fromStdString(_package->dataSet()->dataFilePath()) : QString();

	if (
			(dataFilePath.isEmpty() || _package->manualEdits())
			|| dataFilePath.startsWith("http")
			|| !QFileInfo::exists(dataFilePath)
			|| Utils::getFileSize(dataFilePath.toStdString()) == 0
			|| _package->isReadOnlyFile()
	)
	{
		//"Reload Data File" is only an honest offer when there actually is a local data file to reload
		//from; without one (no path, online, gone, empty or read-only) the user has to find or generate one.
		bool manualEditsMode =		_package->manualEdits()
								&&	!dataFilePath.isEmpty()
								&&	!dataFilePath.startsWith("http")
								&&	!_package->isReadOnlyFile()
								&&	QFileInfo::exists(dataFilePath)
								&&	Utils::getFileSize(dataFilePath.toStdString()) > 0;

		QString									message = tr("JASP was started without associated data file (csv, sav or ods file). But to edit the data, JASP starts a spreadsheet editor based on this file and synchronize the data when the file is saved. Does this data file exist already, or do you want to generate it?");
		if (dataFilePath.startsWith("http"))	message = tr("JASP was started with an online data file (csv, sav or ods file). But to edit the data, JASP needs this file on your computer. Does this data file also exist on your computer, or do you want to generate it?");
		else if (_package->isReadOnlyFile())	message = tr("JASP was started with a read-only data file (probably from the examples). But to edit the data, JASP needs to write to the data file. Does the same file also exist on your computer, or do you want to generate it?");
		else if (manualEditsMode)				message = tr("JASP has an associated data file, but you edited it. Would you like to reload from the associated data or generate a new file?");

		MessageForwarder::DialogResponse choice;

		if (manualEditsMode)
			choice = MessageForwarder::showYesNoCancel(tr("Start Spreadsheet Editor"), message, tr("Generate Data File"), tr("Reload Data File"));
		else
			choice = MessageForwarder::showYesNoCancel(tr("Start Spreadsheet Editor"), message, tr("Generate Data File"), tr("Find Data File"));

		if (choice != MessageForwarder::DialogResponse::Yes && choice != MessageForwarder::DialogResponse::No)
			return false;

		FileEvent	*	event				= nullptr;
		bool			startEditorAfter	= true;

		if (choice == MessageForwarder::DialogResponse::Yes)
		{
			QString	caption = "Generate Data File as CSV",
					filter = "CSV Files (*.csv)",
					name = windowTitle();

			Log::log() << "Currently startDataEditorHandler treats title as: " << name.toStdString() << std::endl;

			if (name.endsWith("*"))
			{
				name.truncate(name.length() - 1);
				name = name.replace('#', '_');
			}

			// Default to the shown dataset's dataFilePath if known, else use the window name
			std::string datasetDataFile = _package->dataSet() ? _package->dataSet()->dataFilePath() : "";
			if(!datasetDataFile.empty())
			{
				QFileInfo fi(tq(datasetDataFile));
				name = fi.dir().absoluteFilePath(fi.completeBaseName() + ".csv");
			}
			else
				name = QDir::current().absoluteFilePath(_package->name().replace('#', '_') + ".csv");

			dataFilePath = MessageForwarder::browseSaveFile(caption, name, filter);

			if (dataFilePath == "")
				return false;

			if (!dataFilePath.endsWith(".csv", Qt::CaseInsensitive))
				dataFilePath.append(".csv");

			event = new FileEvent(this, FileEvent::FileGenerateData);
		}
		else if (manualEditsMode)
		{
			//"Reload Data File": the data file is still there and unchanged, only the edits made by hand
			//made JASP diverge from it. So re-import that file, which throws those edits away, instead of
			//leaving the edited data on screen. The user asked for their data back, not for an editor.
			event				= new FileEvent(this, FileEvent::FileSyncData);
			startEditorAfter	= false;
			event->setDataSet(_package->dataSet());
		}
		else
		{
			QString caption = "Find Data File";
			//.mtw/.mpj/.mtp only show up in Enterprise (PRO) mode, like DataSetLoader::getImporter
			QString filter = "Data File (*.csv *.txt *.tsv *.sav *.ods *.xls *.xlsx *.rdata *.rds *.mwx *.mpx" + QString(AppInfo::proMode() ? " *.mtw *.mpj *.mtp" : "") + ")";

			dataFilePath = MessageForwarder::browseOpenFile(caption, "", filter);
			if (dataFilePath == "")
				return false;

			event = new FileEvent(this, FileEvent::FileSyncData);
			event->setDataSet(_package->dataSet());
		}

		event->setPath(dataFilePath);
		connect(event, &FileEvent::completed, this,	[this, event, startEditorAfter]()	{ startDataEditorEventCompleted(event, startEditorAfter); });
		event->starts();
	}
	else
		startDataEditor(dataFilePath);

	return true;
}

void MainWindow::clearModulesFoldersUser()
{
	if(!MessageForwarder::showYesNo(tr("Clean user installed modules and pkgs"), tr("Cleaning up your modules and packages will make sure you only use those bundled with JASP. \n\nMake sure to restart JASP afterwards!"), tr("Clean"), tr("Cancel")))
		return;
	
	delete _engineSync;
	_engineSync = nullptr;
	
	QDir	renvroot(AppDirs::renvRootLocation()),
			usermods(AppDirs::userModulesDir());
	
	if(renvroot.exists())	renvroot.removeRecursively();
	if(usermods.exists())	usermods.removeRecursively();

#ifdef __APPLE__
	QDir devModPatchDir(AppDirs::devModulePatchDir());
	if(devModPatchDir.exists())	devModPatchDir.removeRecursively();
#endif

}

/* the following does not seem to work: the new process crashes immediately... 
void MainWindow::restartJASP()
{
	MainWindow::startDetached(QCoreApplication::applicationFilePath());
	QApplication::quit();
}*/

void MainWindow::showAbout()
{
	_aboutModel->setVisible(true);
}

void MainWindow::showContact()
{
#ifndef PRO
	// Community-build lockdown: the Contact window points at the public
	// jasp-stats.org channels there. In PRO it carries the client's own
	// JASP Services tracker links (settings-driven URLs) and stays open.
	if (!externalLinksEnabled())
		return;
#endif

	// No tracker configured: with all three contact URLs explicitly empty
	// the window would be nothing but dead links, so treat it as unavailable.
	if (	Settings::value(Settings::CONTACT_URL_FEATURES).toString().isEmpty()
		&&	Settings::value(Settings::CONTACT_URL_BUGS).toString().isEmpty()
		&&	Settings::value(Settings::CONTACT_URL_CRASH_REPORT).toString().isEmpty())
		return;

	setContactVisible(true);
}

void MainWindow::showCommunity()
{
	if (!externalLinksEnabled())
		return;

	setCommunityVisible(true);
}

void MainWindow::startDataEditorEventCompleted(FileEvent* event, bool startEditor)
{
	Log::log() << "[MainWindow::startDataEditorEventCompleted] START: event->isSuccessful()=" << event->isSuccessful() << ", event->path()=" << event->path().toStdString() << std::endl;
	hideProgress();

	if (event->isSuccessful())
	{
		Log::log() << "[MainWindow::startDataEditorEventCompleted] Event successful, updating dataset" << std::endl;
		//Stamp the file's mtime together with the path: the data matches this file as it is right now
		//(it was just generated from this dataset, or just imported from it), and a later
		//startFileSyncing (setSyncFile below) must not read a stale timestamp as "the file changed
		//since the last sync" and re-import what this dataset already holds.
		_package->dataSet()->setDataFile(event->path().toStdString(), QFileInfo(event->path()).lastModified().toSecsSinceEpoch());
		Log::log() << "[MainWindow::startDataEditorEventCompleted] Dataset file set to: " << event->path().toStdString() << std::endl;
		_package->setFileReadOnly(false);
        _fileMenu->setSyncFile(event);
		_package->setModified(true);
		if(!startEditor)
			Log::log() << "[MainWindow::startDataEditorEventCompleted] Not starting the data editor" << std::endl;
		else
		{
			Log::log() << "[MainWindow::startDataEditorEventCompleted] Calling startDataEditor" << std::endl;
			startDataEditor(event->path());
			Log::log() << "[MainWindow::startDataEditorEventCompleted] startDataEditor returned" << std::endl;
		}
	}
	else
	{
		Log::log() << "[MainWindow::startDataEditorEventCompleted] Event NOT successful" << std::endl;
	}
	Log::log() << "[MainWindow::startDataEditorEventCompleted] END" << std::endl;
}


void MainWindow::startDataEditor(QString path)
{
	QFileInfo fileInfo(path);

#ifdef __linux__
	//Linux means flatpak, which doesn't support launching a random binary
#else

	bool useDefaultSpreadsheetEditor = Settings::value(Settings::USE_DEFAULT_SPREADSHEET_EDITOR).toBool();
	QString appname = Settings::value(Settings::SPREADSHEET_EDITOR_NAME).toString();

	if (appname.isEmpty())
		useDefaultSpreadsheetEditor = true;

	if (!useDefaultSpreadsheetEditor)
	{
		QStringList args;
#ifdef __APPLE__
		args = {"-a", appname, path};
		appname = "open";
#else
		args = {path};
#endif
		if (!MainWindow::startDetached(appname, args))
			MessageForwarder::showWarning(tr("Start Editor"), tr("Unable to start the editor : %1. Please check your editor settings in the preference menu.").arg(appname));
	}
	else
#endif
		if (!QDesktopServices::openUrl(QUrl::fromLocalFile(path)))
		{
			if (fileInfo.suffix().compare("csv", Qt::CaseInsensitive) == 0)
				MessageForwarder::showWarning(tr("Start Spreadsheet Editor"), tr("No default spreadsheet editor for file %1. Use Preferences to set the right editor.").arg(fileInfo.fileName()));
			else
			{
				QString message = tr("No default spreadsheet editor for file %1. Do you want to export the data into a CSV file and start the default spreadsheet editor for this CSV file?").arg(fileInfo.fileName());
				if (MessageForwarder::showYesNo(tr("Start Spreadsheet Editor"), message, tr("Generate Data File as CSV"), tr("Cancel")))
				{
					QString	caption = tr("Generate Data File as CSV"),
							filter = "CSV Files (*.csv)",
							name = fileInfo.baseName() + ".csv";

					path = MessageForwarder::browseSaveFile(caption, name, filter);

					if (path == "")
						return;

					if (!path.endsWith(".csv", Qt::CaseInsensitive))
						path.append(".csv");

					FileEvent *event = new FileEvent(this, FileEvent::FileGenerateData);
                    event->setPath(path);
                    connect(event, &FileEvent::completed, this,	 [this, event]() { startDataEditorEventCompleted(event); });
					event->starts();
				}
			}
		}
}

void MainWindow::showProgress()
{
	_fileMenu->setVisible(false);

	setProgressBarVisible(true);
}

void MainWindow::hideProgress(bool wasAutoSave)
{
	setProgressBarVisible(false, wasAutoSave);
}


void MainWindow::setProgressStatus(QString status, int progress)
{
	setProgressBarStatus(status);
	setProgressBarProgress(progress);
}

void MainWindow::testLoadedJaspFile(int timeOut, bool save)
{
	Log::log() << "Enabling testmode for JASP with a timeout of " << timeOut << " minutes!" << std::endl;
	resultXmlCompare::compareResults::theOne()->enableTestMode();

	if(save)
		resultXmlCompare::compareResults::theOne()->enableSaving();

	QTimer::singleShot(60000 * timeOut, this, &MainWindow::unitTestTimeOut);
}

void MainWindow::reportHere(QString dir)
{
	_reporter = new Reporter(this, dir);
}

void MainWindow::unitTestTimeOut()
{
	//If we are showing the user whatever went wrong we shouldnt close JASP automatically because it could get confusing
	if(resultXmlCompare::compareResults::theOne()->analysisHadError())
		return;

	std::cerr << "Time out for unit test!" << std::endl;
	emit exitSignal(3);
}

void MainWindow::startComparingResults()
{
	if (resultXmlCompare::compareResults::theOne()->testMode())
	{
		_analyses->refreshAllAnalyses();
		resultXmlCompare::compareResults::theOne()->setRefreshCalled();
	}
}



void MainWindow::analysesForComparingDoneAlready()
{
	if(	resultXmlCompare::compareResults::theOne()->testMode()		&& 
		resultXmlCompare::compareResults::theOne()->refreshed()		&&
		_analyses->allFinished()									)
		{
			_resultsJsInterface->exportPreviewHTML();
			resultXmlCompare::compareResults::theOne()->setExportCalled();
		}
}

void MainWindow::finishComparingResults()
{
	if(resultXmlCompare::compareResults::theOne()->testMode() && resultXmlCompare::compareResults::theOne()->exportCalled() && !resultXmlCompare::compareResults::theOne()->comparedAlready())
	{
		QString resultHtml = _package->analysesHTML();
		resultXmlCompare::compareResults::theOne()->setRefreshResult(resultHtml);

		resultXmlCompare::compareResults::theOne()->compare();

		if(resultXmlCompare::compareResults::theOne()->shouldSave())
		{
			if(resultXmlCompare::compareResults::theOne()->checkForAnalysisError())
			{
				MessageForwarder::showWarning("Error in an analysis", "At least one of the analyses loaded for testing and saving had an error, please check what is going on.\n\nIf you are running a recursive unittest it will continue with the rest of the data library once this JASP is manually closed.");
			}
			else
				emit saveJaspFile();
		}
		else
			emit exitSignal(resultXmlCompare::compareResults::theOne()->compareSucces() ? 0 : 1);
	}
}

void MainWindow::finishSavingComparedResults()
{
	if(resultXmlCompare::compareResults::theOne()->testMode() && resultXmlCompare::compareResults::theOne()->shouldSave())
	{
		emit exitSignal(resultXmlCompare::compareResults::theOne()->compareSucces() ? 0 : 1);
	}
}

void MainWindow::saveJaspFileHandler()
{
	FileEvent * saveEvent = new FileEvent(this, FileEvent::FileSave);
	saveEvent->setPath(resultXmlCompare::compareResults::theOne()->filePath());
	saveEvent->starts();
}

void MainWindow::saveTmpFileHandler()
{
	if (JASPExporter::isSaveInProgress())
		return;

	FileEvent * saveEvent = new FileEvent(this, FileEvent::FileSave);
	saveEvent->setTmp(true);
	saveEvent->starts();
}

bool MainWindow::enginesInitializing()
{
	return _engineSync->allEnginesInitializing();
}

void MainWindow::setProgressBarVisible(bool progressBarVisible, bool wasAutoSave)
{
	if(_progressBarVisible == progressBarVisible)
		return; 
	
	const int64_t	minimumShow	 = 1000; //Is this long enough?
	
	static int64_t lastShownMs = -1;
	
	if(progressBarVisible)
	{
		_progressBarTimer->stop();
		lastShownMs = Utils::currentMillis();
		_setProgressBarVisible(true);
	}
	else
	{
		int64_t diff = lastShownMs == -1 ? -1 : Utils::currentMillis() - lastShownMs;
		
		
		if(!wasAutoSave || lastShownMs == -1 || diff >= minimumShow)
			_setProgressBarVisible(false);
		else
		{
			_progressBarTimer->setInterval(minimumShow-diff);
			_progressBarTimer->start();
			//lastShownMs = -1;
		}
	}
	
	
}

void MainWindow::_setProgressBarVisible(bool progressBarVisible)
{
	if (_progressBarVisible == progressBarVisible)
		return;

	_progressBarVisible = progressBarVisible;
	emit progressBarVisibleChanged(_progressBarVisible);
}

void MainWindow::setProgressBarProgress(int progressBarProgress)
{
	if (_progressBarProgress == progressBarProgress)
		return;

	_progressBarProgress = progressBarProgress;
	emit progressBarProgressChanged(_progressBarProgress);
}

void MainWindow::setProgressBarStatus(QString progressBarStatus)
{
	if (_progressBarStatus == progressBarStatus)
		return;

	_progressBarStatus = progressBarStatus;
	emit progressBarStatusChanged(_progressBarStatus);
}

void MainWindow::removeAnalysis(Analysis *analysis)
{
	_analyses->removeAnalysis(analysis);
	_resultsJsInterface->removeAnalysis(analysis);
}

void MainWindow::removeAllAnalyses()
{
	if (MessageForwarder::showYesNo(tr("Remove All Analyses"), tr("Do you really want to remove all analyses?")))
	{
		_resultsJsInterface->removeAnalyses();
		_analyses->clear();
	}
}

void MainWindow::analysisAdded(Analysis *)
{
	if (!_package->isLoaded())
		_package->setHasAnalysesWithoutData();
	setWelcomePageVisible(false);
}

void MainWindow::setScreenPPI(int screenPPI)
{
	if (_screenPPI == screenPPI)
		return;

	_screenPPI = screenPPI;
	emit screenPPIChanged(_screenPPI);
}


void MainWindow::setDataAvailable(bool dataAvailable)
{
	if (_dataAvailable == dataAvailable)
		return;

	_dataAvailable = dataAvailable;
	emit dataAvailableChanged(_dataAvailable);
}

void MainWindow::setAnalysesAvailable(bool analysesAvailable)
{
	Log::log() << "MainWindow::setAnalysesAvailable(" << (analysesAvailable ? "true" : "false") << ")" << std::endl;

	if (_analysesAvailable == analysesAvailable)
		return;

	_analysesAvailable = analysesAvailable;
	emit analysesAvailableChanged(_analysesAvailable);

	if(!_analysesAvailable && !_package->isLoaded())
	{
		_package->setModified(false);
		setWelcomePageVisible(true);
	}
	else
		_package->setModified(true);

}

void MainWindow::resetQmlCache()
{
	_qml->clearComponentCache();
}

void MainWindow::makeAppleMenu()
{
#ifdef __APPLE__
	//see https://doc.qt.io/qt-5/qmenubar.html#qmenubar-as-a-global-menu-bar
	QMenuBar	*appleMenuBar	= new QMenuBar(0);
	QMenu		*quitMenu		= appleMenuBar->addMenu("quit"),
				*aboutMenu		= appleMenuBar->addMenu("about.JASP"),
				*prefMenu		= appleMenuBar->addMenu("preferences");

	QAction		*macQuit		= new QAction("Quit JASP",				this),
				*macAbout		= new QAction("About JASP",				this),
				*macPreferences = new QAction("Preferences of JASP",	this);

	macQuit->setShortcut(Qt::Key_Close);

	macQuit->setMenuRole(			QAction::QuitRole);
	macAbout->setMenuRole(			QAction::AboutRole);
	macPreferences->setMenuRole(	QAction::PreferencesRole);

	connect(macQuit,		&QAction::triggered, macQuit,			[&](){ if(checkPackageModifiedBeforeClosing()) _application->quit(); });
	connect(macAbout,		&QAction::triggered, macAbout,			[&](){ showAbout(); });
	connect(macPreferences, &QAction::triggered, macPreferences,	[&](){ _fileMenu->showPreferences(); });

	quitMenu->addAction(macQuit);
	aboutMenu->addAction(macAbout);
	prefMenu->addAction(macPreferences);
#endif
}

void MainWindow::setWelcomePageVisible(bool welcomePageVisible)
{
	if (_welcomePageVisible == welcomePageVisible)
		return;

	_welcomePageVisible = welcomePageVisible;
	emit welcomePageVisibleChanged(_welcomePageVisible);
}

void MainWindow::setDownloadNewJASPUrl(QString downloadNewJASPUrl)
{
	if (_downloadNewJASPUrl == downloadNewJASPUrl)
		return;

	_downloadNewJASPUrl = downloadNewJASPUrl;
	emit downloadNewJASPUrlChanged(_downloadNewJASPUrl);
}

void MainWindow::setDataSetWindowVisible(bool dataSetWindowVisible)
{
	if (_dataSetWindowVisible == dataSetWindowVisible)
		return;

	_dataSetWindowVisible = dataSetWindowVisible;
	emit dataSetWindowVisibleChanged();
}

QQmlContext * MainWindow::giveRootQmlContext()
{
	return _qml->rootContext();
}

QString MainWindow::versionString()
{
	return	"JASP "
		+QString::fromStdString(AppInfo::version.asString(3)) //always show major.minor.patch, otherwise 1.0.0.0 would be minimized to "1"
#ifdef JASP_DEBUG
		+	"-Debug"
#endif
#ifdef __APPLE__
		+	" (" + QString::fromStdString(AppInfo::getArchLabel()) + ")"
#endif
			;
}

bool MainWindow::contactVisible() const
{
	return _contactVisible;
}

void MainWindow::setContactVisible(bool newContactVisible)
{
	if (_contactVisible == newContactVisible)
		return;
	_contactVisible = newContactVisible;
	emit contactVisibleChanged();
}

bool MainWindow::communityVisible() const
{
	return _communityVisible;
}

void MainWindow::setCommunityVisible(bool newCommunityVisible)
{
	if (_communityVisible == newCommunityVisible)
		return;
	_communityVisible = newCommunityVisible;
	emit communityVisibleChanged();
}


void MainWindow::loadModulesFromUserConfiguration(configState state)
{
	if(state == configState::FAIL)
		return;

	for(const QString& moduleName : *_jaspConfiguration->getAdditionalModules())
	{
		auto button = _ribbonModel->ribbonButtonModel(moduleName.toStdString());
		_ribbonModel->setModuleEnabled(_ribbonModel->ribbonButtonModelIndex(button), true);
	}

	// Apply OverrideCommon to refresh Common/Extra
	const QStringList* overrideCommon = _jaspConfiguration->getOverrideCommon();
	if(overrideCommon && !overrideCommon->isEmpty())
	{
		DynamicModules::dynMods()->refreshCommonModules(*overrideCommon);
	}
}


bool MainWindow::hadFatalError() const
{
	return _hadFatalError;
}

void MainWindow::setStartedForBatch(bool startedForBatch)
{
	//Set before loadQML(): unattended workers use a hidden window on the normal Qt platform.
	_startedForBatch = startedForBatch;
}

void MainWindow::configureBatchRun(int timeoutMinutes)
{
	MessageForwarder::setWarningHandler([this](const QString & title, const QString & message, bool error) {
		const QString diagnostic = title.isEmpty() ? message : title + ": " + message;
		if (error)
		{
			_batchResult.addError(diagnostic);
			QTimer::singleShot(0, this, [this]() { finishBatchRun(); });
		}
		else _batchResult.addWarning(diagnostic);
	});
	_waitingEventTimeoutTimer = new QTimer(this);
	_waitingEventTimeoutTimer->setSingleShot(true);
	connect(_waitingEventTimeoutTimer, &QTimer::timeout, this, &MainWindow::waitingEventTimedOut);
	_waitingEventTimeoutTimer->start(std::chrono::minutes(std::max(1, timeoutMinutes)));
}

void MainWindow::finishBatchRun()
{
	if (!_batchRunning) return;
	if (_waitingEventTimeoutTimer) _waitingEventTimeoutTimer->stop();
	if (_waitingEventStartTimer) _waitingEventStartTimer->stop();
	_batchWaitingForAnalyses = false;
	_waitingEvent = nullptr;
	for (QStringList * messages : {&_batchResult.errors, &_batchResult.warnings})
		for (QString & message : *messages)
			if (Qt::mightBeRichText(message)) message = QTextDocumentFragment::fromHtml(message).toPlainText();
	//Anything still holding an unterminated line on stdout (JASP's own logging prefixes one before
	//every message) would otherwise end up in front of the marker, so open a fresh line and write
	//the whole report in a single insertion.
	std::cout << ("\n" + _batchResult.serialize() + "\n").constData() << std::flush;
	_batchRunning = false;
	MessageForwarder::setWarningHandler({});
	if (!_batchKeepOpen) emit exitSignal(_batchResult.errors.isEmpty() ? 0 : 1);
}
