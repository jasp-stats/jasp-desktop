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

#ifndef MAINWIDGET_H
#define MAINWIDGET_H

#include <QSettings>
#include <QQmlApplicationEngine>
#include <QApplication>
#include <QFileSystemWatcher>

#include "analysis/analyses.h"
#include "analysisform.h"
#include "data/asyncloader.h"
#include "data/asyncloaderthread.h"
#include "data/columnsmodel.h"
#include "datasettablemodel.h"
#include "data/fileevent.h"
#include "batchresult.h"
#include "data/filtermodel.h"
#include "data/columnmodel.h"
#include "engine/enginesync.h"
#include "gui/aboutmodel.h"
#include "gui/encryptionsettingsmodel.h"
#include "models/columntypesmodel.h"
#include "gui/preferencesmodel.h"
#include "modules/ribbonmodelfiltered.h"
#include "modules/ribbonmodel.h"
#include "modules/modulelibrary.h"
#include "modules/upgrader/upgrader.h"
#include "jasptheme.h"
#include "results/ploteditormodel.h"
#include "results/resultsjsinterface.h"
#include "modules/ribbonmodeluncommon.h"
#include "results/resultmenumodel.h"
#include "utilities/helpmodel.h"
#include "utilities/messageforwarder.h"
#include "utilities/reporter.h"
#include "utilities/csvpreviewmodel.h"
#include "utilities/codepageswindows.h"
#include "widgets/filemenu/filemenu.h"
#include "data/workspacemodel.h"
#include "utilities/languagemodel.h"
#include "gui/jaspConfiguration/jaspconfiguration.h"
#include "rpc/jasprpcdispatcher.h"
#include "rpc/jasprpcserver.h"
#include "ai/aiBridge.h"
#include "gui/aiconfigmodel.h"

using namespace std;

using PlotEditor::PlotEditorModel;
using Modules::Upgrader;


class Application;
class AllHelp;
class QQuickWebEngineDownloadRequest;
class QTimer;
///
/// Not only the main window of the application but also the main class.
/// Instantiates relevant models and loads QML (see loadQml)
/// it also handles a variety of slots
/// Most of the connections are also created by this (in makeConnections)
class MainWindow : public QObject
{
	Q_OBJECT
	Q_PROPERTY(bool			progressBarVisible		READ progressBarVisible		WRITE setProgressBarVisible		NOTIFY progressBarVisibleChanged	)
	Q_PROPERTY(int			progressBarProgress		READ progressBarProgress	WRITE setProgressBarProgress	NOTIFY progressBarProgressChanged	)
	Q_PROPERTY(QString		progressBarStatus		READ progressBarStatus		WRITE setProgressBarStatus		NOTIFY progressBarStatusChanged		)
	Q_PROPERTY(QString		windowTitle				READ windowTitle											NOTIFY windowTitleChanged			)
	Q_PROPERTY(int			screenPPI				READ screenPPI				WRITE setScreenPPI				NOTIFY screenPPIChanged				)
	Q_PROPERTY(bool			dataAvailable			READ dataAvailable											NOTIFY dataAvailableChanged			)
	Q_PROPERTY(bool			analysesAvailable		READ analysesAvailable										NOTIFY analysesAvailableChanged		)
	Q_PROPERTY(bool			welcomePageVisible		READ welcomePageVisible		WRITE setWelcomePageVisible		NOTIFY welcomePageVisibleChanged	)
	Q_PROPERTY(QString		downloadNewJASPUrl		READ downloadNewJASPUrl		WRITE setDownloadNewJASPUrl		NOTIFY downloadNewJASPUrlChanged	)
	Q_PROPERTY(bool			externalLinksEnabled	READ externalLinksEnabled									CONSTANT							)
	Q_PROPERTY(bool			contactVisible			READ contactVisible			WRITE setContactVisible			NOTIFY contactVisibleChanged		)
	Q_PROPERTY(bool			communityVisible		READ communityVisible		WRITE setCommunityVisible		NOTIFY communityVisibleChanged		)
    Q_PROPERTY(bool			aiChatVisible			READ aiChatVisible          WRITE setAiChatVisible          NOTIFY aiChatVisibleChanged			)
	Q_PROPERTY(bool			chatWindowActive		READ chatWindowActive										NOTIFY chatWindowActiveChanged		)
	Q_PROPERTY(bool			dataSetWindowVisible	READ dataSetWindowVisible	WRITE setDataSetWindowVisible	NOTIFY dataSetWindowVisibleChanged	)
	Q_PROPERTY(QString		commUrl					READ commUrl												CONSTANT							)
	Q_PROPERTY(QString		commGold				READ commGold												CONSTANT							)
	Q_PROPERTY(QString		commSilver				READ commSilver												CONSTANT							)
	Q_PROPERTY(QString		commBronze				READ commBronze												CONSTANT							)
	Q_PROPERTY(QStringList	commThankYou			READ commThankYou											CONSTANT							)
	Q_PROPERTY(QString		commUrlMembers			READ commUrlMembers											CONSTANT							)
	Q_PROPERTY(QString		commHowToSupport		READ commHowToSupport										CONSTANT							)
	Q_PROPERTY(QString		contactUrlFeatures		READ contactUrlFeatures										CONSTANT							)
	Q_PROPERTY(QString		contactUrlBugs			READ contactUrlBugs											CONSTANT							)
	Q_PROPERTY(QString		contactText				READ contactText											NOTIFY contactTextChanged			)
	Q_PROPERTY(QString		questionsUrl			READ questionsUrl											CONSTANT							)
	Q_PROPERTY(QString		enterpriseSupportUrl	READ enterpriseSupportUrl									CONSTANT							)
	Q_PROPERTY(QString		howToUseUrl				READ howToUseUrl											CONSTANT							)
	Q_PROPERTY(QString		companyLogoUrl			READ companyLogoUrl											CONSTANT							)
	Q_PROPERTY(int			companyLogoHeight		READ companyLogoHeight										CONSTANT							)
	Q_PROPERTY(bool			hadFatalError			READ hadFatalError											NOTIFY hadFatalErrorChanged			)
	Q_PROPERTY(bool			startedForBatch			READ startedForBatch										CONSTANT							)

	friend class FileMenu;
	friend class TestAll; ///< drives the command-line open/synchronize chain through a real MainWindow
public:
	explicit MainWindow(Application *application, bool batchRun = false);
			~MainWindow() override;

	static MainWindow * singleton() { return _singleton; }

	/// Accessor used by AutostatReportManager to ensure the RPC server is listening.
	JaspRpcServer *		rpcServer() { return _rpcServer; }

	void				showNewData();

	void				open(const QString & mainFilePath, const QString & inputDataFile = "", const QString & exportFile = "", bool keepJASPOpen = false, bool save = false);
	void				open(const Json::Value & dbJson);
	void				checkForRecoveryFile();
	void				testLoadedJaspFile(int timeOut, bool save);
	void				reportHere(QString dir);

	bool				progressBarVisible()	const	{ return _progressBarVisible;	}
	int					progressBarProgress()	const	{ return _progressBarProgress;	}
	const QString &		progressBarStatus()		const	{ return _progressBarStatus;	}
	QString				windowTitle()			const;
	QString				currentFileUserReadable()			const;
	int					screenPPI()				const	{ return _screenPPI;			}
	bool				dataAvailable()			const	{ return _dataAvailable;		}
	bool				analysesAvailable()		const	{ return _analysesAvailable;	}
	bool				welcomePageVisible()	const	{ return _welcomePageVisible;	}
	bool				checkAutomaticSync()	const	{ return _checkAutomaticSync;	}
	bool				contactVisible()		const;
	bool				communityVisible()		const;
    bool				aiChatVisible()     const   {return _aiChatVisible; }
	bool				chatWindowActive()	const	{ return _chatWindowActive; }
	///< Session UI state: whether the DataSetWindow (dataset constructor / R code editor)
	///  is shown above the data table. Not persisted; toggled by the dataset tab button.
	bool				dataSetWindowVisible()	const	{ return _dataSetWindowVisible; }
	void				setDataSetWindowVisible(bool visible);
	QString				downloadNewJASPUrl()	const	{ return _downloadNewJASPUrl;	}
	const QStringList & commThankYou()			const;
	const QString &		commGold()				const;
	const QString &		commSilver()			const;
	const QString &		commBronze()			const;
	const QString 		commHowToSupport()		const;
	const QString 		commUrl()				const;
	const QString 		commUrlMembers()		const;
	/// Master switch for outward-facing community links and windows — see the
	/// `externalLinksEnabled` entry in settings.cpp for the exact scope.
	/// JASP Services links are deliberately exempt.
	bool				externalLinksEnabled()	const;
	const QString 		contactUrlBugs()		const;
	const QString 		contactUrlFeatures()	const;
	const QString 		contactUrlCrashReport()	const;
	const QString 		contactText()			const;
	/// 'Ask a question' link target — settings-driven (`questionsUrl`),
	/// overridable per client through forced.json / group policy.
	const QString		questionsUrl()			const;
	/// Enterprise Support follows externalLinksEnabled and hides when its URL
	/// is ""; the How to Use link is exempt from the switch and shows only
	/// when its URL is set.
	const QString		enterpriseSupportUrl()	const;
	const QString		howToUseUrl()			const;
	/// Resolved `companyLogoPath` setting: a file:// URL to the company logo
	/// (absolute path as-is; relative beside the exe / in Resources/, on macOS
	/// also in the bundle's ../Resources/), or "" when unset or the file is
	/// missing. Read once per launch.
	QString				companyLogoUrl()	const;
	/// `companyLogoHeight` setting (default 35), clamped to 0–200: base
	/// height of the welcome-page logo, scaled with the page.
	int					companyLogoHeight()	const;
	bool				startDetached(const QString & applicationPath, const QStringList & args) const; ///< Makes sure no pipes are connected
	bool				hadFatalError() const;

	bool				startedForBatch()					const	{ return _startedForBatch; }	///< whether this JASP was started to process a data file for another JASP, see setStartedForBatch()
	void				setStartedForBatch(bool startedForBatch);
	void                configureBatchRun(int timeoutMinutes);
	
public slots:
	void addNewDataSet();
	void addNewComputedDataSet(int dataSetType);
	void setImageBackgroundHandler(QString value);
	void plotPPIChangedHandler(int ppi, bool wasUserAction);
	void setProgressBarProgress(int progressBarProgress);
	void setProgressBarVisible(bool progressBarVisible, bool wasAutoSave = false);
	void setWelcomePageVisible(bool welcomePageVisible);
	void setProgressBarStatus(QString progressBarStatus);
	void setAnalysesAvailable(bool analysesAvailable);
	void setDataAvailable(bool dataAvailable);
	void setScreenPPI(int screenPPI);
	void setContactVisible(bool newContactVisible);
	void setCommunityVisible(bool newCommunityVisible);
	void onWorkspaceChanged();
	void setDefaultWorkspaceEmptyValues();
    void setAiChatVisible(bool visible) { if(_aiChatVisible != visible) { _aiChatVisible = visible; emit aiChatVisibleChanged(); } }

	void showRCommander();

	bool checkPackageModifiedBeforeClosing();
	bool startDataEditorHandler();
	void clearModulesFoldersUser();

	void showAbout();
	void showContact();
	void showCommunity();
	void fatalError();

	void saveKeyPressed();
	void saveAsKeyPressed();
	void openKeyPressed();
	void syncKeyPressed();
	void refreshKeyPressed();
	void zoomInKeyPressed();
	void zoomOutKeyPressed();
	void zoomResetKeyPressed();	
	void undo();
	void redo();
    bool openURLFile(QString fileURLPath);

	QObject * loadQmlData(QString data, QUrl url);

	QQmlContext * giveRootQmlContext();

	static QString	versionString();

	void	openFolderExternally(QDir folder) const;
	void	showLogFolder() const;

	void	setDownloadNewJASPUrl(QString downloadNewJASPUrl);

	void	showEnginesWindow(); //For debugging
	void	toggleChat();
	Q_INVOKABLE void	annotateAnalysis();
	void	checkChatWindowActive();
	void	setCheckAutomaticSync(bool check)									{  _checkAutomaticSync = check;	}
	void	openGitHubBugReport() const;
	void	reloadResults() const;
	void	updateShownFilterInQmlContext();
	void	_open(const QString & mainFilePath, const QString & inputDataFile, const QString & exportFile, bool keepJASPOpen, bool save);
	void	waitForAllAnalysesFinishedBeforeStartingEvent();
	void	_startWaitingEventIfAnalysesStillFinished();
	void	waitingEventTimedOut();

private slots:
	void _setProgressBarVisible(bool progressBarVisible);
	
private:
	void makeConnections();
	void initLog();
	void initQWidgetGUIParts();
	void startOnlineDataManager();
	void startDataEditor(QString path);
	void loadRibbonQML();
	void loadQML();


	void checkUsedModules();

	void packageChanged();
	void setPackageModified();
	bool closeRequestCheck(bool &isSaving);
	void saveTextToFileHandler(const QString &filename, const QString &data);

	void			removeAnalysis(Analysis *analysis);
	void			analysesCountChangedHandler();
	void			analysisChangedDownstreamHandler(int id, QString options);
	void			analysisSaveImageHandler(int id, QString options);
	void			webEngineDownloadRequested(QQuickWebEngineDownloadRequest * download);
	void			analysisEditImageHandler(int id, QString options);
	void			removeAnalysisRequestHandler(int id);
	Json::Value		getResultsMeta();
	const QString	commConcatter(QStringList listIn, const QString & name) const;

	void startComparingResults();
	void analysesForComparingDoneAlready();
	void finishComparingResults();
	void finishSavingComparedResults();

	bool enginesInitializing();
	void pauseEngines();
	void resumeEngines();

	void _openDbJson();
	void refreshPlotsHandler(bool askUserForRefresh = true);
	void checkEmptyWorkspace();
	void registerRpcHandlers();

signals:
	void saveJaspFile();
	void editImageCancelled(		int			id, QString name);
	void updateAnalysesUserData(	QString		userData);
	void runButtonTextChanged(		QString		runButtonText);
	void runButtonEnabledChanged(	bool		runButtonEnabled);
	void progressBarVisibleChanged(	bool		progressBarVisible);
	void progressBarProgressChanged(int			progressBarProgress);
	void progressBarStatusChanged(	QString		progressBarStatus);
	void dataPanelVisibleChanged(	bool		dataPanelVisible);
	void analysesVisibleChanged(	bool		analysesVisible);
	void windowTitleChanged();
	void screenPPIChanged(			int			screenPPI);
	void dataAvailableChanged(		bool		dataAvailable);
	void analysesAvailableChanged(	bool		analysesAvailable);
	void welcomePageVisibleChanged(	bool		welcomePageVisible);
	void downloadNewJASPUrlChanged	(QString	downloadNewJASPUrl);
	void closeWindows();
	void hideDataPanel();
	void exitSignal(				int			returnCode = 0) const;
	void contactVisibleChanged();
	void communityVisibleChanged();
	void contactTextChanged();
	void resizeData(int row, int col);
	void qmlLoadedChanged();
    void aiChatVisibleChanged();
	void chatWindowActiveChanged();

	void dataSetWindowVisibleChanged();
	void resetVariableTypes();
	void hadFatalErrorChanged();
	
private slots:
	void analysisResultsChangedHandler(Analysis* analysis);
	void analysisImageSavedHandler(Analysis* analysis);
	void removeAllAnalyses();

	void fileEventRequestHandler(FileEvent *event);
	void fileEventRequestFinalize(FileEvent *event);
	void populateUIfromDataSet(bool loadAnalyses = false);
	void startDataEditorEventCompleted(FileEvent *event, bool startEditor = true);
	void analysisAdded(Analysis *analysis);
	void resendResultsToWebEngine();

	void closeVariablesPage();
	void showProgress();
	void hideProgress(bool wasAutoSave = false);
	void setProgressStatus(QString status, int progress);
	void showAnalysis();

	bool checkDoSync();
	void unitTestTimeOut();
	void saveJaspFileHandler();
	void saveTmpFileHandler();
	void logToFileChanged(bool logToFile);
	void logRemoveSuperfluousFiles(int maxFilesToKeep);

	void resetQmlCache();
	void setCurrentJaspTheme();
	void onDataModeChanged(bool dataMode);
	void printQmlWarnings(const QList<QQmlError> &warnings);
	void setQmlImportPaths();
	void loadModulesFromUserConfiguration(configState state);

private:
	void _analysisSaveImageHandler(Analysis* analysis, QString options);
	void makeAppleMenu();
	void qmlLoaded();
	void offerOldModulesCleanup();  ///<offer to remove pre-1.0 user modules (incompatible, deliberately not migrated)
	void handleDeferredFileLoad();
	void checkForUpdates();

private:
	typedef std::map<Analysis*, AnalysisForm*> analysisFormMap;

	static MainWindow			*	_singleton;

	EngineSync					*	_engineSync				= nullptr;
	QQmlApplicationEngine		*	_qml					= nullptr;
	Analyses					*	_analyses				= nullptr;
	ResultsJsInterface			*	_resultsJsInterface		= nullptr;
	MessageForwarder			*	_msgForwarder			= nullptr;
	DataSetPackage				*	_package				= nullptr;
	DataSetTableModel			*	_datasetTableModel		= nullptr;
	ColumnsModel				*	_columnsModel			= nullptr;
	FilterModel					*	_filterModel			= nullptr;
	OnlineDataManager			*	_odm					= nullptr;
	DynamicModules				*	_dynamicModules			= nullptr;
	RibbonModel					*	_ribbonModel			= nullptr;
	RibbonModelFiltered			*	_ribbonModelFiltered	= nullptr;
	RibbonModelUncommon			*	_ribbonModelUncommon	= nullptr;
	Application					*	_application 			= nullptr;
	FileMenu					*	_fileMenu				= nullptr;
	HelpModel					*	_helpModel				= nullptr;
	AllHelp						*	_allHelp				= nullptr;
	AboutModel					*	_aboutModel				= nullptr;
	EncryptionSettingsModel		*	_encryptionModel		= nullptr;
	PreferencesModel			*	_preferences			= nullptr;
	ResultMenuModel				*	_resultMenuModel		= nullptr;
	LanguageModel				*	_languageModel			= nullptr;
	ColumnTypesModel			*	_columnTypesModel		= nullptr;
	ColumnModel					*	_columnModel			= nullptr;
	PlotEditorModel				*	_plotEditorModel		= nullptr;
	JaspTheme					*	_jaspTheme				= nullptr;
	Upgrader					*	_upgrader				= nullptr;
	Reporter					*	_reporter				= nullptr;
	CodePagesWindows			*	_windowsWorkaroundCPs	= nullptr;
	WorkspaceModel				*	_workspaceModel			= nullptr;
	JASPConfiguration			*   _jaspConfiguration      = nullptr;
	ModuleLibrary				*	_moduleLibrary			= nullptr;
	CsvPreviewModel				*	_csvPreviewModel		= nullptr;

	QSettings						_settings;

	int								_progressBarProgress,	//Runs from 0 to 100
									_screenPPI				= 1;

	QString							_fatalError				= "The engine crashed...",
									_progressBarStatus,
									_downloadNewJASPUrl		= "";
	Json::Value						_openOnLoadDbJson		= Json::nullValue;

	AsyncLoader					*	_loader					= nullptr;
	AsyncLoaderThread				_loaderThread;

	bool							_applicationExiting		= false,
									_openedUsingArgs		= false,
									_runButtonEnabled		= false,
									_progressBarVisible		= false,
									_dataAvailable			= false,
									_analysesAvailable		= false,
									_savingForClose			= false,
									_welcomePageVisible		= true,
									_checkAutomaticSync		= false,
									_contactVisible			= false,
									_communityVisible		= false,
                                    _hadFatalError			= false,
									 _aiChatVisible			= false,
									_chatWindowActive		= false,
									_dataSetWindowVisible	= false,
									_startedForBatch		= false;
	QFont							_defaultFont;
	QPointer<QWindow>				_chatWindow				= nullptr;
	QTimer					*		_progressBarTimer		= nullptr;
	JaspRpcDispatcher		*		_rpcDispatcher			= nullptr;
	JaspRpcServer			*		_rpcServer				= nullptr;
	AiBridge				*		_aiBridge				= nullptr;
	AIConfigModel			*		_aiConfigModel			= nullptr;

	// RPC async data-load job tracking
	struct RpcLoadJob
	{
		std::string	status;	// "running", "complete", "error"
		std::string	error;
		time_t		started	= 0;	//when the load was dispatched: a job whose FileEvent never completes would otherwise wedge "running" forever and block every later data_load
	};
	std::unordered_map<int, RpcLoadJob>	_rpcJobs;
	int									_nextRpcJobId = 1;
	FileEvent					*	_waitingEvent			= nullptr;
	QTimer						*	_waitingEventStartTimer		= nullptr; ///< debounces the start of a waiting event until the analyses have stopped changing status (see waitForAllAnalysesFinishedBeforeStartingEvent)
	QTimer						*	_waitingEventTimeoutTimer	= nullptr; ///< deadline for the whole batch worker, including import and export
	BatchResult _batchResult;
	bool _batchRunning = false, _batchKeepOpen = false, _batchWaitingForAnalyses = false;
	void finishBatchRun();
};

#endif // MAINWIDGET_H
