#ifndef PREFERENCESDIALOG_H
#define PREFERENCESDIALOG_H

#include <QObject>
#include <QFont>
#include <QVariantList>
#include "preferencesmodelbase.h"
#include "pdfdefinition.h"
#include "gui/aipersonamodel.h"
#include "gui/aiconfigmodel.h"

class JaspTheme;

///
/// Interface between QML and Settings, mostly templated functions to link through directly.
class PreferencesModel : public PreferencesModelBase
{
	Q_OBJECT

	Q_PROPERTY(bool			fixedDecimals			READ fixedDecimals				WRITE setFixedDecimals				NOTIFY fixedDecimalsChanged				)
	Q_PROPERTY(int			numDecimals				READ numDecimals				WRITE setNumDecimals				NOTIFY numDecimalsChanged				)
	Q_PROPERTY(bool			exactPValues			READ exactPValues				WRITE setExactPValues				NOTIFY exactPValuesChanged				)
	Q_PROPERTY(bool			normalizedNotation		READ normalizedNotation			WRITE setNormalizedNotation			NOTIFY normalizedNotationChanged		)
	Q_PROPERTY(bool			useDefaultEditor		READ useDefaultEditor			WRITE setUseDefaultEditor			NOTIFY useDefaultEditorChanged			)
	Q_PROPERTY(QString		customEditor			READ customEditor				WRITE setCustomEditor				NOTIFY customEditorChanged				)
	Q_PROPERTY(bool			useDefaultPPI			READ useDefaultPPI				WRITE setUseDefaultPPI				NOTIFY useDefaultPPIChanged				)
	Q_PROPERTY(int			customPPI				READ customPPI					WRITE setCustomPPI					NOTIFY customPPIChanged					)
	Q_PROPERTY(bool			whiteBackground			READ whiteBackground			WRITE setWhiteBackground			NOTIFY whiteBackgroundChanged			)
	Q_PROPERTY(QString		plotBackground			READ plotBackground				WRITE setPlotBackground				NOTIFY plotBackgroundChanged			)
	Q_PROPERTY(double		uiScale					READ uiScale					WRITE setUiScale					NOTIFY uiScaleChanged					)
	Q_PROPERTY(float		ribbonBarHeightScale	READ ribbonBarHeightScale		WRITE setRibbonBarHeightScale		NOTIFY ribbonBarHeightScaleChanged		)
	Q_PROPERTY(int			defaultPPI				READ defaultPPI					WRITE setDefaultPPI					NOTIFY defaultPPIChanged				)
	Q_PROPERTY(QString		directLibpathFolder		READ directLibpathFolder		WRITE setDirectLibpathFolder		NOTIFY directLibpathFolderChanged		)
	Q_PROPERTY(QString		directDevModName		READ directDevModName			WRITE setDirectDevModName			NOTIFY directDevModNameChanged			)
	Q_PROPERTY(bool			logToFile				READ logToFile					WRITE setLogToFile					NOTIFY logToFileChanged					)
	Q_PROPERTY(int			logFilesMax				READ logFilesMax				WRITE setLogFilesMax				NOTIFY logFilesMaxChanged				)
	Q_PROPERTY(int			maxFlickVelocity		READ maxFlickVelocity			WRITE setMaxFlickVelocity			NOTIFY maxFlickVelocityChanged			)
	Q_PROPERTY(bool			modulesRemember			READ modulesRemember			WRITE setModulesRemember			NOTIFY modulesRememberChanged			)
	Q_PROPERTY(QStringList	modulesRemembered		READ modulesRemembered			WRITE setModulesRemembered			NOTIFY modulesRememberedChanged			)
	Q_PROPERTY(bool			safeGraphics			READ safeGraphics				WRITE setSafeGraphics				NOTIFY safeGraphicsChanged				)
	Q_PROPERTY(QString		cranRepoURL				READ cranRepoURL				WRITE setCranRepoURL				NOTIFY cranRepoURLChanged				)
	Q_PROPERTY(QString		moduleLibraryURL		READ moduleLibraryURL			WRITE setModuleLibraryURL			NOTIFY moduleLibraryURLChanged			)
	Q_PROPERTY(bool			githubPatUseDefault		READ githubPatUseDefault		WRITE setGithubPatUseDefault		NOTIFY githubPatUseDefaultChanged		)
	Q_PROPERTY(QString		githubPatCustom			READ githubPatCustom			WRITE setGithubPatCustom			NOTIFY githubPatCustomChanged			)
	Q_PROPERTY(QString		interfaceFont			READ interfaceFont				WRITE setInterfaceFont				NOTIFY interfaceFontChanged				)
	Q_PROPERTY(QString		codeFont				READ codeFont					WRITE setCodeFont					NOTIFY codeFontChanged					)
	Q_PROPERTY(QString		resultFont				READ resultFont					WRITE setResultFont					NOTIFY resultFontChanged				)
	Q_PROPERTY(QString		currentThemeName		READ currentThemeName			WRITE setCurrentThemeName			NOTIFY currentThemeNameChanged			)
	Q_PROPERTY(bool			useNativeFileDialog		READ useNativeFileDialog		WRITE setUseNativeFileDialog		NOTIFY useNativeFileDialogChanged		)
	Q_PROPERTY(bool			disableAnimations		READ disableAnimations			WRITE setDisableAnimations			NOTIFY disableAnimationsChanged			)
	Q_PROPERTY(bool			generateMarkdown		READ generateMarkdown			WRITE setGenerateMarkdown			NOTIFY generateMarkdownChanged			)
	Q_PROPERTY(QStringList	emptyValues				READ emptyValues													NOTIFY emptyValuesChanged				)
	Q_PROPERTY(int			plotPPI					READ plotPPI														NOTIFY plotPPIPropChanged				)
	Q_PROPERTY(QString		languageCode			READ languageCode													NOTIFY languageCodeChanged				)
	Q_PROPERTY(QStringList	allCodeFonts			READ allCodeFonts				CONSTANT																	)
	Q_PROPERTY(QString		defaultInterfaceFont	READ defaultInterfaceFont		CONSTANT																	)
	Q_PROPERTY(QString		defaultCodeFont			READ defaultCodeFont			CONSTANT																	)
	Q_PROPERTY(QString		defaultResultFont		READ defaultResultFont			CONSTANT																	)
	Q_PROPERTY(QStringList	allInterfaceFonts		READ allInterfaceFonts			CONSTANT																	)
	Q_PROPERTY(QStringList	allResultFonts			READ allResultFonts				CONSTANT																	)
	Q_PROPERTY(int			maxEngines				READ maxEngines					WRITE setMaxEngines					NOTIFY maxEnginesChanged				)
	Q_PROPERTY(int			maxEnginesAdmin			READ maxEnginesAdmin												NOTIFY maxEnginesAdminChanged			)
	Q_PROPERTY(bool			windowsNoBomNative		READ windowsNoBomNative			WRITE setWindowsNoBomNative			NOTIFY windowsNoBomNativeChanged		)
	Q_PROPERTY(int			windowsChosenCodePage	READ windowsChosenCodePage		WRITE setWindowsChosenCodePage		NOTIFY windowsChosenCodePageChanged		)
	Q_PROPERTY(bool			dbShowWarning			READ dbShowWarning				WRITE setDbShowWarning				NOTIFY dbShowWarningChanged				)
	Q_PROPERTY(bool			askRecoveryFiles		READ askRecoveryFiles			WRITE setAskRecoveryFiles			NOTIFY askRecoveryFilesChanged			)
	Q_PROPERTY(QString		dataLabelNA				READ dataLabelNA				WRITE setDataLabelNA				NOTIFY dataLabelNAChanged				)
	Q_PROPERTY(bool			guiQtTextRender			READ guiQtTextRender			WRITE setGuiQtTextRender			NOTIFY guiQtTextRenderChanged			)
	Q_PROPERTY(bool			showAllROptions			READ showAllROptions			WRITE setShowAllROptions			NOTIFY showAllROptionsChanged			)
	Q_PROPERTY(bool			showRSyntaxInResults	READ showRSyntaxInResults		WRITE setShowRSyntaxInResults		NOTIFY showRSyntaxInResultsChanged		)
	Q_PROPERTY(bool			ALTNavModeActive		READ ALTNavModeActive			WRITE setALTNavModeActive			NOTIFY ALTNavModeActiveChanged			)
	Q_PROPERTY(bool			orderByValueByDefault	READ orderByValueByDefault		WRITE setOrderByValueByDefault		NOTIFY orderByValueByDefaultChanged		)
	Q_PROPERTY(bool			checkUpdatesAskUser		READ checkUpdatesAskUser		WRITE setCheckUpdatesAskUser		NOTIFY checkUpdatesAskUserChanged		)
	Q_PROPERTY(bool			checkUpdates			READ checkUpdates			WRITE setCheckUpdates				NOTIFY checkUpdatesChanged			)
	Q_PROPERTY(bool			moduleStoreEnabled		READ moduleStoreEnabled			WRITE setModuleStoreEnabled			NOTIFY moduleStoreEnabledChanged			)
	Q_PROPERTY(int			maxScaleLevels			READ maxScaleLevels				WRITE setMaxScaleLevels				NOTIFY maxScaleLevelsChanged			)
	Q_PROPERTY(QVariantList	pdfPageSizeModel		READ pdfPageSizeModel			CONSTANT																	)
	Q_PROPERTY(int			pdfPageSize				READ pdfPageSize				WRITE setPdfPageSize				NOTIFY pdfPageSizeChanged				)
	Q_PROPERTY(bool			pdfLandscape			READ pdfLandscape				WRITE setPdfLandscape				NOTIFY pdfLandscapeChanged				)
	Q_PROPERTY(bool			engineSandbox			READ engineSandbox				WRITE setEngineSandbox				NOTIFY engineSandboxChanged				)
	Q_PROPERTY(QString		engineSandboxDir		READ engineSandboxDir			WRITE setEngineSandboxDir		NOTIFY engineSandboxDirChanged		)
	Q_PROPERTY(QString		sandboxState			READ sandboxState													NOTIFY sandboxStatusChanged				)
	Q_PROPERTY(QString		sandboxBackend			READ sandboxBackend													NOTIFY sandboxStatusChanged				)
	Q_PROPERTY(QString		sandboxReason			READ sandboxReason													NOTIFY sandboxStatusChanged				)
	Q_PROPERTY(QString		sandboxStatusSummary	READ sandboxStatusSummary											NOTIFY sandboxStatusChanged				)
	Q_PROPERTY(QString 		localConfigurationPATH 	READ localConfigurationPATH		WRITE setLocalConfigurationPATH		NOTIFY localConfigurationPATHChanged	)
	Q_PROPERTY(bool 		remoteConfiguration 	READ remoteConfiguration		WRITE setRemoteConfiguration		NOTIFY remoteConfigurationChanged		)
	Q_PROPERTY(QString		remoteConfigurationURL	READ remoteConfigurationURL		WRITE setRemoteConfigurationURL		NOTIFY remoteConfigurationURLChanged	)
	Q_PROPERTY(bool			useConfigurationFile	READ useConfigurationFile		WRITE setUseConfigurationFile		NOTIFY useConfigurationFileChanged		)
	Q_PROPERTY(bool			startMaximized			READ startMaximized				WRITE setStartMaximized				NOTIFY startMaximizedChanged			)
	Q_PROPERTY(bool			storeStateEtc			READ storeStateEtc				WRITE setStoreStateEtc				NOTIFY storeStateEtcChanged				)
	Q_PROPERTY(bool			showInteractiveDefault	READ showInteractiveDefault		WRITE setShowInteractiveDefault		NOTIFY showInteractiveDefaultChanged	)
	Q_PROPERTY(int			autoSaveIntervalSec		READ autoSaveIntervalSec		WRITE setAutoSaveIntervalSec		NOTIFY autoSaveIntervalSecChanged		)
	Q_PROPERTY(bool			autoSaveAtAll			READ autoSaveAtAll				WRITE setAutoSaveAtAll				NOTIFY autoSaveAtAllChanged				)
	Q_PROPERTY(QString		aiCommonSystemPrompt	READ aiCommonSystemPrompt		WRITE setAiCommonSystemPrompt		NOTIFY aiCommonSystemPromptChanged		)
	Q_PROPERTY(bool			aiCommonSystemPromptUseCustom	READ aiCommonSystemPromptUseCustom		WRITE setAiCommonSystemPromptUseCustom		NOTIFY aiCommonSystemPromptUseCustomChanged		)
	Q_PROPERTY(bool			aiEnabled				READ aiEnabled					WRITE setAiEnabled					NOTIFY aiEnabledChanged					)
	Q_PROPERTY(bool			aiAnnotationUseCustom	READ aiAnnotationUseCustom		WRITE setAiAnnotationUseCustom		NOTIFY aiAnnotationUseCustomChanged		)
	Q_PROPERTY(QString		aiAnnotationPrompt		READ aiAnnotationPrompt			WRITE setAiAnnotationPrompt			NOTIFY aiAnnotationPromptChanged		)
	Q_PROPERTY(QString		aiUserAvatar			READ aiUserAvatar				WRITE setAiUserAvatar				NOTIFY aiUserAvatarChanged				)
	Q_PROPERTY(QObject*		aiPersonaModel			READ aiPersonaModel													CONSTANT								)
	Q_PROPERTY(QObject*		aiConfigModel			READ aiConfigModel													CONSTANT								)
	Q_PROPERTY(bool			onboardingCompleted		READ onboardingCompleted		WRITE setOnboardingCompleted		NOTIFY onboardingCompletedChanged		)
	Q_PROPERTY(int			onboardingStep			READ onboardingStep				WRITE setOnboardingStep				NOTIFY onboardingStepChanged			)
	Q_PROPERTY(bool			rpcServerEnabled		READ rpcServerEnabled			WRITE setRpcServerEnabled			NOTIFY rpcServerEnabledChanged			)
	Q_PROPERTY(QString		rpcServerIp				READ rpcServerIp				WRITE setRpcServerIp				NOTIFY rpcServerIpChanged				)
	Q_PROPERTY(int			rpcServerPort			READ rpcServerPort				WRITE setRpcServerPort				NOTIFY rpcServerPortChanged				)
	Q_PROPERTY(bool			rpcServerAllowBrowsers	READ rpcServerAllowBrowsers		WRITE setRpcServerAllowBrowsers		NOTIFY rpcServerAllowBrowsersChanged	)
	Q_PROPERTY(bool			autostatReportEnabled	READ autostatReportEnabled		WRITE setAutostatReportEnabled		NOTIFY autostatReportEnabledChanged		)

	Q_PROPERTY(bool			syncDroppedDatafile		READ syncDroppedDatafile		WRITE setSyncDroppedDatafile		NOTIFY syncDroppedDatafileChanged		)
	Q_PROPERTY(QString		currencyCode			READ currencyCode													NOTIFY currencyChanged					)
	Q_PROPERTY(QString		currencySymbol			READ currencySymbol													NOTIFY currencyChanged					)
	Q_PROPERTY(bool			currencyOverride		READ currencyOverride												NOTIFY currencyOverrideChanged			)



public:
	explicit	 PreferencesModel(QObject *parent = 0);

	static PreferencesModel * prefs() { return qobject_cast<PreferencesModel*>(_singleton); }

	//Session-only override for --rpcPort (see setRuntimeRpcPort): while set (!= -1) the RPC
	//server is enabled on this port for the lifetime of the process and the persisted
	//RPC_SERVER_ENABLED/PORT settings are neither consulted nor written, so automation
	//(Tests/gatetest) cannot leak configuration into the user's desktop. Static rather than
	//a member because MainWindow reads these prefs before the PreferencesModel exists.
	static void		setRuntimeRpcPort(int port)				{ s_runtimeRpcPort = port; }
	static int		runtimeRpcPort()							{ return s_runtimeRpcPort; }

	int				customPPI()								const;
	int				numDecimals()							const;
	int				defaultPPI()							const	{ return _defaultPPI; }
	int				plotPPI()								const	{ return useDefaultPPI() ? defaultPPI() : customPPI();	}
	bool			fixedDecimals()							const;
	bool			exactPValues()							const;
	bool			normalizedNotation()					const;
	bool			useDefaultEditor()						const;
	bool			useDefaultPPI()							const;
	bool			whiteBackground()						const;
	QString			plotBackground()						const;
	double			uiScale()								override;
	float			ribbonBarHeightScale()					const override;
	QString			customEditor()							const;
	QString			fixedDecimalsForJS()					const;
	QStringList		emptyValues()							const;
	int				thresholdScale()						const override;
	bool			logToFile()								const;
	int				logFilesMax()							const;
	int				maxFlickVelocity()						const override;
	bool			modulesRemember()						const;
	QStringList		modulesRemembered()						const;
	bool			safeGraphics()							const;
	QString			cranRepoURL()							const;
	QString			moduleLibraryURL()						const;
	QString			githubPatResolved()						const;
	QString			githubPatCustom()						const;
	bool			githubPatUseDefault()					const;
	QString			interfaceFont()							const;
	QString			codeFont()								const;
	QString			resultFont(bool forWebEngine = false)	const;
	QString			currentThemeName()						const;
	QString			languageCode()							const;
	bool			useThousandSeparators()					const;
	const QLocale & localeQt()								const;
	///The currency chosen in the preferences (the override when that is on, else the one the locale brings), for analysis forms to default to
	QString			currencyCode()							const;
	QString			currencySymbol()						const;
	bool			currencyOverride()						const;
	bool			disableAnimations()						const;
	bool			animationsOn()							const override { return !disableAnimations() && !safeGraphics(); }
	bool			generateMarkdown()						const;
	QStringList		allInterfaceFonts()						const { return _allInterfaceFonts; }
	QStringList		allCodeFonts()							const { return _allCodeFonts; }
	QStringList		allResultFonts()						const { return _allResultFonts; }
	QString			defaultResultFont()						const;
	QString			defaultInterfaceFont()					const;
	QString			defaultCodeFont()						const;
	int				maxEngines()							const;
	bool			windowsNoBomNative()					const;
	int				windowsChosenCodePage()					const;
	bool			dbShowWarning()							const;
	bool			askRecoveryFiles()						const;
	QString			dataLabelNA()							const;
	bool			guiQtTextRender()						const;
	bool			reportingMode()							const override;
	bool			showRSyntax()							const override;
	bool			showAllROptions()						const override;
	bool			showRSyntaxInResults()					const;
	void			zoomIn();
	void			zoomOut();
	void			zoomReset();
	int				maxEnginesAdmin() 						const;
	bool			developerMode()							const override;
	QString			developerModeName()						const override;
	bool			ALTNavModeActive()						const override;
	bool			orderByValueByDefault()					const;
	int				maxScaleLevels()						const override;
	QVariantList	pdfPageSizeModel()						const { return _pdfPageSizeModel; }
	int				pdfPageSize()							const;
	bool			pdfLandscape()							const;
	QString			directLibpathFolder()					const;
	QString			directDevModName()						const;

	QString			localConfigurationPATH()				const;
	QString			remoteConfigurationURL()				const;
	bool			remoteConfiguration()					const;
	bool			useConfigurationFile()					const;
	bool			checkUpdates()								const;
	bool			moduleStoreEnabled()						const;
	bool			startMaximized()						const;
	int				autoSaveIntervalSec()					const;
	bool			autoSaveAtAll()							const;
	bool			checkUpdatesAskUser()					const;
	bool			onboardingCompleted()					const;
	int				onboardingStep()						const;

	bool			keepMissingColsWhenSyncing()			const { return _keepMissingColsWhenSyncing; }
	
	void			setCheckUpdatesAskUser(	bool	newCheckUpdatesAskUser);
	void			setCheckUpdates(		bool	newCheckUpdates);
	void			setModuleStoreEnabled(	bool	newModuleStoreEnabled);
	void			setStartMaximized(		bool	newStartMaximized);
	void			setAutoSaveIntervalSec(	int		newAutoSaveIntervalSec);
	void			setAutoSaveAtAll(		bool	newAutoSaveAtAll);
	Q_INVOKABLE void resetAiDefaults();
	/// True when the setting is enforced by forced.json (or by policy above
	/// it): bind it to `enabled:` so the control greys out instead of merely
	/// snapping back on click.
	Q_INVOKABLE bool settingIsForced(const QString& settingName) const;

	bool	storeStateEtc() const;
	void	setStoreStateEtc(bool newStoreStateEtc);

	bool	showInteractiveDefault() const;
	void	setShowInteractiveDefault(bool newShowInteractiveDefault);

	AIPersonaModel* aiPersonaModel() const;
	AIConfigModel* aiConfigModel() const;

	QString aiCommonSystemPrompt() const;
	void	setAiCommonSystemPrompt(QString newAiCommonSystemPrompt);

	bool	aiCommonSystemPromptUseCustom() const;
	void	setAiCommonSystemPromptUseCustom(bool newAiCommonSystemPromptUseCustom);

	bool	aiEnabled() const;
	void	setAiEnabled(bool newAiEnabled);

	bool	aiAnnotationUseCustom() const;
	void	setAiAnnotationUseCustom(bool newAiAnnotationUseCustom);

	QString aiAnnotationPrompt() const;
	void	setAiAnnotationPrompt(QString newAiAnnotationPrompt);

	QString	aiUserAvatar() const;
	void	setAiUserAvatar(QString newAiUserAvatar);

	bool	rpcServerEnabled() const;
	void	setRpcServerEnabled(bool v);
	QString rpcServerIp() const;
	void	setRpcServerIp(QString v);
	int		rpcServerPort() const;
	void	setRpcServerPort(int v);
	bool	rpcServerAllowBrowsers() const;
	void	setRpcServerAllowBrowsers(bool v);
	bool	autostatReportEnabled() const;
	void	setAutostatReportEnabled(bool v);

	bool	syncDroppedDatafile() const;
		
	public slots:
	bool	engineSandbox()								const;
	QString	engineSandboxDir()						const;
	QString	sandboxState()							const { return _sandboxState; }
	QString	sandboxBackend()						const { return _sandboxBackend; }
	QString	sandboxReason()							const { return _sandboxReason; }
	QString	sandboxStatusSummary()					const;
	void	setSandboxStatus(const QString & state, const QString & backend, const QString & reason);
	bool useNativeFileDialog()						const;
	void setUiScale(					double		uiScale);
	void setCustomPPI(					int			customPPI);
	void setDefaultPPI(					int			defaultPPI);
	void setNumDecimals(				int			numDecimals);
	void setExactPValues(				bool		exactPValues);
	void setNormalizedNotation(			bool		normalizedNotation);
	void setRibbonBarHeightScale(		float		ribbonBarHeightScale);
	void setCustomEditor(				QString		customEditor);
	void setFixedDecimals(				bool		fixedDecimals);
	void setUseDefaultPPI(				bool		useDefaultPPI);
	void setDeveloperMode(				bool		developerMode)					override;
	void setWhiteBackground(			bool		whiteBackground);
	void setPlotBackground(				QString		plotBackground);
	void setUseDefaultEditor(			bool		useDefaultEditor);
	void browseSpreadsheetEditor();
	void browseDeveloperLibPathFolder();
	void browseEngineSandboxDir();
	void browseConfigurationFile();
	void removeEmptyValue(				QString		value);
	void addEmptyValue(					QString		value);
	void resetEmptyValues();
	void setThresholdScale(				int			thresholdScale)				override;
	void setLogToFile(					bool		logToFile);
	void setLogFilesMax(				int			logFilesMax);
	void setMaxFlickVelocity(			int			maxFlickVelocity);
	void setModulesRemember(			bool		modulesRemember);
	void setModulesRemembered(			QStringList modulesRemembered);
	void setSafeGraphics(				bool		safeGraphics);
	void setCranRepoURL(				QString		cranRepoURL);
	void setModuleLibraryURL(			QString		moduleLibraryURL);
	void setGithubPatUseDefault(		bool		useDefault);
	void setGithubPatCustom(			QString		pat);
	void moduleEnabledChanged(			QString		moduleName, bool enabled);
	void onUseDefaultPPIChanged(		bool		useDefault);
	void onCustomPPIChanged(			int);
	void onDefaultPPIChanged(			int);
	void setCurrentThemeName(			QString		currentThemeName)				override;
	void setInterfaceFont(				QString		interfaceFont);
	void setCodeFont(					QString		codeFont);
	void setResultFont(					QString		resultFont);
	void setUseNativeFileDialog(		bool		useNativeFileDialog);
	void setDisableAnimations(			bool		disableAnimations);
	void setGenerateMarkdown(			bool		generateMarkdown);
	void resetRememberedModules(		bool		clear);
	void setMaxEngines(					int			maxEngines);
	void setWindowsNoBomNative(			bool		windowsNoBomNative);
	void setWindowsChosenCodePage(		int			windowsChosenCodePage);
	void setDbShowWarning(				bool		dbShowWarning);
	void setAskRecoveryFiles(			bool		askRecoveryFiles);
	void setDataLabelNA(				QString		dataLabelNA);
	void setGuiQtTextRender(			bool		newGuiQtTextRender);
	void onGuiQtTextRenderChanged(		bool		newGuiQtTextRenderSetting);
	void setReportingMode(				bool		reportingMode)					override;
	void setShowRSyntax(				bool		showRSyntax)					override;
	void setShowAllROptions(			bool		showAllROptions)				override;
	void setShowRSyntaxInResults(		bool		showRSyntax);
	void currentThemeNameHandler();
	void setALTNavModeActive(			bool		ALTNavModeActive);
	void setOrderByValueByDefault(		bool		orderByValueByDefault);
	void setMaxScaleLevels(				int			maxScaleLevels);
	void setPdfPageSize(				int			pdfPageSize);
	void setPdfLandscape(				bool		pdfLandscape);
	void setDirectLibpathFolder(		QString		libpath);
	void setDirectDevModName(			QString		 name);
	void setEngineSandbox(				bool		engineSandbox);
	void setEngineSandboxDir(			QString		dir);
	void setLocalConfigurationPATH(		QString		path);
	void setRemoteConfiguration(		bool		enabled);
	void setRemoteConfigurationURL(		QString		URL);
	void setUseConfigurationFile(		bool		newUseConfigurationFile);
	void setKeepMissingColsWhenSyncing(	bool		keepMissingColsWhenSyncing) { _keepMissingColsWhenSyncing = keepMissingColsWhenSyncing; }
	void setSyncDroppedDatafile(		bool		syncDroppedDatafile);
	void setOnboardingCompleted(		bool		newOnboardingCompleted);
	void setOnboardingStep(				int			newOnboardingStep);
	
signals:
	void fixedDecimalsChanged(			bool		fixedDecimals);
	void fixedDecimalsChangedString(	QString		fixedDecimals);
	void numDecimalsChanged(			int			numDecimals);
	void exactPValuesChanged(			bool		exactPValues);
	void normalizedNotationChanged(		bool		normalizedNotation);
	void useDefaultEditorChanged(		bool		useDefaultEditor);
	void customEditorChanged(			QString		customEditor);
	void useDefaultPPIChanged(			bool		useDefaultPPI);
	void whiteBackgroundChanged();
	void customPPIChanged(				int			customPPI);
	void defaultPPIChanged(				int			defaultPPI);
	void emptyValuesChanged();
	void plotPPIChanged(				int			ppiForPlot,			bool	wasUserAction);
	void plotBackgroundChanged(			QString		plotBackground);
	void logToFileChanged(				bool		logToFile);
	void logFilesMaxChanged(			int			logFilesMax);
	void modulesRememberChanged(		bool		modulesRemember);
	void modulesRememberedChanged();
	void safeGraphicsChanged(			bool		safeGraphics);
	void cranRepoURLChanged(			QString		cranRepoURL);
	void moduleLibraryURLChanged(		QString		moduleLibraryURL);
	void githubPatUseDefaultChanged(	bool		githubPatUseDefault);
	void githubPatCustomChanged();
	void codeFontChanged(				QString		codeFont);
	void resultFontChanged(				QString		resultFont);
	void currentThemeNameChanged(		QString		currentThemeName);
	void plotPPIPropChanged();
	void useNativeFileDialogChanged(	bool		useNativeFileDialog);
	void disableAnimationsChanged(		bool		disableAnimations);
	void generateMarkdownChanged(		bool		generateMarkdown);
	void lcCtypeChanged();
	void restartAllEngines();
	void maxEnginesChanged(				int			maxEngines);
	void windowsNoBomNativeChanged(		bool		windowsNoBomNative);
	void windowsChosenCodePageChanged(	int			windowsChosenCodePage);
	void dbShowWarningChanged(			bool		dbShowWarning);
	void askRecoveryFilesChanged(		bool		askRecoveryFiles);
	void maxEnginesAdminChanged();
	void dataLabelNAChanged(			QString		dataLabelNA);
	void guiQtTextRenderChanged(		bool		guiQtTextRender);
	void showRSyntaxInResultsChanged(	bool		showRSyntax);
	void aboutToChangeEmptyValues(		QStringList newValues);
	void orderByValueByDefaultChanged(	bool		orderByValueByDefault);
	void checkUpdatesAskUserChanged(	bool		checkAsk);
	void checkUpdatesChanged(			bool		check);
	void moduleStoreEnabledChanged(	bool		enabled);
	void maxScaleLevelsChanged(			int			maxScaleLevels);
	void pdfPageSizeChanged(			int			pdfPageSize);
	void pdfLandscapeChanged(			bool		pdfLandscape);
	void directLibpathFolderChanged();
	void directDevModNameChanged(		QString		name);
	void engineSandboxChanged(			bool		engineSandbox);
	void engineSandboxDirChanged(		QString		dir);
	void sandboxStatusChanged();
	void localConfigurationPATHChanged(	QString		path);
	void remoteConfigurationChanged(	bool		enabled);
	void remoteConfigurationURLChanged(	QString		remoteConfigurationURL);
	void useConfigurationFileChanged(	bool		enabled);
	void startMaximizedChanged(			bool		startMaximized);
	void storeStateEtcChanged(			bool		state);
	void showInteractiveDefaultChanged(	bool		interactive);
	void autoSaveIntervalSecChanged(	int			interval);
	void autoSaveAtAllChanged(			bool		autoSave);
	void aiCommonSystemPromptChanged(	QString		aiCommonSystemPrompt);
	void aiCommonSystemPromptUseCustomChanged(bool	aiCommonSystemPromptUseCustom);
	void aiEnabledChanged(				bool		aiEnabled);
	void aiAnnotationUseCustomChanged(	bool		aiAnnotationUseCustom);
	void aiAnnotationPromptChanged(		QString		aiAnnotationPrompt);
	void aiUserAvatarChanged(			QString		aiUserAvatar);

	void rpcServerEnabledChanged(		bool		rpcServerEnabled);
	void rpcServerIpChanged(			QString		rpcServerIp);
	void rpcServerPortChanged(			int			rpcServerPort);
	void rpcServerAllowBrowsersChanged(bool		rpcServerAllowBrowsers);
	void autostatReportEnabledChanged(	bool		autostatReportEnabled);

	void syncDroppedDatafileChanged(	bool		syncDroppedDatafile);

	void currencyChanged();
	void currencyOverrideChanged();

	void onboardingCompletedChanged(	bool	onboardingCompleted);
	void onboardingStepChanged(			int		onboardingStep);

private slots:
	void dataLabelNAChangedSlot(QString label);
	
private:
	inline static int s_runtimeRpcPort	= -1;	///< --rpcPort session override, -1 = not set (see setRuntimeRpcPort)
	int				_defaultPPI		= 192;
	double			_uiScale		= -1;
	QStringList		_allFonts,
					_allInterfaceFonts,
					_allResultFonts,
					_allCodeFonts;
	QVariantList	_pdfPageSizeModel;
	bool			_githubPatCustom, //Should be initialized on prefs construction
					_autoSaveIntervalSec,
					_autoSaveAtAll,
					_keepMissingColsWhenSyncing = false;
	AIPersonaModel*	_aiPersonaModel = nullptr;
	QString			_sandboxState	= QStringLiteral("disabled"),
					_sandboxBackend	= QStringLiteral("none"),
					_sandboxReason;
	void			_loadDatabaseFont();
	QString			_checkFontList(QString fonts)					const;
	QStringList		_splitValues(const QString& values)				const;
	void			_setEmptyValues(const QStringList& values);
};

#endif // PREFERENCESDIALOG_H
