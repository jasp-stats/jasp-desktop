#ifndef SETTINGS_H
#define SETTINGS_H

#include <QSettings>
#include <QString>
#include <QLocale>

///
/// Sometimes a class-name says more than a thousand comments
class Settings {

public:
	enum Type {
		NUM_DECIMALS = 0,
		EXACT_PVALUES,
		NORMALIZED_NOTATION,
		USE_DEFAULT_SPREADSHEET_EDITOR,
		SPREADSHEET_EDITOR_NAME,
		EMPTY_VALUES_LIST,
		INSTRUCTIONS_SHOWN,
		RECENT_FOLDERS,
		RECENT_ITEMS,
		OSF_USERNAME,
		OSF_PASSWORD,
		OSF_ENCRYPTION,
		OSF_REMEMBER_ME,
		OSF_SORTORDER,
		PPI_USE_DEFAULT,
		PPI_CUSTOM_VALUE,
		UI_SCALE,
		IMAGE_BACKGROUND,
		FIXED_DECIMALS,
		DEVELOPER_MODE,
		THRESHOLD_SCALE,
		LOG_TO_FILE,
		LOG_FILES_MAX,
		QML_MAX_FLICK_VELOCITY,
		MODULES_REMEMBER,
		MODULES_REMEMBERED,
		MODULES_SELECTION_MIGRATED,
		DEFAULT_MODULES_PROMPT_SHOWN,
		MODULES_ORDER,
		SAFE_GRAPHICS_MODE,
		CRAN_REPO_URL,
		MODULE_LIBRARY_URL,
		USER_HAS_GITHUB_ACCOUNT,
		PREFERRED_LANGUAGE,
		PREFERRED_COUNTRY,
		USE_ALT_LOCALE,
		ALT_LOCALE_LANGUAGE,
		ALT_LOCALE_REGION,
		USE_THOUSAND_SEPARATORS,
		THEME_NAME,
		USE_NATIVE_FILE_DIALOG,
		DISABLE_ANIMATIONS,
		GENERATE_MARKDOWN_HELP,
		INTERFACE_FONT,
		CODE_FONT,
		RESULT_FONT,
		MAX_ENGINE_COUNT,
		MAX_ENGINE_COUNT_ADMIN,
		GITHUB_PAT_CUSTOM,
		GITHUB_PAT_USE_DEFAULT,
		WINDOWS_NO_BOM_NATIVE,
		WINDOWS_CHOSEN_CODEPAGE,
		DB_IMPORT_TYPE,
		DB_IMPORT_DBNAME,
		DB_IMPORT_HOSTNAME,
		DB_IMPORT_PORT,
		DB_IMPORT_USERNAME,
		DB_IMPORT_PASSWORD,
		DB_IMPORT_QUERY,
		DB_IMPORT_INTERVAL,
		DB_SHOW_WARNING,
		ASK_RECOVERY_FILES,
		DB_REMEMBER_ME,
		DATA_LABEL_NA,
		GUI_USE_QT_TEXTRENDER,
		REPORT_SHOW,
		SHOW_RSYNTAX,
		SHOW_ALL_R_OPTIONS,
		SHOW_RSYNTAX_IN_RESULTS,
		ALTNAVMODE_ACTIVE,
		ORDER_BY_VALUE_BY_DEFAULT,
		CHECK_UPDATES_ASK_USER,
		CHECK_UPDATES,
		LAST_CHECK,
		MAX_SCALE_LEVELS,
		PDF_LANDSCAPE,
		PDF_PAGESIZE,
		DIRECT_LIBPATH_FOLDER,
		DIRECT_DEVMOD_NAME,
		RIBBON_BAR_HEIGHT_SCALE,
		ENGINE_SANDBOX,
		ENGINE_SANDBOX_DIR,
		REMOTE_CONFIGURATION,
		REMOTE_CONFIGURATION_URL,
		LOCAL_CONFIGURATION_PATH,
		USE_CONFIGURATION_FILE,
		START_MAXIMIZED,
		STORE_STATE_ETC,
		SHOW_INTERACTIVE_DEFAULT,
		AUTOSAVE_ON,
		AUTOSAVE_INTERVAL_SEC,
		AI_USER_PROVIDERS,
		AI_AUTH_MODE,
		AI_LAST_APIKEY_PROVIDER,
		AI_LAST_OIDC_PROVIDER,
		AI_USER_PERSONAS,
		AI_CURRENT_PERSONA_ID,
		AI_COMMON_SYSTEM_PROMPT,
		AI_COMMON_SYSTEM_PROMPT_USE_CUSTOM,
		AI_ANNOTATION_USE_CUSTOM,
		AI_ANNOTATION_PROMPT,
		AI_USER_AVATAR,
		AI_ENABLED,
		RPC_SERVER_ENABLED,
		RPC_SERVER_IP,
		RPC_SERVER_PORT,
		RPC_SERVER_ALLOW_BROWSERS,
		SYNC_DROPPED_DATAFILE,
		ONBOARDING_COMPLETED,
		ONBOARDING_STEP,
		MODULE_STORE_ENABLED,
		EXTERNAL_LINKS_ENABLED,
		CONTACT_URL_FEATURES,
		CONTACT_URL_BUGS,
		CONTACT_URL_CRASH_REPORT,
		QUESTIONS_URL,
		ENTERPRISE_SUPPORT_URL,
		HOW_TO_USE_URL,
		COMPANY_LOGO_PATH,
		COMPANY_LOGO_HEIGHT,
		DATABASE_ENABLED,
		OSF_ENABLED,
		CURRENCY_OVERRIDE,
		CURRENCY_CODE,
		CURRENCY_SYMBOL,
		AUTOSTAT_REPORT_ENABLED
	};

	/// Resolution order for value(): highest first —
///   1. group policy HKLM  (Windows only, IT admins via ADMX/GPO)
///   2. group policy HKCU  (Windows only, IT admins via ADMX/GPO)
///   1.+2. on macOS: managed preferences (MDM configuration profile) for the
///         domain org.jaspstats.jasp (or org.jasp-stats.JASP); only forced keys
///   3. forced.json        (shipped beside the app; enforced, overrules the user)
///   4. user settings INI  (the user's own preferences)
///   5. legacy registry    (Windows only, old-MSI user values; migrated to 4)
///   6. defaults.json      (shipped beside the app; soft defaults)
///   7. hardcoded defaults (Values[] below)
/// setValue() refuses to change a setting enforced by group policy or
/// forced.json (isForced()): the user's value would never be read back, only
/// an admin can change those. It returns false when it refused.
	static QVariant value(Settings::Type key);
	static QVariant defaultValue(Settings::Type key);
	static bool isForced(Settings::Type key);
	static bool isForced(const QString& settingName);	///< string overload, e.g. for QML; unknown names are never forced
	static bool setValue(Settings::Type key, const QVariant &value);
	static bool isSet(Settings::Type key); //Whether the user (or an admin) ever stored a value for this setting, regardless of what the (default) value is
	static void sync();
	static void remove(Settings::Type key);
	static QSettings* getSettings();
	static const char *	defaultEmptyValues;
	
	static void informSettingsThatThisIsATest();
	
private:
	struct Setting {
		QString type;
		QVariant defaultValue;
	};
	static QSettings* _settings;

	static bool policyValue(const QString& settingName, QVariant& value);	///< group policy (HKLM, then HKCU Software\Policies\JASP) on Windows, forced managed preferences (MDM) on macOS
	static const Setting Values[];

};
#endif // SETTINGS_H
