#ifndef LANGUAGEMODEL_H
#define LANGUAGEMODEL_H

#include <QAbstractListModel>
#include <QTranslator>
#include <QApplication>
#include <QQmlApplicationEngine>

namespace Modules { class DynamicModule; }


/// Handles language selection in JASP
/// Scans the run folder for qm files etc and handles changes in the preferences.
/// Sends out the right signals to get the whole application to change language.
/// In Desktop it is as easy as setting the new locale and then reloading QML (might not be needed with Qt 6, this was a workaround)
/// The Engines are stopped and restarted with the right language code, because R/gettext only seems to check it during startup (on linux anyway)
class LanguageModel : public QAbstractListModel
{
	Q_OBJECT
	Q_PROPERTY(QString		currentLanguage			READ currentLanguage			WRITE setCurrentLanguage			NOTIFY currentLanguageChanged		)
	Q_PROPERTY(QLocale		currentLocale			READ currentLocale													NOTIFY currentLocaleChanged			)
	Q_PROPERTY(bool			useAlternativeLocale	READ useAlternativeLocale		WRITE setUseAlternativeLocale		NOTIFY useAlternativeLocaleChanged	)
	Q_PROPERTY(QStringList	altLanguages			READ altLanguages													CONSTANT							)
	Q_PROPERTY(QStringList	altTerritories			READ altTerritories													NOTIFY altTerritoriesChanged		)
	Q_PROPERTY(QString		currentAltLanguage		READ currentAltLanguage			WRITE setCurrentAltLanguage			NOTIFY currentAltLanguageChanged	)
	Q_PROPERTY(QString		currentAltTerritory		READ currentAltTerritory		WRITE setCurrentAltTerritory		NOTIFY currentAltTerritoryChanged	)
	Q_PROPERTY(QString		exampleFormatting		READ exampleFormatting												NOTIFY exampleFormattingChanged		)
	Q_PROPERTY(bool			useThousandSeps			READ useThousandSeps			WRITE setUseThousandSeps			NOTIFY useThousandSepsChanged		)
	Q_PROPERTY(bool			currencyOverride		READ currencyOverride			WRITE setCurrencyOverride			NOTIFY currencyOverrideChanged		)
	Q_PROPERTY(QString		currencyCode			READ currencyCode													NOTIFY currencyChanged				)
	Q_PROPERTY(QString		currencySymbol			READ currencySymbol												NOTIFY currencyChanged				)

	struct LanguageInfo
	{
		LanguageInfo(const QLocale& _locale = LanguageModel::_defaultLocale, const QString& _code = getLanguageCode(LanguageModel::_defaultLocale), const QString& _qmFilename = "");
		
		
		static QString				getLanguageCode(const QLocale& locale);
		static bool					isLanguageAllowed(const QString& language) { return _allowedLanguages.contains(language); }
		static QMap<QString, bool>	_allowedLanguages;
		static QString				_incompleteFlag;

		QString						code,		// This is not necessary the same as locale.name(), especially with zh_Hans or zh_Hant
									entryName;	// Name used in the language dropdown
		QLocale						locale;
		QVector<QString>			qmFilenames;
	};

public:
	static LanguageModel * lang() { return _singleton; }
	static QString codeFollowingSymbol(const QString & currentCode, const QString & newSymbol); ///< The code that should follow a chosen symbol: its own code when it identifies exactly one currency, the current code when the symbol is the usual one for it or is shared (see CurrencyTable::uniqueCodeForSymbol - codeForSymbol's first match would steal DKK on "kr" and CAD on "$")

	enum {
		NameRole = Qt::UserRole + 1,
		LabelRole,
		ValueRole,
		NationFlagRole,
		LocalNameRole
	};

	explicit								LanguageModel(QApplication *app = nullptr, QQmlApplicationEngine *qml = nullptr, QObject *parent = nullptr) ;
											~LanguageModel() override { _singleton = nullptr; }

	void									initialize();
	void									refreshAll();
	
	int										rowCount(const QModelIndex & = QModelIndex())				const override { return _languages.size(); }
	int										columnCount(const QModelIndex & = QModelIndex())			const override { return 1; }
	QVariant								data(const QModelIndex &index, int role = Qt::DisplayRole)	const override;

	QHash<int, QByteArray>					roleNames() const override;

	QString									currentLanguageCode()											const	{ return _currentLanguageCode; }
	QString									currentLanguage()												const;
	const QLocale &							currentLocale()													const;
	bool									hasDefaultLanguage()											const;
	bool									useAlternativeLocale()											const { return _useAlternativeLocale; }
	QString									currentAltLanguage()											const;
	QString									currentAltTerritory()											const;
	QString									exampleFormatting()												const;
	QStringList								altLanguages()													const { return _altLanguages; }
	QStringList								altTerritories()												const { return _altTerritories; }

	///The entries the language dropdown in the preferences offers ("en - American English"), in that same order.
	///The csv import dialog offers this same list until More languages is ticked, see CsvPreviewModel.
	QStringList								languageEntryNames()											const;
	///The locale behind such an entry, and the entry belonging to a locale ("" when JASP is not translated into that language)
	QLocale									localeForEntryName(	const QString & entryName)					const;
	QString									entryNameForLocale(	const QLocale & locale)						const;
	///The territories a language is spoken in, sorted like altTerritories() but for any language and without touching the alternative-locale preference.
	///Used by fillAltTerritories() and by the csv import dialog, which picks a locale of its own (see CsvPreviewModel).
	QStringList								territoriesForLanguage(	const QString & nativeLanguageName)		const;
	///The locale those two native names stand for, the inverse of nativeLanguageName()/nativeTerritoryName(). The language name decides first,
	///as some stand for a single territory ("español de México"), the territory only picks between the locales that go by that name.
	QLocale									localeForNames(			const QString & nativeLanguageName,
																	const QString & nativeTerritoryName)	const;
	///The locale of that language in that territory, whatever regional name it goes by there, or else the default of the language
	QLocale									localeForTerritory(		QLocale::Language language,
																	const QString & nativeTerritoryName)	const;
	

	//This function (currentTranslationSuffix) should be made obsolete through the abolishment of all the _nl etc files:
	static	QString							currentTranslationSuffix()	{ return _singleton->hasDefaultLanguage() ? "" : ("_" + _singleton->currentLanguageCode()); }

	void									setApplicationEngine(QQmlApplicationEngine	 * ae) { _qml = ae; }
	void									setDefaultLocaleFromCurrent();
	
	bool useThousandSeps() const;
	void setUseThousandSeps(bool newUseThousandSeps);

	///Whether the user overrides the currency that belongs to the chosen locale
	bool currencyOverride() const													{ return _currencyOverride; }
	///The effective currency: the override when that is on, else the one the current locale brings
	QString currencyCode() const;
	QString currencySymbol() const;
	///Only while the override is on: validates the code against ISO 4217 (else false) and fills in the symbol belonging to it
	Q_INVOKABLE bool setCurrencyCode(const QString & newCode);
	///Only while the override is on: stores the symbol and, when it belongs to a known currency, that code as well
	Q_INVOKABLE bool setCurrencySymbol(const QString & newSymbol);
	
public slots:
	void									setCurrentLanguage(QString language);
	void									setUseAlternativeLocale(bool useIt);
	void									setCurrentAltLanguage(const QString &newCurrentAltLanguage);
	void									setCurrentAltTerritory(const QString &newCurrentAltTerritory);
	void									loadModuleTranslationFiles(Modules::DynamicModule *dyn);
	void									resultsPageLoaded();
	void									setCurrencyOverride(bool overrideIt);

signals:
	void									currentLanguageChanged();
	void									currentLocaleChanged(QString, bool);
	void									currentAltLanguageChanged();
	void									currentAltTerritoryChanged();
	void									useAlternativeLocaleChanged();
	void									exampleFormattingChanged();
	void									altTerritoriesChanged();
	void									aboutToChangeLanguage();
	void									languageChangeDone();
	void									stopEngines();
	void									resumeEngines();
	
	void useThousandSepsChanged();

	///The effective currency changed: the results page and the engines are told (they are sent code and symbol), and the preferences example follows
	void currencyOverrideChanged(bool currencyOverride);
	void currencyChanged(QString currencyCode, QString currencySymbol);
	
private:
	static LanguageModel *					_singleton;
	static QLocale							_defaultLocale;
	static QLocale							_alternativeLocale;

	void									findQmFiles();
	void									loadQmFilesForLanguage(const QString& languageCode);
	void									loadQmFile(const QString& filename);
	void									removeTranslators();
	bool									isValidLocaleName(const QString& filename, QLocale & loc, QString & languageCode);
	void									fillAltOptions();
	void									fillAltTerritories();
	void									setAlternativeLocaleStatic();
	///Hands the effective currency to whoever listens and refreshes the preferences example; also re-arms the formatting callbacks with the currency's symbol
	void									_emitCurrencyChanged();

	QApplication						*	_mApp						= nullptr;
	QTranslator							*	_mTranslator				= nullptr;
	QQmlApplicationEngine				*	_qml						= nullptr;
	QString									_currentLanguageCode,
											_qmLocation,
											_currentAltLanguage,
											_currentAltTerritory;
	std::map<QString, LanguageInfo>			_languages;
	QVector<QTranslator *>					_translators;
	bool									_shouldEmitLanguageChanged	= false,
											_useAlternativeLocale,
											_useThousandSeps;
	QStringList								_altLanguages,
											_altTerritories;
	bool									_currencyOverride	= false;
	QString									_currencyCode,			///< Stored values, only in effect while _currencyOverride; re-seeded from the locale when the override turns on
											_currencySymbol;
	std::map<QString,QLocale::Language>		_nativeLanguageNameToEnum;
	std::map<QString,QLocale::Territory>	_nativeTerritoryNameToEnum;
};


#endif // LANGUAGEMODEL_H
