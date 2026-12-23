#include "languagemodel.h"
#include "qutils.h"
#include "utilities/settings.h"
#include "utilities/currencytable.h"
#include "resultstesting/compareresults.h"
#include "results/resultsjsinterface.h"
#include "modules/dynamicmodule.h"
#include "emptyvalues.h"
#include "columnutils.h"
#include <QDirIterator>
#include <QDebug>
#include <optional>
#include "dirs.h"
#include <QDir>
#include "log.h"

LanguageModel * LanguageModel::_singleton	= nullptr;
QLocale LanguageModel::_defaultLocale		= QLocale(QLocale::English, QLocale::UnitedStates);
QLocale LanguageModel::_alternativeLocale	= QLocale(QLocale::English, QLocale::UnitedStates);

// the bool indicates whether the language is considered "complete" or not
QMap<QString, bool> LanguageModel::LanguageInfo::_allowedLanguages =
{
	{ "en"		,	true	},
	{ "nl"		,	true	},
	{ "de"		,	true	},
	{ "pt"		,	true	},
	{ "gl"		,	true	},
	{ "ja"		,	true	},
	{ "es"		,	true	},
	{ "zh_Hans"	,	true	},
	{ "zh_Hant" ,	true	},
	{ "fr"		,	true    },
	{ "pl"		,	true	},
	{ "sr"		,	true	},
	{ "ta"		,	true	},
	{ "tr"		,	true	},
	{ "eu"		,	true	},
	{ "ar"		,	true	},
	{ "fa"		,	true	},
	{ "et"		,	true	},
	{ "id"		,	false	},
	{ "ru"		,	false	},
	{ "it"		,	false	},
	{ "hu"		,	false	},
	{ "bo"		,	false	}
};

QString LanguageModel::LanguageInfo::_incompleteFlag = "(incomplete)";

QString LanguageModel::LanguageInfo::getLanguageCode(const QLocale& locale)
{
	return locale.name().split("_")[0];
}

LanguageModel::LanguageInfo::LanguageInfo(const QLocale& _locale, const QString& _code, const QString& _qmFilename)
	 : locale(_locale), code(_code)
{
	entryName =  code + " - " + locale.nativeLanguageName();

	if (!_allowedLanguages[code])	entryName += (" " + _incompleteFlag);
	if (!_qmFilename.isEmpty())		qmFilenames.push_back(_qmFilename);
}

void LanguageModel::setAlternativeLocaleStatic()
{
	_alternativeLocale = QLocale(_nativeLanguageNameToEnum[_currentAltLanguage], _nativeTerritoryNameToEnum[_currentAltTerritory]);	
}

LanguageModel::LanguageModel(QApplication *app, QQmlApplicationEngine *qml, QObject *parent)
	: QAbstractListModel(parent),
	  _mApp(app),
	  _mTranslator(new QTranslator(this)),
	  _qml(qml)
{
	assert(!_singleton);
	
	_singleton = this;
	_qmLocation = tq(Dirs::resourcesDir()) + "Translations";

	initialize();
}

void LanguageModel::initialize()
{
	
	QString			defaultLanguageCode = LanguageInfo::getLanguageCode(_defaultLocale);
	LanguageInfo	defaultLanguageInfo	= _defaultLocale;
	
	_languages[defaultLanguageCode] = defaultLanguageInfo;

	findQmFiles();

	_currentLanguageCode	= Settings::value(Settings::PREFERRED_LANGUAGE		).toString();
	_useAlternativeLocale	= Settings::value(Settings::USE_ALT_LOCALE			).toBool();
	_currentAltLanguage		= Settings::value(Settings::ALT_LOCALE_LANGUAGE		).toString();
	_currentAltTerritory	= Settings::value(Settings::ALT_LOCALE_REGION		).toString();
	_useThousandSeps		= Settings::value(Settings::USE_THOUSAND_SEPARATORS	).toBool();
	_currencyOverride		= Settings::value(Settings::CURRENCY_OVERRIDE		).toBool();
	_currencyCode			= Settings::value(Settings::CURRENCY_CODE			).toString();
	_currencySymbol			= Settings::value(Settings::CURRENCY_SYMBOL			).toString();
	
	fillAltOptions();
	
	if(resultXmlCompare::compareResults::theOne()->testMode()) //in testmode we run usa locale without thousands separators
	{
		_currentLanguageCode	= defaultLanguageCode;
		_useAlternativeLocale	= true;
		_useThousandSeps		= false;
		_currentAltLanguage		= _defaultLocale.nativeLanguageName();
		_currentAltTerritory	= _defaultLocale.nativeTerritoryName();
		_currencyOverride		= false; //the results tests need one currency: the one the locale brings
	}
	
	if (!LanguageInfo::isLanguageAllowed(_currentLanguageCode)) 
		_currentLanguageCode = defaultLanguageCode;

	if (_currentLanguageCode != defaultLanguageCode)
	{
		// Load all translated language files for specific language
		loadQmFilesForLanguage(_currentLanguageCode);
		
		setDefaultLocaleFromCurrent();
		
		_qml->retranslate();
	}
}

void LanguageModel::fillAltOptions()
{
	QList<QLocale> allLocales = QLocale::matchingLocales(
				QLocale::AnyLanguage,
				QLocale::AnyScript,
				QLocale::AnyCountry);
	
	QSet<QString> nativeLanguageNames;
	_nativeLanguageNameToEnum.clear();
	
	for(QLocale & l : allLocales)
	{
		_nativeLanguageNameToEnum[l.nativeLanguageName()] = l.language();
		nativeLanguageNames.insert(l.nativeLanguageName());
	}
	nativeLanguageNames.remove("");
	_altLanguages	= QStringList(nativeLanguageNames.begin(),	nativeLanguageNames.end());
	
	std::sort(_altLanguages.begin(), _altLanguages.end(), [](const QString & l, const QString & r)
	{
		return l.toLower() < r.toLower();
	});
	
	fillAltTerritories();
}

QStringList LanguageModel::languageEntryNames() const
{
	QStringList entryNames;

	for(const auto & codeAndInfo : _languages)	//A std::map keyed on the language code, so this comes out in the same order as the model behind the preferences
		entryNames.push_back(codeAndInfo.second.entryName);

	return entryNames;
}

QLocale LanguageModel::localeForEntryName(const QString & entryName) const
{
	for(const auto & codeAndInfo : _languages)
		if(codeAndInfo.second.entryName == entryName)
			return codeAndInfo.second.locale;

	return _defaultLocale;
}

QString LanguageModel::entryNameForLocale(const QLocale & locale) const
{
	//Chinese is offered twice (zh_Hans and zh_Hant), so the script gets to decide before the language alone does
	for(const auto & codeAndInfo : _languages)
		if(codeAndInfo.second.locale.language() == locale.language() && codeAndInfo.second.locale.script() == locale.script())
			return codeAndInfo.second.entryName;

	for(const auto & codeAndInfo : _languages)
		if(codeAndInfo.second.locale.language() == locale.language())
			return codeAndInfo.second.entryName;

	return "";	//JASP is not translated into this language, so the preferences do not offer it either
}

QStringList LanguageModel::territoriesForLanguage(const QString & nativeLanguageName) const
{
	const QLocale::Language languageChosen = _nativeLanguageNameToEnum.count(nativeLanguageName) ? _nativeLanguageNameToEnum.at(nativeLanguageName) : _defaultLocale.language();

	QSet<QString> nativeTerritoryNames;

	for(const QLocale & l : QLocale::matchingLocales(languageChosen, QLocale::AnyScript, QLocale::AnyTerritory))
		nativeTerritoryNames.insert(l.nativeTerritoryName());

	nativeTerritoryNames.remove("");

	QStringList territories(nativeTerritoryNames.begin(), nativeTerritoryNames.end());

	std::sort(territories.begin(), territories.end(), [](const QString & l, const QString & r)
	{
		return l.toLower() < r.toLower();
	});

	return territories;
}

QLocale LanguageModel::localeForNames(const QString & nativeLanguageName, const QString & nativeTerritoryName) const
{
	const QLocale::Language	languageChosen	= _nativeLanguageNameToEnum.count(nativeLanguageName) ? _nativeLanguageNameToEnum.at(nativeLanguageName) : _defaultLocale.language();
	const QLocale			byDefault		= QLocale(languageChosen);
	std::optional<QLocale>	named;

	//Some names stand for a single territory ("español de México", "British English"), so the name decides first: in the territory
	//asked for when it goes by that name there, else the default of the language when that one does, else wherever it goes by that name.
	for(const QLocale & l : QLocale::matchingLocales(languageChosen, QLocale::AnyScript, QLocale::AnyTerritory))
		if(l.nativeLanguageName() == nativeLanguageName)
		{
			if(l.nativeTerritoryName() == nativeTerritoryName)
				return l;

			if(!named)
				named = l;
		}

	if(byDefault.nativeLanguageName() == nativeLanguageName)
		return byDefault;

	return named ? *named : localeForTerritory(languageChosen, nativeTerritoryName);
}

QLocale LanguageModel::localeForTerritory(QLocale::Language language, const QString & nativeTerritoryName) const
{
	for(const QLocale & l : QLocale::matchingLocales(language, QLocale::AnyScript, QLocale::AnyTerritory))
		if(l.nativeTerritoryName() == nativeTerritoryName)
			return l;

	return QLocale(language);
}

void LanguageModel::fillAltTerritories()
{
	QLocale::Language languageChosen = _currentAltLanguage == "" ? _defaultLocale.language() : _nativeLanguageNameToEnum[_currentAltLanguage];
	
	QList<QLocale> languageLocales = QLocale::matchingLocales(
				languageChosen,
				QLocale::AnyScript,
				QLocale::AnyCountry);
	
	bool				previouslyChosenTerritoryFound	= false;
	QLocale::Territory	prevTer							= _nativeTerritoryNameToEnum.count(_currentAltTerritory) ? _nativeTerritoryNameToEnum.at(_currentAltTerritory) : QLocale::Territory::AnyTerritory;

	//At startup the map is still empty and _currentAltTerritory comes from the settings, named in the chosen language
	if(prevTer == QLocale::Territory::AnyTerritory)
		for(const QLocale & l : languageLocales)
			if(l.nativeTerritoryName() == _currentAltTerritory)
				prevTer = l.territory();

	_nativeTerritoryNameToEnum.clear();

	for(QLocale & l : languageLocales)
	{
		_nativeTerritoryNameToEnum [l.nativeTerritoryName()] = l.territory();
		
		if(prevTer == l.territory())		
			previouslyChosenTerritoryFound	= true;
	}
	
	_altTerritories = territoriesForLanguage(_currentAltLanguage == "" ? _defaultLocale.nativeLanguageName() : _currentAltLanguage);
	
	emit altTerritoriesChanged();
	
	
	if(!previouslyChosenTerritoryFound || _currentAltTerritory == "" || prevTer == QLocale::Territory::AnyTerritory)
		_currentAltTerritory = QLocale(languageChosen).nativeTerritoryName();
	else if(prevTer != QLocale::Territory::AnyTerritory)
		_currentAltTerritory = QLocale(languageChosen, prevTer).nativeTerritoryName();
	

	emit currentAltTerritoryChanged();
}

QVariant LanguageModel::data(const QModelIndex &index, int role) const
{
	if (index.row() < 0 || index.row() >= rowCount())
		return QVariant();

	
	QString languageCode = std::next(_languages.begin(), index.row())->first;

	QString result;
	switch(role)
	{
	case NameRole:
	case Qt::DisplayRole:
	case LabelRole:
	case ValueRole:			result = _languages.at(languageCode).entryName; break;
	case NationFlagRole:	result = "qrc:/translations/images/flag_" + languageCode + ".png"; break;
	case LocalNameRole:		result = languageCode; break;
	default: result = "";
	}

	return result;

}

QHash<int, QByteArray> LanguageModel::roleNames() const
{
	static const auto roles = QHash<int, QByteArray>{
		{	NameRole,		"name"					},
		{	LabelRole,		"label"					},
		{	ValueRole,		"value"					},
		{	NationFlagRole,	"iconfile"				},
		{	LocalNameRole,	"languageIdentifier"	}
	};

	return roles;

}

void LanguageModel::setCurrentLanguage(QString language)
{
	//The setters here keep their own copy of the setting, so one that an admin enforced would hold until the next start
	if(resultXmlCompare::compareResults::theOne()->testMode() || Settings::isForced(Settings::PREFERRED_LANGUAGE))
		return;
	
	QString languageCode = language.split(" ")[0];
	if (languageCode == _currentLanguageCode || languageCode.isEmpty() || !_languages.count(languageCode))
		return;

	_currentLanguageCode = languageCode;

	if (_currentLanguageCode == LanguageInfo::getLanguageCode(_defaultLocale))	removeTranslators();
	else																		loadQmFilesForLanguage(_currentLanguageCode);

	refreshAll();
}

void LanguageModel::setDefaultLocaleFromCurrent()
{
	setAlternativeLocaleStatic();
	
	QColumnUtils::setCallbacksAndDefaultLocale(currentLocale(), useThousandSeps(), currencySymbol());
	
	emit currentLocaleChanged(currentLocale().bcp47Name(), useThousandSeps());
	emit exampleFormattingChanged();
}

void LanguageModel::refreshAll()
{
	//prepare for language change
	emit aboutToChangeLanguage();								//asks all analyses to abort and to block refresh
	ResultsJsInterface::singleton()->setResultsLoaded(false);	//So that javascript starts queueing any Js (such as title changed of an analysis) until the page is reloaded
	
	setDefaultLocaleFromCurrent();
	_emitCurrencyChanged();										//the currency belonging to the locale may have changed as well

	//On linux it somehow ignores the newer settings, so instead of pausing we kill the engines... https://github.com/jasp-stats/jasp-test-release/issues/1046
	//But I do not know if it necessary, because the modules-translations aren't working.
//#ifdef __gnu_linux__
//	emit stopEngines();
//#else
//	emit pauseEngines();										//Hopefully avoids process being called while we are in the middle of changing the language
//#endif

	//Seemingly there are two possible race conditions on translations that can be fixed by just killing the engines
	//Which is fine since retranslation is not a common occurence anyway.
	emit stopEngines();

	_qml->retranslate();
	if(!resultXmlCompare::compareResults::theOne()->testMode())
	{
		Settings::setValue(Settings::PREFERRED_LANGUAGE ,	currentLanguageCode());
		Settings::setValue(Settings::PREFERRED_COUNTRY,		currentLocale().country());
	}
	_shouldEmitLanguageChanged = true;

	ResultsJsInterface::singleton()->resetResults();
	
	//resumeEngines() will be emitted in resultsPageLoaded
	
	emit languageChangeDone();
}

void LanguageModel::setUseAlternativeLocale(bool useIt)
{
	if(_useAlternativeLocale == useIt || resultXmlCompare::compareResults::theOne()->testMode() || Settings::isForced(Settings::USE_ALT_LOCALE))
		return;
		
	_useAlternativeLocale = useIt;
	
	Settings::setValue(Settings::USE_ALT_LOCALE ,	_useAlternativeLocale);
	
	emit useAlternativeLocaleChanged();
	refreshAll();
}

void LanguageModel::resultsPageLoaded()
{
	if(!_shouldEmitLanguageChanged)
		return;
	
	_shouldEmitLanguageChanged = false;
	emit currentLanguageChanged();
	emit currentLocaleChanged(currentLocale().bcp47Name(), useThousandSeps());
	emit resumeEngines();
}

bool LanguageModel::isValidLocaleName(const QString& filename, QLocale& locale, QString& languageCode)
{
	//Checks if the filename has a proper localename suffix for a valid CLocale::Language
	//https://en.wikipedia.org/wiki/List_of_ISO_639-1_codes
    //We use the two letter code in the qm filename

	int		start		= filename.indexOf('-');
	QString localeName	= filename.mid(start + 1);
	int		end			= localeName.lastIndexOf('.');

	languageCode = localeName.left(end);
	locale = QLocale(languageCode);

	return LanguageInfo::isLanguageAllowed(languageCode);
}

void LanguageModel::loadModuleTranslationFiles(Modules::DynamicModule *dyn)
{
	//Log::log() << "LanguageModel::loadModuleTranslationFile called for module: " << (dyn ? dyn->name() : "NULL") << std::endl;

	bool result;
	QLocale loc;
	QString languageCode;
	bool newfileloaded = false;

	//Get qm folder as subfolder from qml folder
	QString qmFolder = QString::fromStdString(dyn->qmlFilePath("")) + "translations";

	QDirIterator qdi(qmFolder, QStringList() << "*.qm" << "*.QM");

	while (qdi.hasNext())
	{
		qdi.next();
		QFileInfo fi = qdi.fileInfo();

		//Can QLocale be found from localname suffix?
		if (!isValidLocaleName(fi.fileName(), loc, languageCode))
		{
			Log::log() << "Invalid translation file found with name: " << fi.fileName().toStdString()  << std::endl ;
			continue;
		}

		if (!_languages.count(languageCode))
		{
			Log::log() << "Not a Jasp supported language in: " << fi.fileName().toStdString()  << std::endl ;
			continue;
		}

		LanguageInfo & li = _languages[languageCode];
		QString addFile = fi.filePath();
		li.qmFilenames.push_back(addFile);

		if (languageCode != _currentLanguageCode)
		{
			//Module language differs from Jasp language. Just add to qmFiles for further use.			
			//Log::log() << "The translation for module '" << dyn->name() << "' with " << fi.fileName().toStdString() << " does not support the current language "<<  currentLanguageInfo().languageName << std::endl ;
		}
		else
		{
			newfileloaded = true;
			loadQmFile(fi.filePath());
		}
	}
	if (newfileloaded)
	{
		result = _mApp->installTranslator(_mTranslator);
		_qml->retranslate();
	}

}

void LanguageModel::findQmFiles()
{	
	QDir dir(_qmLocation);
	QLocale loc;
	QString languageCode;

	QDirIterator qdi(_qmLocation, QStringList() << "*.qm" << "*.QM");

	if(!qdi.hasNext())
		throw std::runtime_error("Could not find *any* qm-files!");

	while (qdi.hasNext())
	{
		qdi.next();

		QFileInfo fi = qdi.fileInfo();

		Log::log() << "Checking qm file: " << fi.absoluteFilePath() << std::endl;

		if (!isValidLocaleName(fi.fileName(), loc, languageCode))
		{
			Log::log() << "Invalid translation file found with name: " << fi.fileName().toStdString()  << std::endl ;
			continue;
		}

		if (!_languages.count(languageCode))
		{
			Log::log() << "Language (" << QLocale::languageToString(loc.language()) << ") not registered in LanguageModel, adding it now" << std::endl;
			_languages[languageCode] = LanguageInfo(loc, languageCode, fi.filePath());
		}
		else
		{
			Log::log() << "More translated language files for a language that was already register in LanguageModel" << std::endl;
			_languages[languageCode].qmFilenames.push_back(fi.filePath());
		}
	}

}

void LanguageModel::loadQmFilesForLanguage(const QString& languageCode)
{
	LanguageInfo & li = _languages[languageCode];

	for (const QString & qmfilename: li.qmFilenames)
		loadQmFile(qmfilename);

}

void LanguageModel::loadQmFile(const QString& filename)
{
	Log::log() << "loadQmFile(" << filename << ")" << std::endl;

	QFileInfo fi(filename);

	QTranslator *qtran = new QTranslator();

	if (!qtran->load(filename))
	{
		Log::log() << "Unable to load translation file: " << fi.filePath()  << std::endl ;
		delete qtran;
		return;
	}

	_translators.push_back(qtran);
	_mApp->installTranslator(qtran);

}

void LanguageModel::removeTranslators()
{
	Log::log() << "LanguageModel::removeTranslators()" << std::endl;

	for (QTranslator *qtran: _translators)
	{
		_mApp->removeTranslator( qtran);
		delete qtran;
	}
	_translators.clear();

}

QString LanguageModel::currentLanguage() const
{
	return _languages.at(_currentLanguageCode).entryName;
}

const QLocale & LanguageModel::currentLocale() const
{
	
	return useAlternativeLocale() ? _alternativeLocale : _languages.at(_currentLanguageCode).locale;
}

bool LanguageModel::hasDefaultLanguage() const
{
	return _languages.at(_currentLanguageCode).locale == _defaultLocale;
}

QString LanguageModel::currentAltLanguage() const
{
	return _currentAltLanguage;
}

void LanguageModel::setCurrentAltLanguage(const QString &newCurrentAltLanguage)
{
	if (_currentAltLanguage == newCurrentAltLanguage || Settings::isForced(Settings::ALT_LOCALE_LANGUAGE))
		return;
	
	_currentAltLanguage = newCurrentAltLanguage;
	emit currentAltLanguageChanged();
	
	Settings::setValue(Settings::ALT_LOCALE_LANGUAGE, _currentAltLanguage);

	fillAltTerritories();

	//fillAltTerritories() may pick another territory, or the same one under this language's name, so store that too
	Settings::setValue(Settings::ALT_LOCALE_REGION, _currentAltTerritory);

	refreshAll();
}


QString LanguageModel::currentAltTerritory() const
{
	return _currentAltTerritory;
}

QString LanguageModel::exampleFormatting() const
{
	QLocale cur = currentLocale();
	
	QStringList examples;
	
	examples.push_back(QColumnUtils::doubleToString(1.234567890));
	examples.push_back(QColumnUtils::doubleToString(12345.67890));
	examples.push_back(QColumnUtils::doubleToString(1234567890));
	examples.push_back(QColumnUtils::currencyString(10000000.10, currencySymbol()));
	//Dates and datetimes render through the interface locale, exactly the way the data editor shows them:
	examples.push_back(tq(ColumnUtils::dateToString(19737,		false,	"",	true)));	//a date: 2024-01-15
	examples.push_back(tq(ColumnUtils::dateToString(1705314600,	true,	"",	true)));	//a datetime: 2024-01-15 10:30 (UTC)
	
	return examples.join("\n");
	
}

void LanguageModel::setCurrentAltTerritory(const QString &newCurrentAltTerritory)
{
	if (_currentAltTerritory == newCurrentAltTerritory || Settings::isForced(Settings::ALT_LOCALE_REGION))
		return;
	
	_currentAltTerritory = newCurrentAltTerritory;
	emit currentAltTerritoryChanged();
	
	Settings::setValue(Settings::ALT_LOCALE_REGION, _currentAltTerritory);
	
	refreshAll();
}

bool LanguageModel::useThousandSeps() const
{
	return _useThousandSeps;
}

void LanguageModel::setUseThousandSeps(bool newUseThousandSeps)
{
	if (_useThousandSeps == newUseThousandSeps || Settings::isForced(Settings::USE_THOUSAND_SEPARATORS))
		return;
	
	_useThousandSeps = newUseThousandSeps;
	emit useThousandSepsChanged();
	emit currentLocaleChanged(currentLocale().bcp47Name(), useThousandSeps());
	
	Settings::setValue(Settings::USE_THOUSAND_SEPARATORS, _useThousandSeps);
	
	refreshAll();
}

QString LanguageModel::currencyCode() const
{
	return _currencyOverride ? _currencyCode : currentLocale().currencySymbol(QLocale::CurrencyIsoCode);
}

QString LanguageModel::currencySymbol() const
{
	return _currencyOverride ? _currencySymbol : currentLocale().currencySymbol();
}

void LanguageModel::_emitCurrencyChanged()
{
	//Re-arm the formatting callbacks as well, so that QColumnUtils::currencyString without a symbol uses the currency chosen here
	QColumnUtils::setCallbacksAndDefaultLocale(currentLocale(), useThousandSeps(), currencySymbol());
	
	emit currencyChanged(currencyCode(), currencySymbol());
	emit exampleFormattingChanged();
}

void LanguageModel::setCurrencyOverride(bool overrideIt)
{
	if (_currencyOverride == overrideIt || resultXmlCompare::compareResults::theOne()->testMode() || Settings::isForced(Settings::CURRENCY_OVERRIDE))
		return;
	
	//The locale's currency, read before the override flips on: currencyCode()/currencySymbol() answer the override once it is set
	const QString	derivedCode		= currencyCode(),
					derivedSymbol	= currencySymbol();
	
	_currencyOverride = overrideIt;
	
	if(_currencyOverride)
	{
		//Seed the fields with the currency the locale brings, so the user starts editing from
		//there - except what an admin forced: those values were loaded by initialize() and
		//Settings::setValue refuses the write, so seeding would silently replace them in memory
		//for the whole session (review of the currency-preference PR).
		if(!Settings::isForced(Settings::CURRENCY_CODE))
		{
			_currencyCode = derivedCode;
			Settings::setValue(Settings::CURRENCY_CODE, _currencyCode);
		}
		if(!Settings::isForced(Settings::CURRENCY_SYMBOL))
		{
			_currencySymbol = derivedSymbol;
			Settings::setValue(Settings::CURRENCY_SYMBOL, _currencySymbol);
		}
	}
	
	Settings::setValue(Settings::CURRENCY_OVERRIDE, _currencyOverride);
	
	emit currencyOverrideChanged(_currencyOverride);
	_emitCurrencyChanged();
}

QString LanguageModel::codeFollowingSymbol(const QString & currentCode, const QString & newSymbol)
{
	//When the symbol is the usual one for the current code, or is shared by several codes (like
	//"$" or "kr"), the code stays: only a symbol that identifies exactly one code switches it.
	//codeForSymbol returns the *first* match, so following it blindly turned DKK into SEK on
	//"kr" and CAD into USD on "$" (review of the currency-preference PR).
	if(CurrencyTable::symbolForCode(currentCode) == newSymbol)
		return currentCode;

	const QString code = CurrencyTable::uniqueCodeForSymbol(newSymbol);
	return code.isEmpty() ? currentCode : code;
}

bool LanguageModel::setCurrencyCode(const QString & newCode)
{
	if(!_currencyOverride || Settings::isForced(Settings::CURRENCY_CODE))
		return false;
	
	const QString code = newCode.trimmed().toUpper();
	
	if(code == _currencyCode)
		return true;
	
	if(!CurrencyTable::isValidCode(code))
		return false;
	
	_currencyCode	= code;
	_currencySymbol	= CurrencyTable::symbolForCode(code);
	
	Settings::setValue(Settings::CURRENCY_CODE,		_currencyCode);
	Settings::setValue(Settings::CURRENCY_SYMBOL,	_currencySymbol);
	
	_emitCurrencyChanged();
	
	return true;
}

bool LanguageModel::setCurrencySymbol(const QString & newSymbol)
{
	if(!_currencyOverride || Settings::isForced(Settings::CURRENCY_SYMBOL))
		return false;
	
	const QString symbol = newSymbol.trimmed();
	
	if(symbol.isEmpty())
		return false;
	
	if(symbol == _currencySymbol)
		return true;
	
	_currencySymbol = symbol;

	//The code follows only a symbol that identifies exactly one currency (see codeFollowingSymbol)
	const QString code = codeFollowingSymbol(_currencyCode, symbol);

	if(code != _currencyCode)
	{
		_currencyCode = code;
		Settings::setValue(Settings::CURRENCY_CODE, _currencyCode);
	}

	Settings::setValue(Settings::CURRENCY_SYMBOL, _currencySymbol);
	
	_emitCurrencyChanged();
	
	return true;
}
