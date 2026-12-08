//
// Copyright (C) 2026 University of Amsterdam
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
#include "csvpreviewmodel.h"
#include "utilities/desktopcommunicator.h"
#include "qutils.h"
#include "columnutils.h"
#include "jasptheme.h"
#include "utilities/languagemodel.h"
#include <QScopedValueRollback>
#include <QRegularExpression>

CsvPreviewModel::CsvPreviewModel(QObject *parent) : QAbstractTableModel(parent)
{
	_parser = new CSVParser(',', true);
	resetLocaleToInterface();

}

CsvPreviewModel::~CsvPreviewModel()
{
	// CSVParser is a QObject with parent-child relationship, automatic cleanup
}

QStringList CsvPreviewModel::languages() const
{
	//LanguageModel already has both of these, no reason to enumerate anything here.
	//Hundreds of languages are hard to pick from, so this offers the same short list as Preferences/Interface until More languages is ticked.
	if(!LanguageModel::lang())
		return QStringList();

	return _moreLanguages ? LanguageModel::lang()->altLanguages() : LanguageModel::lang()->languageEntryNames();
}

QString CsvPreviewModel::_languageNameFor(const QLocale & locale) const
{
	if(!LanguageModel::lang())
		return "";

	if(_moreLanguages)
		return locale.nativeLanguageName();

	const QString entryName = LanguageModel::lang()->entryNameForLocale(locale);

	//A language JASP is not translated into has no entry in the short list, so fall back on the language of the interface
	return entryName.isEmpty() ? LanguageModel::lang()->currentLanguage() : entryName;
}

void CsvPreviewModel::setMoreLanguages(bool moreLanguages)
{
	if(_moreLanguages == moreLanguages)
		return;

	QScopedValueRollback<bool> settingLocale(_settingLocale, true); //See _setLocale

	const QLocale wasUsing = _importLocale;

	_moreLanguages = moreLanguages;

	emit moreLanguagesChanged();
	emit languagesChanged();	//The dropdown switches between the short and the complete list

	//Both lists name the same locale differently, so the names have to be derived again either way
	QLocale keepUsing = wasUsing;

	//The short list offers the languages JASP speaks, each in the territory of its entry only, as any other territory would hide behind
	//the name of the entry. So unticking More languages keeps the language if JASP speaks it, and otherwise falls back on that of the interface.
	if(!_moreLanguages && LanguageModel::lang())
	{
		const QString entryName = LanguageModel::lang()->entryNameForLocale(wasUsing);
		keepUsing = LanguageModel::lang()->localeForEntryName(entryName.isEmpty() ? LanguageModel::lang()->currentLanguage() : entryName);
	}

	_setLocale(keepUsing);
}

void CsvPreviewModel::setRawData(const QString &data)
{
	if (_rawData == data) return;
	_rawData = data;
	emit rawDataChanged();
	updateInternalStructure();
}

void CsvPreviewModel::setDelimiter(QChar delim)
{
	if (_delimiter == delim) return;
	_delimiter = delim;
	_parser->setDelimiter(delim.toLatin1());
	_typeOverrides.clear();	//Another split: these are not the same columns anymore, whatever was picked for the previous ones
	emit delimiterChanged();
	updateInternalStructure();
}

void CsvPreviewModel::setDelimiterFromChar(char delim)
{
	setDelimiter(QChar(delim));
}

void CsvPreviewModel::preparePreview(const QString &data, char delimiter)
{
	_typeOverrides.clear();	//A new file starts without the picks of the previous one
	setDelimiter(QChar(delimiter));
	setRawData(data);
	setVisible(true);
	resetLocaleToInterface(); //Every import starts from the locale the user works in, whatever they chose for the previous file
}

void CsvPreviewModel::resetLocaleToInterface()
{
	QScopedValueRollback<bool> settingLocale(_settingLocale, true); //See _setLocale

	const QLocale interfaceLocale = _interfaceLocale();

	//An alternative locale that is not the locale of an entry in the short list (Deutsch/Schweiz say) would hide there behind the name
	//of an entry ("de - Deutsch"), so then the dialog opens on the complete list, which shows its territory as well.
	if(!_moreLanguages && LanguageModel::lang() && LanguageModel::lang()->localeForEntryName(LanguageModel::lang()->entryNameForLocale(interfaceLocale)) != interfaceLocale)
	{
		_moreLanguages = true;
		emit moreLanguagesChanged();
	}

	emit languagesChanged(); //Preferences may have been given another language since the previous import

	_setLocale(interfaceLocale);
}

QLocale CsvPreviewModel::_interfaceLocale() const
{
	//The locale the rest of JASP reads numbers with, which is the alternative locale of the preferences when one is set.
	//Without a LanguageModel there is no interface to take it from (unit tests), and then plain C is the honest default
	return LanguageModel::lang() ? LanguageModel::lang()->currentLocale() : QLocale::c();
}

void CsvPreviewModel::_setLocale(const QLocale & locale)
{
	//The dropdowns write whatever they show back through setLanguage and setTerritory, also while they are still catching up
	//with a list that changed underneath them and briefly show its first entry. That must not overrule the locale set here.
	QScopedValueRollback<bool> settingLocale(_settingLocale, true);

	//Single point where the locale changes: the two names shown in the dropdowns are derived from it, never the other way around
	_importLocale	= locale;
	_language		= _languageNameFor(locale);
	_territories	= LanguageModel::lang() ? LanguageModel::lang()->territoriesForLanguage(locale.nativeLanguageName()) : QStringList();
	_territory		= locale.nativeTerritoryName();

	emit languageChanged();
	emit territoriesChanged();
	emit territoryChanged();

	_refreshPreview();
}

void CsvPreviewModel::_refreshPreview()
{
	updateInternalStructure();

	emit parseExampleChanged();
}

void CsvPreviewModel::setLanguage(const QString & language)
{
	if(_settingLocale || _language == language || language == "" || !LanguageModel::lang())
		return;

	//The two lists name languages differently: the short one like the preferences do ("en - American English"), the complete one natively,
	//where some names stand for a territory of their own ("español de México") and others keep the territory picked when they are spoken there
	_setLocale(_moreLanguages	? LanguageModel::lang()->localeForNames(language, _territory)
								: LanguageModel::lang()->localeForEntryName(language));
}

void CsvPreviewModel::setTerritory(const QString & territory)
{
	if(_settingLocale || _territory == territory || territory == "")
		return;

	//The language shown, as spoken in the territory picked, which can give it another (regional) name: español and México make español de México.
	//Territories are only offered next to the complete list, the short list holds the locales of its entries (see setMoreLanguages).
	if(_moreLanguages && LanguageModel::lang())
		_setLocale(LanguageModel::lang()->localeForTerritory(_importLocale.language(), territory));
}

bool CsvPreviewModel::_readNumber(const QString & text, double & number) const
{
	return QColumnUtils::readNumber(fq(text), number, QColumnUtils::stringToDoubleFor(_importLocale)); //Just like CSVImportColumn::valueLookup
}

QString CsvPreviewModel::parseExample() const
{
	//Values picked to show what the decimal- and group-separators of the chosen locale do to a number. What they are is written the way
	//the interface writes numbers, like the table does, but without thousand separators: "86,298" and "86298" can only be read one way.
	static const QStringList samples = { "86.298", "86,298", "1.234,56", "1,234.56" };

	QStringList lines;

	for(const QString & sample : samples)
	{
		double	value		= 0;
		bool	isNumber	= _readNumber(sample, value);

		lines.push_back(sample + "  \u2192  " + (isNumber ? QColumnUtils::doubleToString(value, false) : tr("text")));
	}

	return lines.join("\n");
}

void CsvPreviewModel::updateLocale()
{
	updateInternalStructure();
}

void CsvPreviewModel::updateInternalStructure()
{
	beginResetModel();

	if (_rawData.isEmpty())
	{
		_grid.clear();
		_detectedTypes.clear();
		_detectedCodes.clear();
		endResetModel();
		emit clearTableForResize();
		emit columnTypesChanged();
		return;
	}

	// Parse using CSVParser
	_grid = _parser->parse(_rawData.toStdString());

	//And detect what each column is, with the same functions the import will read it with
	_detectColumnTypes();

	endResetModel();
	emit clearTableForResize();
	emit columnTypesChanged();
}

///The currency signs JASP knows, with the ISO code each one stands for. Only signs the import strips, so
///detection and import agree (see ColumnUtils::getCurrencyValue)
static const std::vector<std::pair<QString, std::string>> & currencySigns()
{
	static const std::vector<std::pair<QString, std::string>> signs = {
		{ "€", "EUR" },	{ "$", "USD" },	{ "£", "GBP" },	{ "¥", "JPY" },	{ "₹", "INR" },
		{ "₩", "KRW" },	{ "₺", "TRY" },	{ "₽", "RUB" },	{ "₴", "UAH" },	{ "₪", "ILS" },
		{ "฿", "THB" },	{ "₫", "VND" },	{ "₱", "PHP" },	{ "₦", "NGN" },	{ "₨", "PKR" },
		{ "₡", "CRC" },	{ "₭", "LAK" },	{ "₮", "MNT" },	{ "₲", "PYG" }
	};

	return signs;
}

///ISO codes a currency can be written with as a word of its own ("5 USD", not "STUDY"): standalone words only
static const QRegularExpression & currencyCodeWords()
{
	static const QRegularExpression words("\\b(USD|EUR|GBP|JPY|CHF|CAD|AUD|NZD|SEK|NOK|DKK|ISK|PLN|CZK|HUF|RON|BGN|TRY|RUB|UAH|INR|KRW|CNY|SGD|HKD|BRL|MXN|ARS|CLP|COP|ZAR|NGN|ILS|SAR|AED|THB|VND|IDR|MYR|PHP)\\b");
	return words;
}

void CsvPreviewModel::_detectColumnTypes()
{
	const int cols = columnCount();
	const int rows = rowCount();

	_detectedTypes.assign(size_t(cols), columnType::unknown);
	_detectedCodes.assign(size_t(cols), QString());

	if(cols == 0 || rows < 2)	//Nothing but the header: no data to look at
		return;

	//The import reads amounts in the locale picked for this file, exactly like it reads plain numbers there
	const ColumnUtils::toDoubleF readNumbersAs = QColumnUtils::stringToDoubleFor(_importLocale);

	for(int c = 0; c < cols; c++)
	{
		bool	anyValue			= false,
				allDates			= true,		//Every value parses as a date, with or without a time part
				anyWithTime			= false,	//At least one value carries a time part
				anyCurrencySign		= false;	//At least one value carries a currency sign or code
		std::map<std::string, int> codesSeen;	//How often each candidate currency code turned up
		std::vector<std::string> values;		//The non-empty raw values, for the currency check below

		for(int r = 1; r < rows; r++)
		{
			if(c >= int(_grid[r].size()))
				continue;

			const QString cell = QString::fromStdString(_grid[r][c]);

			if(cell.isEmpty())
				continue;

			anyValue = true;
			const std::string raw = fq(cell);
			values.push_back(raw);

			double parsed;
			const bool	dateOk		= ColumnUtils::getDateValue(raw, parsed, false),
						dateTimeOk	= ColumnUtils::getDateValue(raw, parsed, true);

			allDates		= allDates && (dateOk || dateTimeOk);
			//A time part sits behind the date, separated by a T or a space (which the pure parser ignores
			//when asked for a date only)
			anyWithTime		= anyWithTime || (dateTimeOk && raw.size() > 10 && (raw[10] == 'T' || raw[10] == ' '));

			for(const auto & [sign, code] : currencySigns())
				if(cell.contains(sign))
				{
					anyCurrencySign = true;
					codesSeen[code]++;
				}

			const QRegularExpressionMatch codeWord = currencyCodeWords().match(cell);
			if(codeWord.hasMatch())
			{
				anyCurrencySign = true;
				codesSeen[fq(codeWord.captured(1))]++;
			}
		}

		if(!anyValue)
			continue;	//An empty column is sniffed by the import, like it always was

		if(allDates)
		{
			_detectedTypes[c] = anyWithTime ? columnType::datetime : columnType::date;
			continue;
		}

		if(anyCurrencySign)
		{
			//The most common sign decides the code the column gets (an unknown one gives no code)
			std::string	bestCode;
			int			bestCount = 0;

			for(const auto & [code, count] : codesSeen)
				if(count > bestCount)
				{
					bestCount	= count;
					bestCode	= code;
				}

			//Every value has to parse as an amount of that currency for the column to be one
			bool allAmounts = true;

			for(const std::string & raw : values)
			{
				double amount;

				if(!ColumnUtils::getCurrencyValue(raw, bestCode, amount, readNumbersAs))
				{
					allAmounts = false;
					break;
				}
			}

			if(allAmounts)
			{
				_detectedTypes[c]	= columnType::currency;
				_detectedCodes[c]	= tq(bestCode);
			}
		}
	}
}

QVariantMap CsvPreviewModel::_columnDecision(int column) const
{
	if(column < 0 || column >= int(_detectedTypes.size()))
		return QVariantMap();

	const auto	overrideIt	= _typeOverrides.find(column);
	const columnType decided	= overrideIt != _typeOverrides.end() ? overrideIt->second : _detectedTypes[size_t(column)];

	if(decided == columnType::unknown)
		return QVariantMap();	//Automatic without anything detected: the import sniffs it like before

	QVariantMap decision;

	decision["type"] = int(decided);

	if(decided == columnType::currency)
		decision["code"] = _detectedCodes[size_t(column)];	//The code comes from the data, a pick only changes the type

	return decision;
}

QVariantList CsvPreviewModel::_columnDecisions() const
{
	QVariantList decisions;

	for(int c = 0; c < columnCount(); c++)
		decisions.push_back(_columnDecision(c));

	return decisions;
}

void CsvPreviewModel::cycleColumnType(int column)
{
	if(column < 0 || column >= int(_detectedTypes.size()))
		return;

	//What clicking cycles through; unknown is automatic again, i.e. whatever the data looks like
	static const columnType cycle[] = { columnType::currency, columnType::date, columnType::datetime, columnType::scale, columnType::nominal, columnType::unknown };

	const auto	overrideIt	= _typeOverrides.find(column);
	columnType	current		= overrideIt != _typeOverrides.end() ? overrideIt->second : _detectedTypes[size_t(column)];

	size_t next = 0;
	for(size_t i = 0; i < std::size(cycle); i++)
		if(cycle[i] == current)
		{
			next = (i + 1) % std::size(cycle);
			break;
		}

	if(cycle[next] == columnType::unknown)
		_typeOverrides.erase(column);	//Automatic: forget the pick, what the data looks like applies
	else
		_typeOverrides[column] = cycle[next];

	emit dataChanged(index(0, column), index(0, column));
	emit columnTypesChanged();
}

int CsvPreviewModel::rowCount(const QModelIndex &) const
{
	return _grid.size();
}

int CsvPreviewModel::columnCount(const QModelIndex &) const
{
	if (_grid.empty()) 
		return 0;
	
	// Find the max number of columns across all rows to ensure a rectangular grid
	int maxCols = 0;
	for (const auto &row : _grid)
		if (row.size() > maxCols) 
			maxCols = row.size();
	
	return maxCols;
}

QVariant CsvPreviewModel::data(const QModelIndex &index, int role) const
{
	if (!index.isValid())
		return QVariant();

	int r = index.row();
	int c = index.column();

	//The header cells carry what their column will be imported as
	switch(role)
	{
	case ColumnTypeRole:
	case ColumnTypeFriendlyRole:
	case ColumnTypeIconRole:
	case ColumnTypeOverriddenRole:
	{
		if(r != 0 || c >= int(_detectedTypes.size()))
			//Data cells have no type of their own: an empty string for the ones the header chip reads (so they do not
			//turn undefined in QML), nothing for the rest
			return role == ColumnTypeFriendlyRole || role == ColumnTypeIconRole ? QVariant(QString()) : QVariant();

		const auto		overrideIt	= _typeOverrides.find(c);
		const bool		overridden	= overrideIt != _typeOverrides.end();
		const columnType	decided	= overridden ? overrideIt->second : _detectedTypes[size_t(c)];

		switch(role)
		{
		case ColumnTypeRole:			return int(decided);
		case ColumnTypeOverriddenRole:	return overridden && decided != columnType::unknown;
		case ColumnTypeFriendlyRole:	return decided == columnType::unknown ? QString() : QColumnUtils::getTypeFriendly(decided);
		case ColumnTypeIconRole:		return decided == columnType::unknown ? QString() : JaspTheme::currentIconPath() + getIconFilename(decided, varIconType::DefaultIconType);
		default:						return QVariant();
		}
	}
	default:
		break;
	}

	if (role != Qt::DisplayRole)
		return QVariant();

	// Check if the row exists and if this row has a column at this index
	if (r < _grid.size() && c < _grid[r].size()) {
		QString val = QString::fromStdString(_grid[r][c]);

		if (val.isEmpty()) {
			if (r == 0)
				return QVariant(QString("V") + QString::number(c + 1));
			return QVariant();
		}

		if (r == 0) // Do not change the column names
			return val;

		double dblVal;
		if (_readNumber(val, dblVal))
			return QVariant(QColumnUtils::doubleToString(dblVal));

		// Add quotes to signify that this will be considered as a string
		return QVariant("\"" + val + "\"");
	}

	return QVariant();
}

QHash<int, QByteArray> CsvPreviewModel::roleNames() const
{
	QHash<int, QByteArray> roles;
	roles[Qt::DisplayRole]				= "display";
	roles[ColumnTypeRole]				= "columnType";
	roles[ColumnTypeFriendlyRole]		= "columnTypeName";
	roles[ColumnTypeIconRole]			= "columnTypeIcon";
	roles[ColumnTypeOverriddenRole]		= "columnTypeOverridden";
	return roles;
}

bool CsvPreviewModel::visible() const
{
	return _visible;
}

void CsvPreviewModel::setVisible(bool newVisible)
{
	if (_visible == newVisible)
		return;
	
	_visible = newVisible;
	emit visibleChanged();
	
	if(!_visible)
	{
		//Hand the locale and the per-column type decisions to the importer, which is waiting on another thread for delimiterChosen
		DesktopCommunicator::singleton()->setKnownImportLocale(_importLocale);
		DesktopCommunicator::singleton()->setKnownCsvColumnTypes(_columnDecisions());
		DesktopCommunicator::singleton()->delimiterChosen(_delimiter.toLatin1());
	}
}


