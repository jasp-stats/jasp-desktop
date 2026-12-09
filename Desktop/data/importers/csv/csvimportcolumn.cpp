#include "csvimportcolumn.h"
#include "columnutils.h"
#include "timers.h"
#include "qutils.h"
#include <QLocale>
#include <QRegularExpression>
#include <cmath>

CSVImportColumn::CSVImportColumn(ImportDataSet* importDataSet, std::string name) : ImportColumn(importDataSet, name)
{
}

CSVImportColumn::CSVImportColumn(ImportDataSet *importDataSet, std::string name, long reserve, ColumnUtils::toDoubleF readNumbersAs) : ImportColumn(importDataSet, name), _readNumbersAs(readNumbersAs)
{
	_data.reserve(reserve);
}

CSVImportColumn::~CSVImportColumn()
{
	JASPTIMER_SCOPE(CSVImportColumn::~CSVImportColumn());
	_data.clear();
}

size_t CSVImportColumn::size() const
{
	return _data.size();
}

std::string CSVImportColumn::valueLookup(size_t row) const
{
	if(_data.size() <= row)
		return "";

	const std::string & raw = _data[row];

	if(raw.empty())
		return raw;

	//Decided or not, the value is handed on exactly as the file wrote it: the Column parses it the way it reads its own type (see
	//Column::setValues), so import, sync and user edits interpret identically, and a later type change never needs a reconvert. The only
	//thing normalized here is a plain number when this file's numbers are read in a locale of their own - the Column cannot know that
	//locale (see valuesUseLocale). A value that does not parse as the decided type is counted (see parseFailureCount) and handed on too;
	//the column lands it as missing, the way an unparseable user edit does.
	switch(_decidedType)
	{
	case columnType::currency:
	{
		double amount;
		if(!_amountOf(raw, amount))
			_failedRows.insert(row);
		break;
	}
	case columnType::date:
	case columnType::datetime:
	{
		double dateValue;
		if(!ColumnUtils::getDateValue(raw, dateValue, _decidedType == columnType::datetime))
			_failedRows.insert(row);
		break;
	}
	default:
		break;
	}

	if(!_readNumbersAs)
		return ColumnUtils::doubleToLocale(raw);

	double number;
	return _readNumber(raw, number) ? QLocale::c().toString(number, 'g', 10).toStdString() : raw; //As many digits as doubleToLocale keeps
}

bool CSVImportColumn::_readNumber(const std::string & text, double & number) const
{
	//Infinity and NaN go on as the text they were, the column reads those itself
	return QColumnUtils::readNumber(text, number, _readNumbersAs) && std::isfinite(number);
}

bool CSVImportColumn::_amountOf(const std::string & text, double & amount) const
{
	//The currency's sign/code and whitespace are stripped, what is left is read the way this file writes numbers
	return ColumnUtils::getCurrencyValue(text, _currencyCode, amount, _readNumbersAs) && std::isfinite(amount);
}

void CSVImportColumn::setDecidedType(columnType decided, const std::string & currencyCode)
{
	_decidedType	= decided;
	_currencyCode	= currencyCode;
}

void CSVImportColumn::addValue(const std::string &value)
{
	_data.push_back(value);
}

const std::vector<std::string> &CSVImportColumn::getValues() const
{
	return _data;
}

columnType CSVImportColumn::getColumnType() const
{
	if(_decidedType != columnType::unknown)
		return _decidedType;

	_detectType();

	return _detectedType;
}

std::string CSVImportColumn::currencyCode() const
{
	if(_decidedType == columnType::currency)
		return _currencyCode;

	_detectType();

	return _detectedType == columnType::currency ? _detectedCode : "";
}

void CSVImportColumn::_detectType() const
{
	if(_detected)
		return;

	_detected		= true;
	std::tie(_detectedType, _detectedCode) = detectColumnType(_data, _readNumbersAs);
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

std::pair<columnType, std::string> CSVImportColumn::detectColumnType(const stringvec & values, ColumnUtils::toDoubleF readNumbersAs)
{
	bool					anyValue			= false,
							allDates			= true,		//Every value parses as a date, with or without a time part
							anyWithTime			= false,	//At least one value carries a time part
							anyCurrencySign		= false;	//At least one value carries a currency sign or code
	std::map<std::string, int>	codesSeen;					//How often each candidate currency code turned up
	std::vector<std::string>	nonEmpty;					//The non-empty raw values, for the currency check below

	for(const std::string & raw : values)
	{
		if(raw.empty())
			continue;

		anyValue = true;
		nonEmpty.push_back(raw);

		double parsed;
		const bool	dateOk		= ColumnUtils::getDateValue(raw, parsed, false),
					dateTimeOk	= ColumnUtils::getDateValue(raw, parsed, true);

		allDates		= allDates && (dateOk || dateTimeOk);
		//A time part sits behind the date, separated by a T or a space (which the pure parser ignores
		//when asked for a date only)
		anyWithTime		= anyWithTime || (dateTimeOk && raw.size() > 10 && (raw[10] == 'T' || raw[10] == ' '));

		const QString cell = tq(raw);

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
		return { columnType::unknown, "" };	//An empty column is sniffed by the import, like it always was

	if(allDates)
		return { anyWithTime ? columnType::datetime : columnType::date, "" };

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

		for(const std::string & raw : nonEmpty)
		{
			double amount;

			if(!ColumnUtils::getCurrencyValue(raw, bestCode, amount, readNumbersAs))
			{
				allAmounts = false;
				break;
			}
		}

		if(allAmounts)
			return { columnType::currency, bestCode };
	}

	return { columnType::unknown, "" };
}
