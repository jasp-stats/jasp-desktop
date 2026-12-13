#include "importcolumn.h"
#include "timers.h"
#include "log.h"
#include "qutils.h"
#include <QLocale>
#include <QRegularExpression>
#include <cmath>
#include <tuple>

ImportColumn::ImportColumn(ImportDataSet* importDataSet,  const std::string & name,  const std::string & title)
	: _importDataSet(importDataSet), _name(stringUtils::trimAndRemoveEscapes(name)), _title(stringUtils::trimAndRemoveEscapes(title))
{
}

ImportColumn::~ImportColumn()
{
	JASPTIMER_SCOPE(ImportColumn::~ImportColumn());
}

const std::string & ImportColumn::name() const
{
	return _name;
}



const std::string & ImportColumn::title() const
{
	return _title;
}

void ImportColumn::setName(const std::string & name)
{
	if(!_name.empty())
		Log::log() << "Changing name of column from '" << _name << "' to '" << name << "'\n." << std::endl;

	_name = stringUtils::trimAndRemoveEscapes(name);
}

void ImportColumn::setTitle(const std::string & title)
{
	_title = stringUtils::trimAndRemoveEscapes(title);
}

bool ImportColumn::containsAnythingAtAll()
{
	if(_name != "" || _title != "")
		return true;
	
	for(auto & v : allValuesAsStrings())
		if(v != "")
			return true;
	
	for(auto & l : allLabelsAsStrings())
		if(l != "")
			return true;	
	
	return false;
}

columnType ImportColumn::getColumnType() const
{
	_detectColumnType();

	return _detectedType;
}

std::string ImportColumn::currencyCode() const
{
	_detectColumnType();

	return _detectedType == columnType::currency ? _detectedCode : "";
}

void ImportColumn::_detectColumnType() const
{
	JASPTIMER_SCOPE(ImportColumn::_detectColumnType);
	if(_detected)
		return;

	_detected = true;

	//Sample through valueLookup instead of allValuesAsStrings(): the lookup touches only the
	//first detectionSampleMax rows, so detection never materializes (or parses) a million-row
	//column. The definitive typing for unknown columns happens in the Column itself during
	//the import anyway (see Column::initFromLookups).
	const size_t sampleSize = std::min(size(), detectionSampleMax);
	stringvec sample;
	sample.reserve(sampleSize);
	for(size_t row = 0; row < sampleSize; row++)
		sample.push_back(valueLookup(row));

	std::tie(_detectedType, _detectedCode) = detectColumnType(sample, readNumbersAs());
}

void ImportColumn::finish(bool doCallback)
{
	emit finished(this, doCallback);
}

bool ImportColumn::readNumber(const std::string & text, double & number) const
{
	//Infinity and NaN go on as the text they were, the column reads those itself
	return QColumnUtils::readNumber(text, number, readNumbersAs()) && std::isfinite(number);
}

bool ImportColumn::amountOf(const std::string & text, double & amount) const
{
	//The currency's sign/code and whitespace are stripped, what is left is read the way this file writes numbers
	return ColumnUtils::getCurrencyValue(text, currencyCode(), amount, readNumbersAs()) && std::isfinite(amount);
}

std::string ImportColumn::canonicalNumberString(double number) const
{
	//Written the way the Column will read it: in C when this file's numbers are read in a locale of their own (see
	//readNumbersAs), else the way the interface writes numbers, without thousand separators
	return readNumbersAs()	? QLocale::c().toString(number, 'g', 10).toStdString()	//As many digits as doubleToLocale keeps
							: ColumnUtils::doubleToString(number, false);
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

std::pair<columnType, std::string> ImportColumn::detectColumnType(const stringvec & values, ColumnUtils::toDoubleF readNumbersAs)
{
	JASPTIMER_SCOPE(ImportColumn::detectColumnType);
	bool						anyValue			= false,
								allDates			= true,		//Every value parses as a date, with or without a time part
								anyWithTime			= false,	//At least one value carries a time part
								anyCurrencySign		= false;	//At least one value carries a currency sign or code
	std::map<std::string, int>	codesSeen;						//How often each candidate currency code turned up
	std::vector<std::string>	nonEmpty;						//The non-empty raw values, for the currency check below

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
