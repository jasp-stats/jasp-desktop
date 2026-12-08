#include "csvimportcolumn.h"
#include "columnutils.h"
#include "timers.h"
#include "qutils.h"
#include <QLocale>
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
		return "";

	//The decided date/currency columns hand their values on in JASP's canonical numeric form (days-since-1970 /
	//epoch-seconds-UTC / plain amounts) so they match the declared type; everything else stays as it was written.
	switch(_decidedType)
	{
	case columnType::currency:
	{
		double amount;
		if(_amountOf(raw, amount))
			return _canonicalNumberString(amount);

		_failedRows.insert(row);	//unparseable for the decided type: handed on, the column lands it as missing
		return raw;
	}
	case columnType::date:
	case columnType::datetime:
	{
		double dateValue;
		if(ColumnUtils::getDateValue(raw, dateValue, _decidedType == columnType::datetime))
			return _canonicalNumberString(dateValue);

		_failedRows.insert(row);
		return raw;
	}
	default:
		break;
	}

	if(!_readNumbersAs)
		return ColumnUtils::doubleToLocale(raw);

	double number;
	return _readNumber(raw, number) ? QLocale::c().toString(number, 'g', 10).toStdString() : raw; //As many digits as doubleToLocale keeps
}

std::string CSVImportColumn::valueLookupAsShown(size_t row) const
{
	if(_data.size() <= row)
		return valueLookup(row);

	switch(_decidedType)
	{
	case columnType::currency:
	case columnType::date:
	case columnType::datetime:
		return valueLookup(row);	//Canonical numbers, which the sync compares as numbers (see ImportColumn::valueLookupAsShown)
	default:
		break;
	}

	if(!_readNumbersAs)
		return valueLookup(row);

	double number;
	return _readNumber(_data[row], number) ? ColumnUtils::doubleToString(number) : _data[row];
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

std::string CSVImportColumn::_canonicalNumberString(double number) const
{
	//Written the way the Column will read it: in C when this file's numbers are read in a locale of their own (see
	//valuesUseLocale), else the way the interface writes numbers, without thousand separators
	return _readNumbersAs	? QLocale::c().toString(number, 'g', 10).toStdString()	//As many digits as doubleToLocale keeps
							: ColumnUtils::doubleToString(number, false);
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
