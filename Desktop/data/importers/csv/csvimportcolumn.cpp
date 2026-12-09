#include "csvimportcolumn.h"
#include "columnutils.h"
#include "timers.h"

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
		if(!amountOf(raw, amount))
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
	return readNumber(raw, number) ? canonicalNumberString(number) : raw; //As many digits as doubleToLocale keeps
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
