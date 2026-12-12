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

	//The value is handed on exactly as the file wrote it: the Column parses it the way it reads its own type (see
	//Column::setValues), so import, sync and user edits interpret identically, and a later type change never needs a
	//reconvert. The only thing normalized here is a plain number when this file's numbers are read in a locale of their
	//own - the Column cannot know that locale (see valuesUseLocale).
	if(!_readNumbersAs)
		return ColumnUtils::doubleToLocale(raw);

	double number;
	return readNumber(raw, number) ? canonicalNumberString(number) : raw; //As many digits as doubleToLocale keeps
}

void CSVImportColumn::addValue(const std::string &value)
{
	_data.push_back(value);
}

const std::vector<std::string> &CSVImportColumn::getValues() const
{
	return _data;
}
