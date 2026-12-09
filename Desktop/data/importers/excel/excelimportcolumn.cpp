#include "excelimportcolumn.h"
#include "timers.h"

ExcelImportColumn::ExcelImportColumn(ImportDataSet* importDataSet, std::string name) : ImportColumn(importDataSet, name)
{
}

ExcelImportColumn::ExcelImportColumn(ImportDataSet *importDataSet, std::string name, long reserve) : ImportColumn(importDataSet, name)
{
	_data.reserve(reserve);
}

ExcelImportColumn::~ExcelImportColumn()
{
	JASPTIMER_SCOPE(ExcelImportColumn::~ExcelImportColumn());
}

size_t ExcelImportColumn::size() const
{
	return _data.size();
}

std::string ExcelImportColumn::valueLookup(size_t row) const
{
	return _data.size() <= row ? "" : _data[row];
}

void ExcelImportColumn::addValue(const std::string &value)
{
	_data.push_back(value);
}

const std::vector<std::string> &ExcelImportColumn::getValues() const
{
	return _data;
}

columnType ExcelImportColumn::getColumnType() const
{
	//FreeXL (the JASP build) does not tell us a cell is a date: datetime detection is disabled in
	//the freexl package, so date cells arrive as their serial number, undistinguishable from any
	//other number. What CAN be detected is text: ISO dates and amounts with a currency sign or code
	//word (see ImportColumn::detectColumnType) - and when the freexl package enables datetime
	//detection, its DATE/DATETIME cells arrive as text and flow through this same path.
	return detectColumnType(_data).first;
}
