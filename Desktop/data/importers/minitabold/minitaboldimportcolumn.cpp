#include "minitaboldimportcolumn.h"
#include "columnutils.h"
#include "emptyvalues.h"

#include <cmath>
#include <QDate>


MinitabOldImportColumn::MinitabOldImportColumn(ImportDataSet * importDataSet, const std::string & name, columnType type, double valueOffset, double valueScale)
	: ImportColumn(importDataSet, name), _type(type), _valueOffset(valueOffset), _valueScale(valueScale)
{
}

MinitabOldImportColumn::~MinitabOldImportColumn()
{
}

double MinitabOldImportColumn::minitabEpochOffsetDays()
{
	//Minitab (Windows era) stores dates as Excel-compatible day serials: serial 1 = 1900-01-01,
	//including Lotus' phantom 1900-02-29, so serial 0 = 1899-12-30 and serial 25569 = 1970-01-01.
	//Computed from QDate so no hand-counted constant can drift. (Serials 1..60 - Jan/Feb 1900 -
	//read one day off Excel's display: the phantom day the serial system counts is not a real
	//Gregorian day. No real dataset is touched by that.)
	static const double offset = double(QDate(1899, 12, 30).daysTo(QDate(1970, 1, 1)));
	return offset;
}

void MinitabOldImportColumn::addValue(double value)
{
	//Exactly like the ReadStat importer stores a system missing cell: the missing
	//value as a string, and that string registered as an empty value of the column.
	std::string valStr = ColumnUtils::doubleToString(EmptyValues::missingValueDouble);

	if(!std::isnan(value))
		//A date column rewrites the source serial (days since 1899-12-30, a datetime's time
		//riding the fractional part) to JASP's canonical days-since-1970 / seconds-since-1970-UTC.
		//MaxPrec so no precision is lost between here and the column.
		valStr = ColumnUtils::doubleToStringMaxPrec(value * _valueScale + _valueOffset);

	_values.push_back(valStr);

	if(std::isnan(value))
		_missing.insert(valStr);
}

void MinitabOldImportColumn::addValue(const std::string & value)
{
	//A blank ("") is a missing cell in Minitab; JASP already treats "" as missing
	//(EmptyValues::isEmptyValue), so it is kept as-is and not registered separately.
	_values.push_back(value);
}
