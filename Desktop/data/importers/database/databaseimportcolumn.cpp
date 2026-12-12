#include "databaseimportcolumn.h"
#include "qutils.h"
#include "columnutils.h"
#include <QDate>
#include <QDateTime>

DatabaseImportColumn::DatabaseImportColumn(ImportDataSet* importDataSet, std::string name, QMetaType type) 
	: ImportColumn(importDataSet, name), _type(type)
{
}

DatabaseImportColumn::~DatabaseImportColumn()
{
}

size_t DatabaseImportColumn::size() const
{
	return _data.size();
}

const stringvec  DatabaseImportColumn::allValuesAsStrings() const 
{ 
	stringvec out;
	
	out.resize(_data.size());
	
	for(size_t i=0; i<_data.size(); i++)
		out[i] = fq(_data[i].toString());
	
	return  out;
}

std::string DatabaseImportColumn::valueLookup(size_t row) const
{
	if(_data.size() <= row)
		return "";

	const QVariant & value = _data[row];

	//A NULL is missing, but drivers hand a NULL of a numeric column over as a number that is not there, which toString() and toDouble() make 0
	if(value.isNull())
		return "";

	const int typeId = value.typeId();

	//A number from the database is not text written in some locale, QVariant::toString writes it the way C does
	//while the column reads it in the locale of the interface, so it is handed on written that way (like ExcelImporter does)
	if(typeId == QMetaType::Double || typeId == QMetaType::Float)
		return ColumnUtils::doubleToStringMaxPrec(value.toDouble(), false);

	//SQL DATE/TIMESTAMP columns arrive as QDate/QDateTime: hand them on in JASP's canonical
	//numeric form (days-since-1970 / epoch-seconds-UTC) so they match the date/datetime types
	//declared by getColumnType(). 2440588 is the Julian day of 1970-01-01.
	if(typeId == QMetaType::QDate)
	{
		const QDate date = value.toDate();
		return date.isValid() ? std::to_string(date.toJulianDay() - 2440588) : "";
	}

	if(typeId == QMetaType::QDateTime)
	{
		const QDateTime dateTime = value.toDateTime();
		return dateTime.isValid() ? std::to_string(dateTime.toSecsSinceEpoch()) : "";
	}

	return fq(value.toString());
}

columnType DatabaseImportColumn::getColumnType() const
{
	switch(_type.id())
	{
	case QMetaType::QDate:		return columnType::date;
	case QMetaType::QDateTime:	return columnType::datetime;
	default:					return columnType::unknown;
	}
}

std::string DatabaseImportColumn::timezone() const
{
	//The column's zone: taken from the first value that carries one (drivers usually hand every
	//row of a TIMESTAMP column in the session zone). No named zone (e.g. plain UTC timestamps)
	//means the empty default, which the column treats as UTC.
	for(const QVariant & value : _data)
		if(value.typeId() == QMetaType::QDateTime)
		{
			const QDateTime dateTime = value.toDateTime();
			if(dateTime.isValid() && dateTime.timeZone().isValid() && !dateTime.timeZone().id().isEmpty())
				return std::string(dateTime.timeZone().id().constData(), dateTime.timeZone().id().size());
		}

	return "";
}

void DatabaseImportColumn::addValue(const QVariant & value)
{
	_data.push_back(value);
}

const std::vector<QVariant> &DatabaseImportColumn::getValues() const
{
	return _data;
}
