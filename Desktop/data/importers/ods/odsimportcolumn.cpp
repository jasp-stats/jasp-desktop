/*
	Copyright (C) Copyright (C) 2013-2018 University of Amsterdam

	This program is free software: you can redistribute it and/or modify
	it under the terms of the GNU General Public License as published by
	the Free Software Foundation, either version 2 of the License, or
	(at your option) any later version.

	This program is distributed in the hope that it will be useful,
	but WITHOUT ANY WARRANTY; without even the implied warranty of
	MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
	GNU General Public License for more details.

	You should have received a copy of the GNU General Public License
	along with this program.  If not, see <http://www.gnu.org/licenses/>.


	File created by patrick, on 11-01-2017
	Original file name was odsimportcolumn.cpp
*/

#include "odsimportcolumn.h"
#include "odssheetcell.h"

#include "odstypes.h"
#include "odsimportdataset.h"
#include "qutils.h"

#include <QDate>
#include <QDateTime>
#include <set>
#include "log.h"

using namespace std;
using namespace ods;


ODSImportColumn::ODSImportColumn(ODSImportDataSet* importDataSet, int columnNumber, string name)
	: ImportColumn(importDataSet, name)
	, _columnNumber(columnNumber)
	, _columnType(columnType::unknown)
{
}

ODSImportColumn::~ODSImportColumn()
{
}


// ImportColumn interface
size_t ODSImportColumn::size()
const
{
	return _rows.size();
}

const stringvec  ODSImportColumn::allValuesAsStrings() const
{
	stringvec values;
	values.resize(_rows.size());
	
	for(size_t i=0; i<_rows.size(); i++)
		values[i] = _rows[i].valueAsString();

	return values;
}

const stringvec  ODSImportColumn::allLabelsAsStrings() const
{
	stringvec labels;
	labels.resize(_rows.size());
	
	for(size_t i=0; i<_rows.size(); i++)
		labels[i] = _rows[i].labelAsString();

	return labels;
}

string ODSImportColumn::valueLookup(size_t row) const
{
	if(_rows.size() <= row)
		return "";

	const std::string raw = _rows[row].valueAsString();

	if(raw.empty())
		return "";

	const columnType decided = getColumnType();

	//Date/time columns hand their values on in JASP's canonical numeric form (days-since-1970 /
	//epoch-seconds-UTC) so they match the declared type; everything else stays as-is.
	if(decided == columnType::date || decided == columnType::datetime)
		return _canonicalDateValue(raw, decided == columnType::datetime);

	return raw;
}

/// office:date-value is ISO ("2020-02-02" or "2020-02-02T12:34:00"): parse it to the canonical
/// number. Failures hand the raw string on (the column then simply is not a date column).
/// Zone-less values are read as UTC so the wall-clock written in the cell round-trips through
/// display; values carrying an explicit offset keep it.
string ODSImportColumn::_canonicalDateValue(const string & raw, bool withTime) const
{
	QDateTime dt = QDateTime::fromString(tq(raw), Qt::ISODate);

	if(dt.isValid() && dt.timeSpec() == Qt::LocalTime)
		dt = QDateTime(dt.date(), dt.time(), Qt::UTC);

	if(withTime)
		return dt.isValid() ? std::to_string(dt.toSecsSinceEpoch()) : raw;

	const QDate date = dt.isValid() ? dt.date() : QDate::fromString(tq(raw), Qt::ISODate);
	return date.isValid() ? std::to_string(date.toJulianDay() - 2440588) : raw;	//2440588 = Julian day of 1970-01-01
}

columnType ODSImportColumn::getColumnType() const
{
	if(!_typeDecided)
	{
		_typeDecided = true;

		if(_nonEmptyCount > 0 && _dateCount == _nonEmptyCount)
			_columnType = _dateWithTimeCount > 0 ? columnType::datetime : columnType::date;
		else if(_nonEmptyCount > 0 && _currencyCount == _nonEmptyCount)
			_columnType = columnType::currency;
	}

	return _columnType;
}

string ODSImportColumn::labelLookup(size_t row) const
{
	return _rows.size() <= row ? "" : _rows[row].labelAsString();
}

void insert(int row, const std::string& data);

void ODSImportColumn::createSpace(size_t row)
{
	if(_rows.size() <= row)
		_rows.resize(row+1);
}

void ODSImportColumn::setValue(int row, const string &data, XmlDatatype type, const std::string & currencyCode)
{
	createSpace(row);

	ODSSheetCell & cell = _rows.at(row);
	cell.setValue(data);

	if(!data.empty())
	{
		_nonEmptyCount++;

		switch(type)
		{
		case odsType_currency:
			_currencyCount++;
			if(!currencyCode.empty())
				_currencyCodes[currencyCode]++;
			break;
		case odsType_date:
		{
			_dateCount++;
			if(QDateTime::fromString(tq(data), Qt::ISODate).isValid() && tq(data).contains('T'))
				_dateWithTimeCount++;
			break;
		}
		default:											break;
		}
	}
}

std::string ODSImportColumn::currencyCode() const
{
	//The most common office:currency among the cells decides the code the column gets (an unknown one gives none)
	std::string	bestCode;
	int			bestCount = 0;

	for(const auto & [code, count] : _currencyCodes)
		if(count > bestCount)
		{
			bestCount	= count;
			bestCode	= code;
		}

	return bestCode;
}

void ODSImportColumn::setComment(int row, const string &data)
{
	createSpace(row);

	ODSSheetCell & cell = _rows.at(row);
	cell.setComment(data);	
}

