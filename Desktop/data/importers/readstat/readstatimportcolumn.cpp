#include "readstatimportcolumn.h"
#include "readstatimportdataset.h"
#include "utils.h"
#include "columnutils.h"
#include "log.h"
#include <QDate>
#include <cctype>

using namespace std;

double ReadStatImportColumn::spssEpochOffsetSeconds()
{
	//Epoch distances to JASP's canonical 1970-01-01, computed from QDate so no hand-counted
	//constant can drift: SPSS stores dates as seconds since 1582-10-14...
	static const double offset = double(QDate(1582, 10, 14).daysTo(QDate(1970, 1, 1))) * 86400.0;
	return offset;
}

double ReadStatImportColumn::sasEpochOffsetDays()
{
	//...and SAS/Stata as days (or, for %tc, milliseconds) since 1960-01-01.
	static const double offset = double(QDate(1960, 1, 1).daysTo(QDate(1970, 1, 1)));
	return offset;
}

void ReadStatImportColumn::classifyReadStatFormat(const std::string & format, readstatFamily family,
												  columnType & colType, std::string & currencyCode,
												  bool & convert, double & valueOffset, double & valueScale)
{
	//Extract the alphabetic prefix, uppercased: "DATE11" -> "DATE", "%td" -> "TD", "MMDDYY10." -> "MMDDYY"
	size_t start = format[0] == '%' ? 1 : 0, end = start;
	while(end < format.size() && std::isalpha(static_cast<unsigned char>(format[end]))) end++;

	std::string prefix;
	for(size_t i = start; i < end; i++)
		prefix += char(std::toupper(static_cast<unsigned char>(format[i])));

	const auto set = [&](columnType t, bool conv, double off, double scale, const std::string & code = "")
	{
		colType		= t;
		convert		= conv;
		valueOffset	= off;
		valueScale	= scale;
		currencyCode = code;
	};

	const double spssSecs	= spssEpochOffsetSeconds();
	const double sasDays	= sasEpochOffsetDays();

	// Currency formats carry plain amounts in every family, only the identity differs:
	if(prefix == "DOLLAR")	return set(columnType::currency, false, 0.0, 1.0, "USD");
	if(prefix == "EURO")	return set(columnType::currency, false, 0.0, 1.0, "EUR");
	if(prefix == "CCA" || prefix == "CCB" || prefix == "CCC" || prefix == "CCD" || prefix == "CCE")
							return set(columnType::currency, false, 0.0, 1.0);	//SPSS custom currencies: symbol lives in the file, not the format

	switch(family)
	{
	case readstatFamily::spss:
		if(prefix == "DATETIME" || prefix == "YMDHMS")
			return set(columnType::datetime, true, -spssSecs, 1.0);
		//SPSS dates are stored as seconds since 1582-10-14, but a *date* column holds DAYS since
		//1970-01-01 - so both the scale (1/86400) and the offset (in days!) must convert to days.
		if(prefix == "DATE" || prefix == "ADATE" || prefix == "EDATE" || prefix == "SDATE" || prefix == "JDATE")
			return set(columnType::date, true, -spssSecs / 86400.0, 1.0 / 86400.0);
		break;

	case readstatFamily::sas:
		if(prefix == "DATETIME" || prefix == "DTDATE" || prefix == "E8601DT" || prefix == "B8601DT" || prefix == "TOD")
			return set(columnType::datetime, true, -sasDays * 86400.0, 1.0);
		if(	prefix == "DATE" || prefix == "MMDDYY" || prefix == "DDMMYY" || prefix == "YYMMDD"
			|| prefix == "JULDAY" || prefix == "JULIAN" || prefix == "WEEKDATE" || prefix == "WEEKDATX"
			|| prefix == "WORDDATE" || prefix == "WORDDATX" || prefix == "EURDFDD" || prefix == "EURDFDE"
			|| prefix == "EURDFDN" || prefix == "EURDFDWN" || prefix == "EURDFMY" || prefix == "EURDFWKX"
			|| prefix == "MONYY" || prefix == "YYMON" || prefix == "YYQ" || prefix == "YYQR" || prefix == "YEAR"
			|| prefix == "E8601DA" || prefix == "B8601DA" || prefix == "NENGO" || prefix == "MINGUO")
			return set(columnType::date, true, -sasDays, 1.0);
		break;

	case readstatFamily::stata:
		if(prefix == "TC")	return set(columnType::datetime, true, -sasDays * 86400.0, 1.0 / 1000.0);	//%tc/%tC: milliseconds since 1960-01-01
		if(prefix == "TD" || prefix == "D")	return set(columnType::date, true, -sasDays, 1.0);			//%td (and legacy %d): days since 1960-01-01
		break;
	}
}

ReadStatImportColumn::ReadStatImportColumn(readstat_variable_t * readstat_var, ReadStatImportDataSet* importDataSet, string name, std::string title, std::string labelsID, columnType columnType)
    : ImportColumn(importDataSet, name, title), _readstatDataSet(importDataSet), _readstatVariable(readstat_var), _labelsID(labelsID), _type(columnType)
{}

ReadStatImportColumn::~ReadStatImportColumn()
{}

size_t ReadStatImportColumn::size() const
{
	return _values.size();
}

const stringvec  ReadStatImportColumn::allValuesAsStrings() const
{
	return _values;
}

string ReadStatImportColumn::valueLookup(size_t row) const
{
	return _values.size() <= row ? "" : _values[row];
}

string ReadStatImportColumn::labelLookup(size_t row) const
{
	return _values.size() <= row ? "" : _strLabelsMap.count(_values[row]) ? _strLabelsMap.at(_values[row]) : _values[row];
}

void ReadStatImportColumn::addLabel(const std::string & val, const std::string & label)
{
	//Log::log() << "ReadStatImportColumn::addLabel(str '" << val << "', '" << label << "');" <<std::endl;

	//Labels are keyed by the RAW value string from the file, but for converted columns (dates,
	//datetimes) _values now hold the CONVERTED strings: convert the key with the same linear
	//transformation so it matches. Tagged-missing keys (".a" & co) are not numeric and stay as-is.
	std::string key = val;

	if(_convertValues)
	{
		double raw = 0;
		if(ColumnUtils::getDoubleValue(val, raw, false))
			key = ColumnUtils::doubleToStringMaxPrec(raw * _valueScale + _valueOffset);
	}

	_strLabelsMap[key] = label;
}

void ReadStatImportColumn::addMissingValue(const std::string & missingValue)
{
	_missing.insert(missingValue);
}

std::string ReadStatImportColumn::readstatValueToString(const readstat_value_t & value)
{
	readstat_type_t	type	= readstat_value_type(value);

	switch(type)
	{
	case READSTAT_TYPE_STRING:		return	stringUtils::trimAndRemoveEscapes	(			readstat_string_value(value)	);
	case READSTAT_TYPE_INT8:		return	std::to_string						(int(		readstat_int8_value(value))		);
	case READSTAT_TYPE_INT16:		return	std::to_string						(int(		readstat_int16_value(value))	);
	case READSTAT_TYPE_INT32:		return	std::to_string						(int(		readstat_int32_value(value))	);
	case READSTAT_TYPE_FLOAT:		return	ColumnUtils::doubleToStringMaxPrec	(			readstat_float_value(value)		);
	case READSTAT_TYPE_DOUBLE:		return	ColumnUtils::doubleToStringMaxPrec	(			readstat_double_value(value)	);
	case READSTAT_TYPE_STRING_REF:	throw	std::runtime_error("File contains string references and we do not support this.");
	}

	return "???";
}

const stringvec  ReadStatImportColumn::labels() const
{
	stringvec labels;
	
	if(labels.size() == _values.size())
		return labels;
	
	labels.resize(_values.size());
	
	for(size_t i=0; i<_values.size(); i++)
		if(_strLabelsMap.count(_values[i]))
			labels[i] = _strLabelsMap.at(_values[i]);
	
	return labels;
}

void ReadStatImportColumn::setNumericConversion(double valueOffset, double valueScale)
{
	_convertValues	= true;
	_valueOffset	= valueOffset;
	_valueScale		= valueScale;
}

void ReadStatImportColumn::addValue(const readstat_value_t & value)
{
	bool			setMiss	= readstat_value_is_tagged_missing(value) || (_readstatVariable && readstat_value_is_defined_missing(value, _readstatVariable));
	std::string		valStr	= ColumnUtils::doubleToString(EmptyValues::missingValueDouble);

	if(readstat_value_is_tagged_missing(value)) //This is from sas/stata and actual value is NaN but there is a tag. So we use that as a value, this will be converted to NaN later anyway
	{
		valStr = readstat_value_tag(value);
		valStr = "." + valStr; //Apparently this is shown in Stata as ".a" or ".b" (depending on the tag)
	}
	else if(!readstat_value_is_system_missing(value))
	{
		const readstat_type_t type = readstat_value_type(value);
		const bool numeric = type == READSTAT_TYPE_INT8 || type == READSTAT_TYPE_INT16 || type == READSTAT_TYPE_INT32
						  || type == READSTAT_TYPE_FLOAT || type == READSTAT_TYPE_DOUBLE;

		if(_convertValues && numeric)
			//Rewrite the source epoch (SPSS seconds since 1582-10-14, SAS/Stata days or ms since
			//1960-01-01) to JASP's canonical days-since-1970 / seconds-since-1970-UTC. MaxPrec so
			//no precision is lost between here and the column.
			valStr = ColumnUtils::doubleToStringMaxPrec(readstat_double_value(value) * _valueScale + _valueOffset);
		else
			valStr = readstatValueToString(value);
	}

	_values.push_back(valStr);

	if(setMiss)
		addMissingValue(valStr);
}
