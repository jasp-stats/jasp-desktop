//
// Copyright (C) 2013-2026 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
#include "columnutils.h"
#include "utils.h"
//#include "emptyvalues.h"

#ifndef IGNORE_BOOST
#include <boost/date_time/posix_time/posix_time.hpp>
#include <boost/algorithm/string/predicate.hpp>
#include <boost/lexical_cast/try_lexical_convert.hpp>
#endif
#include <stdexcept>
#include <regex>
#include <QLocale>
#include <cmath>
#include <cctype>
#include <iomanip>
#include <map>
#include "emptyvalues.h"
#include "timers.h"


using namespace std;
using namespace boost::posix_time;
using namespace boost;

std::string				ColumnUtils::_decimalPoint			= ".";
std::string				ColumnUtils::_currentQLocaleId		= "C";
ColumnUtils::toDoubleF	ColumnUtils::_extraStringToDouble;
ColumnUtils::toIntF		ColumnUtils::_extraStringToInt;
ColumnUtils::dateF		ColumnUtils::_alternativeDateToString;
ColumnUtils::toDateF	ColumnUtils::_extraStringToDate;
ColumnUtils::doubleF	ColumnUtils::_alternativeDoubleToString;
ColumnUtils::currencyF	ColumnUtils::_alternativeCurrencyToString;


void ColumnUtils::setAlternativeDoubleToString(doubleF newDoubleFunc, currencyF newCurrencyFunc)
{
	_alternativeDoubleToString		= newDoubleFunc;
	_alternativeCurrencyToString	= newCurrencyFunc;
}

void ColumnUtils::setAlternativeDateToString(dateF newDateFunc)
{
	_alternativeDateToString		= newDateFunc;
}

void ColumnUtils::setExtraStringToNumber(toDoubleF newDoubleFunc, toIntF newIntFunc)
{
	_extraStringToDouble	= newDoubleFunc;
	_extraStringToInt		= newIntFunc;
}

bool ColumnUtils::getIntValue(const string &value, int &intValue)
{
	if(_extraStringToInt && _extraStringToInt(value, intValue))
		return true;

	//Reads just like boost::lexical_cast, which throws on every text that is no number, and throwing costs twenty times what reading does
	int readAsC;
	if(!boost::conversion::try_lexical_convert(value, readAsC))
		return false;

	intValue = readAsC;
	return true;
}

bool ColumnUtils::isIntValue(const string &value)
{
	int dummy;
	return getIntValue(value, dummy);
}

bool ColumnUtils::getIntValue(const double &value, int &intValue)
{
	JASPTIMER_SCOPE(ColumnUtils::getIntValue);

	try
	{
		double intPart;

		if (modf(value, &intPart) == 0.0)
		{
			if (intPart <=  std::numeric_limits<int>::max() && intPart >= EmptyValues::missingValueInteger)
			{
				intValue = int(intPart);
				return true;
			}
		}
	}
	catch (...) {}

	return false;
}

bool ColumnUtils::getDoubleValue(const string &value, double &doubleValue, bool useLocale)
{
	JASPTIMER_SCOPE(ColumnUtils::getDoubleValue);

	doubleValue = EmptyValues::missingValueDouble;

	if(value == "∞" || value == "-∞")
	{
		doubleValue = std::numeric_limits<double>::infinity() * (value == "-∞" ? -1 : 1);
		return true;
	}

	if(useLocale && _extraStringToDouble && _extraStringToDouble(value, doubleValue))
		return true;

	//Reads just like boost::lexical_cast, without throwing (see getIntValue)
	double readAsC;
	if(!boost::conversion::try_lexical_convert(value, readAsC))
		return false;

	doubleValue = readAsC;
	return true;
}

doubleset ColumnUtils::getDoubleValues(const stringset & values, bool stripNAN)
{
	doubleset result;
	for (const std::string & val : values)
	{
		double doubleValue;
		if (getDoubleValue(val, doubleValue) && !std::isnan(doubleValue))
			result.insert(doubleValue);
	}

	return result;
}

bool ColumnUtils::isDoubleValue(const string &value)
{
	static double last;
	return getDoubleValue(value, last);
}

string ColumnUtils::doubleToLocale(const std::string &value)
{
	double dbl;
	if(getDoubleValue(value, dbl))
		return doubleToString(dbl);
	return value;
}


bool ColumnUtils::convertVecToInt(const stringvec &values, intvec & intValues, intset & uniqueValues)
{
	JASPTIMER_SCOPE(ColumnUtils::convertVecToInt);
	
	uniqueValues.clear();
	intValues.clear();
	intValues.reserve(values.size());
	
	int row = 0;
	
	for (const std::string &value : values)
	{
		int intValue = EmptyValues::missingValueInteger;
		
		if (ColumnUtils::getIntValue(value, intValue))
		{
			if (intValue != EmptyValues::missingValueInteger)
				uniqueValues.insert(intValue);
			
			intValues.push_back(intValue);
		}
		else
		{
			std::vector<int>().swap(intValues); //this clears intValues and guarentees its memory is released
			return false;
		}
		
		row++;
	}
	
	return true;
}

bool ColumnUtils::convertVecToDouble(const stringvec & values, doublevec & doubleValues)
{
	JASPTIMER_SCOPE(ColumnUtils::convertVecToDouble);
	
	doubleValues.clear();
	doubleValues.resize(values.size());
	
	int row = 0;
	for (const std::string & value : values)
	{
		double doubleValue = static_cast<double>(EmptyValues::missingValueDouble);
		
		if (ColumnUtils::getDoubleValue(value, doubleValue))
			doubleValues[row] = doubleValue;
		else
		{
			std::vector<double>().swap(doubleValues); //this clears doubleValues and guarentees its memory is released
			return false;
		}
		
		row++;
	}
	
	return true;
}

std::string ColumnUtils::doubleToStringMaxPrec(double dbl, bool sepas)
{
	constexpr auto max_precision{std::numeric_limits<long double>::digits10 + 1};
	return 	doubleToString(dbl, sepas, max_precision);
}

string ColumnUtils::currencyString(double money, const std::string &symbol, bool sepas)
{
	//Without the interface-locale hooks (the engine, the tests) the code's symbol must still be
	//applied: a currency column with a code may never render as a bare number. The C locale gives
	//a deterministic shape ("€1400.00"); the interface hook provides placement and separators when
	//it is installed.
	if(!_alternativeCurrencyToString)
		return symbol.empty() ? doubleToString(money, sepas) : QLocale::c().toCurrencyString(money, QString::fromStdString(symbol)).toStdString();
	
	return _alternativeCurrencyToString(money, symbol, sepas);
}

std::string ColumnUtils::currencySymbolForCode(const std::string & currencyCode)
{
	//ISO 4217 code -> symbol. Kept here (not Qt-side) so the engine and tests get sane symbols too.
	//The interface-locale callback provides proper placement/separators, this only picks the glyph.
	static const std::map<std::string, std::string> isoToSymbol = {
		{"USD", "$"},	{"EUR", "€"},	{"GBP", "£"},	{"JPY", "¥"},	{"CNY", "¥"},
		{"CHF", "CHF"},	{"CAD", "CA$"},	{"AUD", "A$"},	{"NZD", "NZ$"},	{"SEK", "kr"},
		{"NOK", "kr"},	{"DKK", "kr"},	{"ISK", "kr"},	{"PLN", "zł"},	{"CZK", "Kč"},
		{"HUF", "Ft"},	{"RON", "lei"},	{"BGN", "лв"},	{"TRY", "₺"},	{"RUB", "₽"},
		{"UAH", "₴"},	{"INR", "₹"},	{"KRW", "₩"},	{"SGD", "S$"},	{"HKD", "HK$"},
		{"BRL", "R$"},	{"MXN", "MX$"},	{"ARS", "AR$"},	{"CLP", "CLP$"},{"COP", "COL$"},
		{"ZAR", "R"},	{"NGN", "₦"},	{"ILS", "₪"},	{"SAR", "﷼"},	{"AED", "د.إ"},
		{"THB", "฿"},	{"VND", "₫"},	{"IDR", "Rp"},	{"MYR", "RM"},	{"PHP", "₱"},
		{"PKR", "₨"},	{"CRC", "₡"},	{"LAK", "₭"},	{"MNT", "₮"},	{"PYG", "₲"}
	};

	const auto it = isoToSymbol.find(currencyCode);
	return it == isoToSymbol.end() ? "" : it->second;
}

/// days since 1970-01-01 -> civil date, Howard Hinnant's (public domain) civil_from_days algorithm
static void civilFromDays(int64_t z, int & y, unsigned & m, unsigned & d)
{
	z += 719468;
	const int64_t	era	= (z >= 0 ? z : z - 146096) / 146097;
	const unsigned	doe	= static_cast<unsigned>(z - era * 146097);						// [0, 146096]
	const unsigned	yoe	= (doe - doe/1460 + doe/36524 - doe/146096) / 365;				// [0, 399]
	const int64_t	yr	= static_cast<int64_t>(yoe) + era * 400;
	const unsigned	doy	= doe - (365*yoe + yoe/4 - yoe/100);							// [0, 365]
	const unsigned	mp	= (5*doy + 2)/153;												// [0, 11]
	d					= doy - (153*mp+2)/5 + 1;										// [1, 31]
	m					= mp < 10 ? mp+3 : mp-9;										// [1, 12]
	y					= static_cast<int>(yr + (m <= 2));
}

std::string ColumnUtils::dateToISO8601(double value, bool isDatetime)
{
	if (std::isnan(value))
		return "";

	if (!isDatetime)
	{
		int y; unsigned m, d;
		civilFromDays(static_cast<int64_t>(std::llround(value)), y, m, d);

		std::stringstream conv;
		conv << std::setfill('0') << std::setw(4) << y << '-' << std::setw(2) << m << '-' << std::setw(2) << d;
		return conv.str();
	}

	//Seconds since epoch UTC. Floor-division so pre-1970 timestamps land on the right day.
	const int64_t secs		= static_cast<int64_t>(std::floor(value));
	const int64_t days		= secs / 86400 - (secs % 86400 < 0 ? 1 : 0);
	const int64_t secsOfDay	= secs - days * 86400;

	int y; unsigned m, d;
	civilFromDays(days, y, m, d);

	std::stringstream conv;
	conv << std::setfill('0') << std::setw(4) << y << '-' << std::setw(2) << m << '-' << std::setw(2) << d
		 << ' ' << std::setw(2) << (secsOfDay / 3600) << ':' << std::setw(2) << ((secsOfDay % 3600) / 60) << ':' << std::setw(2) << (secsOfDay % 60);
	return conv.str();
}

void ColumnUtils::setExtraStringToDate(toDateF newDateFunc)
{
	_extraStringToDate	= newDateFunc;
}

/// days from the civil calendar to days-since-1970-01-01, Howard Hinnant's (public domain) days_from_civil
static int64_t daysFromCivil(int64_t y, unsigned m, unsigned d)
{
	y -= m <= 2;
	const int64_t	era	= (y >= 0 ? y : y - 399) / 400;
	const unsigned	yoe	= static_cast<unsigned>(y - era * 400);						// [0, 399]
	const unsigned	doy	= (153*(m + (m > 2 ? -3 : 9)) + 2)/5 + d - 1;				// [0, 365]
	const unsigned	doe	= yoe * 365 + yoe/4 - yoe/100 + doy;						// [0, 146096]
	return era * 146097 + static_cast<int64_t>(doe) - 719468;
}

bool ColumnUtils::getDateValue(const std::string & value, double & dateValue, bool isDatetime, const std::string & timezoneId)
{
	JASPTIMER_SCOPE(ColumnUtils::getDateValue);
	//The Qt hook understands named zones (through QTimeZone) and can grow locale formats later;
	//the pure C++ fallback below only knows ISO 8601 (so the engine and tests stay deterministic).
	if(_extraStringToDate)
	{
		double hookValue = EmptyValues::missingValueDouble;

		if(_extraStringToDate(value, hookValue, isDatetime, timezoneId))
		{
			dateValue = hookValue;
			return true;
		}
		//The Qt hook is stricter about some ISO spellings (trailing spaces, 24:00): fall through
		//to the pure parser instead of refusing.
	}

	auto allDigits = [&value](size_t from, size_t count)
	{
		if(from + count > value.size())	return false;
		for(size_t i = 0; i < count; i++)
			if(!std::isdigit(static_cast<unsigned char>(value[from + i])))
				return false;
		return true;
	};

	//Date part: exactly YYYY-MM-DD
	if(value.size() < 10 || !allDigits(0, 4) || value[4] != '-' || !allDigits(5, 2) || value[7] != '-' || !allDigits(8, 2))
		return false;

	const int	year	= std::stoi(value.substr(0, 4));
	const int	month	= std::stoi(value.substr(5, 2));
	const int	day		= std::stoi(value.substr(8, 2));

	if(month < 1 || month > 12 || day < 1 || day > 31)
		return false;

	const int64_t days = daysFromCivil(year, month, day);
	//Round-trip through civilFromDays rejects e.g. 2024-02-31 exactly
	int roundY; unsigned roundM, roundD;
	civilFromDays(days, roundY, roundM, roundD);
	if(roundY != year || roundM != unsigned(month) || roundD != unsigned(day))
		return false;

	if(!isDatetime)
	{
		dateValue = double(days);
		return true;
	}

	//Datetime part: [T|space]HH:MM[:SS[.frac]] and an optional zone (Z or +-HH[:MM]); zone-less
	//is read in `timezoneId`, which the pure fallback can only honor as UTC.
	size_t pos = 10;
	if(pos >= value.size() || (value[pos] != 'T' && value[pos] != ' '))
	{
		//A bare date handed to a datetime column is midnight:
		dateValue = double(days * 86400);
		return true;
	}

	pos++;
	if(!allDigits(pos, 2))	return false;
	const int hour = std::stoi(value.substr(pos, 2));	pos += 2;
	if(pos >= value.size() || value[pos] != ':')	return false;
	pos++;
	if(!allDigits(pos, 2))	return false;
	const int minute = std::stoi(value.substr(pos, 2));	pos += 2;

	int second = 0;
	if(pos < value.size() && value[pos] == ':')
	{
		pos++;
		if(!allDigits(pos, 2))	return false;
		second = std::stoi(value.substr(pos, 2));	pos += 2;
		if(pos < value.size() && value[pos] == '.')	//fractional seconds: consume and ignore (doubles have room)
		{
			pos++;
			while(pos < value.size() && std::isdigit(static_cast<unsigned char>(value[pos]))) pos++;
		}
	}

	if(hour > 23 || minute > 59 || second > 59)
		return false;

	int64_t zoneOffsetSeconds = 0;
	if(pos < value.size())
	{
		if(value[pos] == 'Z' || value[pos] == 'z')
			pos++;
		else if(value[pos] == '+' || value[pos] == '-')
		{
			const int sign = value[pos] == '-' ? -1 : 1;
			pos++;
			if(!allDigits(pos, 2))	return false;
			const int zoneHour = std::stoi(value.substr(pos, 2));	pos += 2;
			int zoneMinute = 0;
			if(pos < value.size() && value[pos] == ':')	pos++;
			if(allDigits(pos, 2))	{ zoneMinute = std::stoi(value.substr(pos, 2)); pos += 2; }
			zoneOffsetSeconds = sign * (zoneHour * 3600 + zoneMinute * 60);
		}

		//Anything left over that is not whitespace means this was not an ISO datetime after all
		while(pos < value.size() && std::isspace(static_cast<unsigned char>(value[pos]))) pos++;
		if(pos < value.size())
			return false;
	}
	else if(!timezoneId.empty() && timezoneId != "UTC")
		return false;	//named zone given but no Qt hook to resolve DST: refuse instead of guessing

	dateValue = double(days * 86400 + hour * 3600 + minute * 60 + second - zoneOffsetSeconds);
	return true;
}

bool ColumnUtils::getCurrencyValue(const std::string & value, const std::string & currencyCode, double & amount, const toDoubleF & readNumbersAs)
{
	JASPTIMER_SCOPE(ColumnUtils::getCurrencyValue);
	//Strip the currency's symbol and code plus the generic signs and whitespace, then parse what
	//is left in the interface locale (its group separators and decimal point apply).
	std::vector<std::string> strip;
	strip.push_back(currencySymbolForCode(currencyCode));
	strip.push_back(currencyCode);
	for(const char * sign : {"$", "\xE2\x82\xAC", "\xC2\xA3", "\xC2\xA5", "\xE2\x82\xb9", "\xE2\x82\xa9", "\xE2\x82\xBA", "\xE2\x82\xBD", "\xE2\x82\xaa", "\xE2\x82\xa6", "\xE2\x82\xAB", "\xE0\xB8\xBF", "\xE2\x82\xb1",
							 "\xE2\x82\xa8", "\xE2\x82\xa1", "\xE2\x82\xad", "\xE2\x82\xae", "\xE2\x82\xb2"})
		strip.push_back(sign);

	std::string stripped;
	for(size_t i = 0; i < value.size(); )
	{
		if(std::isspace(static_cast<unsigned char>(value[i])))
		{
			i++;
			continue;
		}

		bool matched = false;
		for(const std::string & s : strip)
			if(!s.empty() && value.compare(i, s.size(), s) == 0)
			{
				i += s.size();
				matched = true;
				break;
			}

		if(!matched)
		{
			stripped += value[i];
			i++;
		}
	}

	if(stripped.empty())
		return false;

	//With a reader of its own (the locale picked in the csv preview) that one goes first, exactly like
	//QColumnUtils::readNumber reads plain numbers; otherwise the interface locale reads the amount.
	if(readNumbersAs && readNumbersAs(stripped, amount))
		return true;

	return getDoubleValue(stripped, amount, !readNumbersAs);
}

std::string ColumnUtils::dateToString(double value, bool isDatetime, const std::string & timezoneId, bool sepas)
{
	JASPTIMER_SCOPE(ColumnUtils::dateToString);
	if(_alternativeDateToString)
		return _alternativeDateToString(value, isDatetime, timezoneId, sepas);

	return dateToISO8601(value, isDatetime); //No locale callback installed (engine, tests): unambiguous UTC ISO 8601
}

std::string ColumnUtils::doubleToString(double dbl, bool sepas, int precision)
{
	JASPTIMER_SCOPE(ColumnUtils::doubleToString);
	
	if (dbl > std::numeric_limits<double>::max())		return "∞";
	if (dbl < std::numeric_limits<double>::lowest())	return "-∞";
	
	if(_alternativeDoubleToString)
		return _alternativeDoubleToString(dbl, precision, sepas); //Use QString for translations
	
	std::stringstream conv; //Use this instead of std::to_string to make sure there are no trailing zeroes (and to get full precision)
	
	conv << std::setprecision(precision);
	conv << dbl;
	return conv.str();
}

// hex should be 4 hexadecimals characters
std::string ColumnUtils::_convertEscapedUnicodeToUTF8(std::string hex)
{
	JASPTIMER_SCOPE(ColumnUtils::_convertEscapedUnicodeToUTF8);
			
	std::istringstream iss(hex);

	uint32_t bytes;
	// Read the 4 hexadecimals as bytes, and convert these bytes into UTF8.
	if (iss >> std::hex >> bytes)
	{
		// std::codecvt_utf8 is deprecated (C++17) without a replacement in the standard library,
		// so the encoding is done manually. This reproduces the previous
		// std::wstring_convert<std::codecvt_utf8<char32_t>, char32_t> behaviour exactly: code
		// points up to U+FFFF (the caller's regex only matches 4 hex digits) are encoded as 1-3
		// UTF-8 bytes, and surrogate values throw std::range_error, exactly like
		// wstring_convert::to_bytes did. (This also removes the _WIN32 codecvt_utf8<unsigned int>
		// special case: the manual encoding is identical on every platform.)
		const char32_t c = char32_t(bytes);

		if (c >= 0xD800 && c <= 0xDFFF)
			throw std::range_error("ColumnUtils::_convertEscapedUnicodeToUTF8: <U+" + hex + "> is a surrogate, which is not a valid unicode code point");
		if (c <= 0x7F)
			return std::string(1, char(c));
		if (c <= 0x7FF)
			return std::string{ char(0xC0 | (c >> 6)),	char(0x80 | (c        & 0x3F)) };
		if (c <= 0xFFFF)
			return std::string{ char(0xE0 | (c >> 12)),	char(0x80 | ((c >> 6)  & 0x3F)),	char(0x80 | (c & 0x3F)) };
		if (c <= 0x10FFFF)
			return std::string{ char(0xF0 | (c >> 18)),	char(0x80 | ((c >> 12) & 0x3F)),	char(0x80 | ((c >> 6) & 0x3F)),	char(0x80 | (c & 0x3F)) };
		throw std::range_error("ColumnUtils::_convertEscapedUnicodeToUTF8: <U+" + hex + "> is above U+10FFFF"); // unreachable via the 4-hex-digit regex, kept for exactness
	}

	return hex;
}

// Replace all <U+FFFF> in str by their UT8 characters.
void ColumnUtils::convertEscapedUnicodeToUTF8(std::string& inputStr)
{
	JASPTIMER_SCOPE(ColumnUtils::convertEscapedUnicodeToUTF8);

	static const std::regex unicodeExpression ("<U\\+([0-9a-fA-F]{4})>");

	std::smatch match;
	auto begin	= inputStr.cbegin();

	while (std::regex_search(begin, inputStr.cend(), match, unicodeExpression))
	{
		std::string utf8 = _convertEscapedUnicodeToUTF8(match[1].str()); // match 1 is the first group of the regexp: that is the 4 hexadecimals.
		auto pos = match.position(0); // position of the whole sequence in str.
		inputStr.replace(begin + pos, begin + pos + 8, utf8); // 8 is the number of characters of '<U+FFFF>'
		// str iterators cannot be trusted after replace. They must be recalculated from str.
		begin = inputStr.begin() + pos;
	}
}

// Like convertEscapedUnicodeToUTF8, but it never throws: every <U+XXXX> escape that is not
// a valid code point (surrogates, and defensively anything else _convertEscapedUnicodeToUTF8
// rejects) is replaced by U+FFFD instead of raising std::range_error. Valid escapes are
// converted exactly as the throwing version would (same loop, same iterator handling), so
// this is also the right recovery for a string that the throwing version already converted
// partially before it hit an invalid escape.
void ColumnUtils::sanitizeEscapedUnicodeToUTF8(std::string& inputStr)
{
	JASPTIMER_SCOPE(ColumnUtils::sanitizeEscapedUnicodeToUTF8);

	static const std::regex unicodeExpression ("<U\\+([0-9a-fA-F]{4})>");
	static const std::string replacementChar = "\xEF\xBF\xBD"; // U+FFFD REPLACEMENT CHARACTER

	std::smatch match;
	auto begin	= inputStr.cbegin();

	while (std::regex_search(begin, inputStr.cend(), match, unicodeExpression))
	{
		const std::string hex = match[1].str(); // the 4 hexadecimals
		std::string utf8;
		try
		{
			utf8 = _convertEscapedUnicodeToUTF8(hex);
		}
		catch(const std::exception &) // surrogates, and defensively anything else
		{
			utf8 = replacementChar;
		}
		auto pos = match.position(0);
		inputStr.replace(begin + pos, begin + pos + 8, utf8);
		// str iterators cannot be trusted after replace. They must be recalculated from str.
		begin = inputStr.begin() + pos;
	}
}
