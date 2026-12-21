//
// Copyright (C) 2013-2018 University of Amsterdam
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

#include "qutils.h"
#include <QQmlEngine>
#include <QQmlContext>
#include <QStringList>
#include <QDirIterator>
#include <QDateTime>
#include <QTimeZone>
#include <set>
#include "log.h"
#include "appinfo.h"
#include "simplecrypt.h"
#include "log.h"
#include "emptyvalues.h"
#include "columnutils.h"


using namespace std;

QStringList tql(const std::vector<string> &from)
{
	QStringList result;

	for(const std::string &str : from)
		result.append(tq(str));

	return result;
}

QString stripFirstAndLastChar(QString result, const QString &strip)
{
	if (result.left(1) == strip) result.remove(0,1);
	if (result.right(1) == strip) result.remove(result.length()-1,1);
	return result;	
}

QString getShortCutKey()
{
#ifdef __APPLE__
		QString shortCutKey = "\u2318";
#else
		QString shortCutKey = "Ctrl";
#endif	
		return shortCutKey;
}

QString encrypt(const QString &input)
{
	long long key = AppInfo::getSimpleCryptKey();
	SimpleCrypt crypto(key); //some random number
	
	return crypto.encryptToString(input);	
}

QString decrypt(const QString &input)
{	
	long long key = AppInfo::getSimpleCryptKey();
	SimpleCrypt crypto(key); //some random number
	
	return crypto.decryptToString(input);
}

QString getSortableTimestamp()
{
	return QDateTime::currentDateTime().toString("yyyy-MM-dd hh_mm_ss"); //This order gets an easy alphanumeric sort by default and sadly enough the character : is not allowed on unix/macx
}

QVector<QString> tq(const std::vector<std::string> & vec)
{
	std::vector<QString> out;
	out.reserve(vec.size());
	for(const std::string & s : vec)
		out.push_back(tq(s));

	return QVector<QString>{out.begin(), out.end()};
}

std::vector<std::string> fq(const QVector<QString> & vec)
{
	std::vector<std::string> out;
	out.reserve(static_cast<size_t>(vec.size()));

	for(const QString & s : vec)
		out.push_back(fq(s));

	return out;

}

std::map<std::string, std::string>	fq(const QMap<QString, QString> & map)
{
	std::map<std::string, std::string>	out;

	for(const auto & keyval : map.toStdMap())
		out[fq(keyval.first)] = fq(keyval.second);

	return out;
}

QMap<QString, QString> tq(const std::map<std::string, std::string> & map)
{
	QMap<QString, QString> out;

	for(const auto & keyval : map)
		out[tq(keyval.first)] = tq(keyval.second);

	return out;
}


const char * QProcessErrorToString(QProcess::ProcessError error)
{
	switch(error)
	{
	case QProcess::ProcessError::Crashed:		return "Crashed";
	case QProcess::ProcessError::Timedout:		return "Timedout";
	case QProcess::ProcessError::ReadError:		return "ReadError";
	case QProcess::ProcessError::WriteError:	return "WriteError";
	case QProcess::ProcessError::UnknownError:	return "UnknownError";
	case QProcess::ProcessError::FailedToStart:	return "FailedToStart";
	};
	return "???";
}

bool pathIsSafeForR(const QString & checkThis)
{
	return checkThis.toLocal8Bit() == checkThis.toUtf8();
}

Json::Value fqj(const QJSValue & jsVal)
{
	if(jsVal.isNull())		return Json::nullValue;
	if(jsVal.isBool())		return jsVal.toBool();
	if(jsVal.isNumber())	return jsVal.toNumber();
	if(jsVal.isString())	return fq(jsVal.toString());

	if(jsVal.isArray())
	{
		Json::Value  json	= Json::arrayValue;
		const size_t length = jsVal.property("length").toUInt();

		for(size_t i=0; i<length; i++)
			json.append(fqj(jsVal.property(i)));

		return json;
	}

	if(jsVal.isObject() && !(jsVal.isCallable() || jsVal.isQObject()))
	{
		Json::Value json = Json::objectValue;
		QJSValueIterator it(jsVal);

		while(it.hasNext())
		{
			it.next();
			json[fq(it.name())] = fqj(it.value());
		}

		return json;
	}

	return Json::nullValue; //Qt supports more types in QJSValue than Json::Value does. So make it null
}

QJSValue tqj(const Json::Value & json, const QQuickItem * qItem)
{
	switch(json.type())
	{
	default:
	case Json::nullValue:		return QJSValue(QJSValue::SpecialValue::NullValue);
	case Json::stringValue:		return QJSValue(tq(json.asString()));
	case Json::intValue:
	case Json::uintValue:
	case Json::realValue:		return QJSValue(json.asDouble());
	case Json::booleanValue:	return QJSValue(json.asBool());
	case Json::arrayValue:
	{
		QJSValue array = QQmlEngine::contextForObject(qItem)->engine()->newArray(json.size());

		for(auto i=0; i<json.size(); i++)
			array.setProperty(i, tqj(json[i], qItem));

		return array;
	}
	case Json::objectValue:
	{
		QJSValue obj = QQmlEngine::contextForObject(qItem)->engine()->newObject();

		for(const std::string & member : json.getMemberNames())
			obj.setProperty(tq(member), tqj(json[member], qItem));

		return obj;
	}
	}

	return QJSValue(QJSValue::SpecialValue::NullValue); //In case some compiler doesnt get that I covered everything already.
}

QString QJSErrorToString(QJSValue::ErrorType errorType)
{
	switch(errorType)
	{
	default:
	case QJSValue::ErrorType::GenericError:		return "A non-specific error...";
	case QJSValue::ErrorType::RangeError:		return "A value did not match the expected set or range.";
	case QJSValue::ErrorType::ReferenceError:	return "A non-existing variable referenced.";
	case QJSValue::ErrorType::SyntaxError:		return "An invalid token or sequence of tokens was encountered that does not conform with the syntax of the language.";
	case QJSValue::ErrorType::TypeError:		return "An operand or argument is incompatible with the type expected.";
	case QJSValue::ErrorType::URIError:			return "A URI handling function was used incorrectly or the URI provided is malformed.";
	}
	
	return "Could not determine error from type.";
}

void copyQDirRecursively(QDir copyThis, QDir toHere)
{
	toHere.mkpath(".");

	const QString copyThisRootPath = copyThis.absolutePath() + "/";


	QDirIterator goDeep(copyThis, QDirIterator::Subdirectories);

	QString filePath, postfix;
	QFileInfo fileInfo;

	while(goDeep.hasNext())
	{
		fileInfo	= goDeep.nextFileInfo();
		filePath	= fileInfo.absoluteFilePath();
		postfix		= filePath.right(filePath.size() - copyThisRootPath.size());

		if(fileInfo.isFile())
		{
			QFile nextFile(filePath);

			if(filePath.size() <= copyThis.absolutePath().size())
				Log::log() << "copyQDirRecursively 'toHere' filePath was smaller than 'copyThis' path... ???" << std::endl;
			else
			{
				nextFile.copy(toHere.absoluteFilePath(postfix));
			}
		}
		else if(fileInfo.isDir() && !fileInfo.isHidden())
		{
			toHere.mkpath(postfix);
		}

	}
	
	
}

std::vector<string> fq(const std::vector<QString> & vec)
{
	std::vector<string> out;
	out.reserve(vec.size());
	
	for(const QString & v : vec)
		out.push_back(fq(v));
	
	return out;
}

std::set<string> fql(const QStringList & from)	
{ 
	const std::vector<std::string> vec(fq(from));
	return std::set<std::string>(vec.begin(), vec.end()); 
}

QPoint minQModelIndex(const QItemSelection &list)
{
	if(list.size() == 0)
		return QPoint(-1, -1);
	
	int r = std::numeric_limits<int>::max(),
		c = std::numeric_limits<int>::max();
	
	for(const QItemSelectionRange & mi : list)
	{
		r = std::min(r, std::min(mi.bottom(), mi.top()));
		c = std::min(c, std::min(mi.right() , mi.left()));
	}
	
	return QPoint(c, r);
}

QPoint maxQModelIndex(const QItemSelection &list)
{
	if(list.size() == 0)
		return QPoint(-1, -1);
	
	int r = std::numeric_limits<int>::min(),
		c = std::numeric_limits<int>::min();
	
	for(const QItemSelectionRange & mi : list)
	{
		r = std::max(r, std::max(mi.bottom(), mi.top()));
		c = std::max(c, std::max(mi.right() , mi.left()));
	}
	
	return QPoint(c, r);
}


QVariant jsonToQVariant(const Json::Value & jsonValue)
{
	switch(jsonValue.type())
	{
	case Json::intValue:		return QVariant::fromValue(static_cast<qint64>(jsonValue.asInt64()));
	case Json::uintValue:		return QVariant::fromValue(static_cast<quint64>(jsonValue.asUInt64()));
	case Json::realValue:		return jsonValue.asDouble();
	case Json::stringValue:		return tq(jsonValue.asString());
	case Json::booleanValue:	return jsonValue.asBool();
	case Json::arrayValue:
	{
		QVariantList varValues;
		for (const Json::Value& value : jsonValue)
			varValues.push_back(jsonToQVariant(value));
		return varValues;
	}
	case Json::objectValue:
	{
		QVariantMap varValues;
		for (const std::string& optionName : jsonValue.getMemberNames())
			varValues[tq(optionName)] = jsonToQVariant(jsonValue[optionName]);
		return varValues;
	}
	default:
		return QVariant();
	}
}

Json::Value qvariantToJson(const QVariant & varValue)
{
	switch (varValue.typeId())
	{
	case QMetaType::Int:		return varValue.toInt();
	case QMetaType::UInt:		return varValue.toUInt();
	case QMetaType::Long:
    case QMetaType::LongLong:	return static_cast<Json::Int64>(varValue.toLongLong());
	case QMetaType::ULong:
    case QMetaType::ULongLong:	return static_cast<Json::UInt64>(varValue.toULongLong());
	case QMetaType::Bool:		return varValue.toBool();
	case QMetaType::QString:	return fq(varValue.toString());
	// QML hands C++ every JS number as a double, and this bridge used to fall
	//through to nullValue for them - a setOptions({someOption: 2}) from QML silently bound null.
	//Integral doubles round-trip as ints (Json::Value(2.0).isIntegral() is true, but keeping the
	//jsoncpp int where the number IS integral matches what a file's json reader produces).
	case QMetaType::Float:
	case QMetaType::Double:
	{
		const double asDouble = varValue.toDouble();
		if (asDouble == static_cast<double>(static_cast<long long>(asDouble)))	//integral -> int, like a parsed json file would give
			return static_cast<Json::Int64>(static_cast<long long>(asDouble));
		return asDouble;
	}
	case QMetaType::QVariantList:
	{
		Json::Value jsonArray(Json::arrayValue);
		for (const QVariant& value : varValue.toList())
			jsonArray.append(qvariantToJson(value));
		return jsonArray;
	}
	case QMetaType::QVariantMap:
	{
		Json::Value jsonObject(Json::objectValue);
		QMapIterator<QString, QVariant> it(varValue.toMap() );
		while (it.hasNext())
		{
			it.next();
			jsonObject[fq(it.key())] = qvariantToJson(it.value());
		}
		return jsonObject;
	}
	default:
		return Json::nullValue;
	}
}


QLocale QColumnUtils::_lastQLocale = QLocale();
QString QColumnUtils::_lastQLocaleId = "C";

bool QColumnUtils::getIntValue(const QString &value, int &intValue)
{
	return ColumnUtils::getIntValue(fq(value), intValue);
}

bool QColumnUtils::getIntValue(const QVariant &value, int &intValue)
{
	if(value.typeId() == QMetaType::Int)// || value.canConvert<int>())
	{
		intValue = value.toInt();
		return true;
	}
	else if(value.typeId() == QMetaType::QString)
	{
		return getIntValue(value.toString(), intValue);	
	}
	
	return false;
}

bool QColumnUtils::getDoubleValue(const QString &value, double &doubleValue, bool useLocale)
{
	return ColumnUtils::getDoubleValue(fq(value), doubleValue, useLocale);
}

bool QColumnUtils::getDoubleValue(const QVariant &value, double &doubleValue, bool useLocale)
{
	if(value.typeId() == QMetaType::Int)
	{
		doubleValue = value.toInt();
		return true;
	}
	else if(value.typeId() == QMetaType::Double)// || value.canConvert<double>())
	{
		doubleValue = value.toDouble();	
		return true;
	}
	else if(value.typeId() == QMetaType::QString)
	{
		return getDoubleValue(value.toString(), doubleValue, useLocale);	
	}
	
	return false;
}

doubleset QColumnUtils::getDoubleValues(const QStringList &values, bool stripNAN)
{
	return ColumnUtils::getDoubleValues(fql(values), stripNAN);
}

bool QColumnUtils::isIntValue(const QString &value)
{
	return ColumnUtils::isIntValue(fq(value));
}

bool QColumnUtils::isIntValue(const QVariant &value)
{
	return value.typeId() == QMetaType::Int || (value.typeId() == QMetaType::QString && isIntValue(value.toString()));
}

bool QColumnUtils::isDoubleValue(const QString &value)
{
	return ColumnUtils::isDoubleValue(fq(value));
}

bool QColumnUtils::isDoubleValue(const QVariant &value)
{
	return value.typeId() == QMetaType::Double || value.typeId() == QMetaType::Int || (value.typeId() == QMetaType::QString && isDoubleValue(value.toString())); 
}

void QColumnUtils::setOmitGroupSeparatorOnQLocale(QLocale & locale)
{
	locale.setNumberOptions(QLocale::OmitGroupSeparator);
}

QLocale QColumnUtils::currentQLocale()
{
	QString newId = tq(ColumnUtils::currentQLocaleId());
	
	if(newId != _lastQLocaleId)
	{
		_lastQLocaleId = newId;
		_lastQLocale   = QLocale(_lastQLocaleId);
		setOmitGroupSeparatorOnQLocale(_lastQLocale); // here we always set it, and this locale can then be used in qmlcomponents, always omitting thousands separators!
	}
	
	return _lastQLocale;
}

QString QColumnUtils::doubleToString(double dbl, bool sepas, int precision)
{
	return tq(ColumnUtils::doubleToString(dbl, sepas, precision));
}

QString QColumnUtils::doubleToStringMaxPrec(double dbl, bool sepas)
{
	return tq(ColumnUtils::doubleToStringMaxPrec(dbl, sepas));
}

QString QColumnUtils::currencyString(double money, const QString &symbol)
{
	return tq(ColumnUtils::currencyString(money, fq(symbol)));
}

QTimeZone QColumnUtils::timeZoneFor(const std::string & timezoneId)
{
	if(timezoneId.empty())
		return QTimeZone::utc();

	const QTimeZone tz(QByteArray(timezoneId.c_str(), int(timezoneId.length())));

	if(tz.isValid())
		return tz;

	//An id the IANA database does not know (a typo, "GMT+2"): every consumer reads UTC, so the
	//column behaves consistently. Log once per id: display calls this per render.
	static std::set<std::string> logged;
	if(logged.insert(timezoneId).second)
		Log::log() << "Unknown timezone id '" << timezoneId << "': reading as UTC everywhere." << std::endl;

	return QTimeZone::utc();
}

std::string QColumnUtils::timeZoneIdFor(const std::string & timezoneId)
{
	if(timezoneId.empty())
		return "";

	return timeZoneFor(timezoneId).id().toStdString();
}

QString QColumnUtils::decimalPoint()
{
	return tq(ColumnUtils::decimalPoint());
}


///A locale that groups thousands with a space (French with U+202F, Russian or Swedish with U+00A0) is written with any kind of space,
///because keyboards and older software do not know the one it prescribes. QLocale reads only that one and a plain space, so every other space becomes it.
static QString withTheGroupSpaceOf(const QLocale & locale, QString number)
{
	const QString groupSeparator = locale.groupSeparator();

	if(groupSeparator.size() != 1 || groupSeparator[0].category() != QChar::Separator_Space)
		return number;

	for(QChar & character : number)
		if(character.category() == QChar::Separator_Space && character != u' ')
			character = groupSeparator[0];

	return number;
}

ColumnUtils::toDoubleF QColumnUtils::stringToDoubleFor(const QLocale & locale)
{
	return [locale](const std::string & str, double & dbl)
	{
		bool	isDouble	= false;
				dbl			= locale.toDouble(withTheGroupSpaceOf(locale, tq(str)), &isDouble);
		
		if(!isDouble)
			dbl = EmptyValues::missingValueDouble;

		return isDouble;
	};
}

bool QColumnUtils::readNumber(const std::string & text, double & number, const ColumnUtils::toDoubleF & readNumbersAs)
{
	return (readNumbersAs && readNumbersAs(text, number)) || ColumnUtils::getDoubleValue(text, number, false);
}

static ColumnUtils::toIntF stringToIntFor(const QLocale & locale)
{
	return [locale](const std::string & str, int & intVal)
	{
		bool isInt = false;
		intVal = locale.toInt(withTheGroupSpaceOf(locale, tq(str)), &isInt);

		if(!isInt)
			intVal = EmptyValues::missingValueInteger;

		return isInt;
	};
}

///The datetime display formats the read/write hooks agree on: the interface locale's short
///datetime format, widened to a four-digit year ("unambiguity beats shortness", so display ->
///parse round-trips) and - with `withSeconds` - with seconds added: the short format has none,
///and their loss through a display round trip (CSV export -> import, and the undo of a cell
///edit, which round-trips the display string) silently truncated timestamps.
static QString wideDateTimeFormat(const QLocale & loc, bool withSeconds)
{
	const QString	dateTimeFmt	= loc.dateTimeFormat(QLocale::ShortFormat);
	QString			wide		= dateTimeFmt.contains("yyyy") ? dateTimeFmt : QString(dateTimeFmt).replace("yy", "yyyy");

	if(withSeconds && !wide.contains("ss"))
	{
		//seconds ride right behind the minutes, colon-joined (lowercase m is minutes in Qt
		//formats, uppercase M is months, so the first "mm"/"m" is the minute token of the time
		//part; whatever separator the locale puts before its am/pm designator stays put)
		const int minutes	= wide.indexOf("mm");
		const int insertAt	= minutes >= 0 ? minutes + 2 : wide.indexOf("m") + 1;

		if(insertAt > 0)
			wide.insert(insertAt, ":ss");
	}

	return wide;
}

void QColumnUtils::setCallbacksAndDefaultLocale(const QLocale & locale, bool useThousandSeps, const QString & defaultCurrencySymbol)
{
	QLocale::setDefault(locale);
	ColumnUtils::setCurrentQLocaleId(			fq(locale.bcp47Name())		);
	ColumnUtils::setDecimalPoint(				fq(locale.decimalPoint())	);
	
	static ColumnUtils::currencyF	altFuncCurToString;
	static ColumnUtils::doubleF		altFuncToString;
	
	altFuncToString = [locale, useThousandSeps](double dbl, int precision, bool sepas)
	{
		QLocale loc(locale);
		
		if(!sepas || !useThousandSeps)
			QColumnUtils::setOmitGroupSeparatorOnQLocale(loc);
		
		return fq(loc.toString(dbl, 'g', precision));
	};
	
	altFuncCurToString = [locale, useThousandSeps, defaultCurrencySymbol](double dbl, const std::string & symbol, bool sepas)
	{
		QLocale loc(locale);
		
		if(!sepas || !useThousandSeps)
			QColumnUtils::setOmitGroupSeparatorOnQLocale(loc);
		
		//A symbol handed in wins; without one the currency chosen in the preferences is used. An
		//explicitly empty symbol makes Qt render the interface locale's ISO CODE ("1.234,56 EUR" for
		//de_DE, "EUR 1.234,56" for nl_NL), not a symbol - so when the preference is empty as well,
		//call toCurrencyString without a symbol argument and Qt uses the locale's own currency
		//symbol instead ("1.234,56 €"), the documented fallback for such columns.
		return fq(symbol.empty()
				? (defaultCurrencySymbol.isEmpty() ? loc.toCurrencyString(dbl) : loc.toCurrencyString(dbl, defaultCurrencySymbol))
				: loc.toCurrencyString(dbl, tq(symbol)));
	};

	static ColumnUtils::dateF		altFuncDateToString;

	altFuncDateToString = [locale](double value, bool isDatetime, const std::string & timezoneId, bool sepas) -> std::string
	{
		QLocale loc(locale);

		if(!sepas)
			QColumnUtils::setOmitGroupSeparatorOnQLocale(loc);

		//The short format often renders a two-digit year ("15.01.24"), which Qt's own locale parser
		//then reads back in the wrong century - unambiguity beats shortness: widen yy to yyyy on
		//display so display -> parse (CSV export -> import) round-trips exactly. Seconds are added
		//for the same reason (see wideDateTimeFormat).
		const QString	dateFmt		= loc.dateFormat(QLocale::ShortFormat);
		const QString	wideDateFmt	= dateFmt.contains("yyyy") ? dateFmt : QString(dateFmt).replace("yy", "yyyy");
		const QString	wideDateTimeFmt = wideDateTimeFormat(loc, true);

		if(isDatetime)
		{
			//The one zone resolver (see timeZoneFor): empty and unknown ids read as UTC, exactly
			//like every other consumer of the column's timezone.
			const QTimeZone tz = QColumnUtils::timeZoneFor(timezoneId);

			const QDateTime dt = QDateTime::fromSecsSinceEpoch(static_cast<qint64>(value), tz);
			return dt.isValid() ? fq(loc.toString(dt, wideDateTimeFmt)) : "";
		}

		const QDate d = QDate(1970, 1, 1).addDays(static_cast<int>(std::llround(value)));
		return d.isValid() ? fq(loc.toString(d, wideDateFmt)) : "";
	};

	static ColumnUtils::toDateF		altFuncStrToDate;

	altFuncStrToDate = [locale](const std::string & value, double & out, bool isDatetime, const std::string & timezoneId) -> bool
	{
		const QString qs = tq(value);

		//ISO 8601 through QTimeZone, so named zones and their DST rules resolve properly:
		QDateTime dt = QDateTime::fromString(qs, Qt::ISODate);

		//Then the interface locale's short format - the same format display uses, so locale-formatted
		//values (including our own CSV export of date columns) round-trip. The short format often
		//uses a two-digit year, so the four-digit spelling of the same format is tried too (what
		//users type, and what spreadsheets export). A bare date is midnight; the zone handling
		//below interprets it in the column's zone.
		if(!dt.isValid())
		{
			const QLocale loc(locale);
			const QString	dateFmt		= loc.dateFormat(QLocale::ShortFormat);
			const QString	dateFmt4	= dateFmt.contains("yyyy") ? dateFmt : QString(dateFmt).replace("yy", "yyyy");

			QDate	parsedDate;
			QTime	parsedTime(0, 0);
			bool	haveDate = false;

			auto tryDate = [&](const QString & fmt)
			{
				if(haveDate)	return;
				const QDate d = loc.toDate(qs, fmt);
				if(d.isValid())	{ parsedDate = d; haveDate = true; }
			};
			auto tryDateTime = [&](const QString & fmt)
			{
				if(haveDate)	return;
				const QDateTime parsed = loc.toDateTime(qs, fmt);
				if(parsed.isValid())	{ parsedDate = parsed.date(); parsedTime = parsed.time(); haveDate = true; }
			};

			//The datetime formats in the order they were written: the interface's own short
			//format (what users type), the four-digit widening (older JASP exports), and the
			//seconds-carrying one (current exports, see wideDateTimeFormat).
			if(isDatetime)	{ tryDateTime(loc.dateTimeFormat(QLocale::ShortFormat)); tryDateTime(wideDateTimeFormat(loc, false)); tryDateTime(wideDateTimeFormat(loc, true)); }
			tryDate(dateFmt);
			tryDate(dateFmt4);
			tryDateTime(loc.dateTimeFormat(QLocale::ShortFormat));	//a datetime string into a date column keeps its date part
			tryDateTime(wideDateTimeFormat(loc, false));

			if(!haveDate)
				return false;

			dt = QDateTime(parsedDate, parsedTime);
		}

		if(dt.timeSpec() == Qt::LocalTime)	//zone-less: interpret in the column's zone, or UTC
		{
			//The one zone resolver (see timeZoneFor): empty and unknown ids read as UTC.
			const QTimeZone zone = QColumnUtils::timeZoneFor(timezoneId);
			dt = QDateTime(dt.date(), dt.time(), zone);
		}

		out = isDatetime ? double(dt.toSecsSinceEpoch()) : double(dt.date().toJulianDay() - 2440588);
		return true;
	};

	// ColumnUtils is in CommonData library and doesn't access Qt (for instance for QLocale), so instead we use a callback.
	ColumnUtils::setAlternativeDoubleToString(	altFuncToString, altFuncCurToString	);
	ColumnUtils::setAlternativeDateToString(	altFuncDateToString					);
	ColumnUtils::setExtraStringToDate(			altFuncStrToDate					);
	ColumnUtils::setExtraStringToNumber(		stringToDoubleFor(locale), stringToIntFor(locale)	);
}

QString QColumnUtils::getTypeFriendly(columnType colType)
{
	switch(colType)
	{
	case columnType::scale:			return tr("Scale");
	case columnType::ordinal:		return tr("Ordinal");
	case columnType::nominal:		return tr("Nominal");
	case columnType::currency:		return tr("Currency");
	case columnType::date:			return tr("Date");
	case columnType::datetime:		return tr("Date & time");
	default:						break;
	}
	
	return tr("Unknown");
}

QVariantList tvl(const QStringList &from)
{
	QVariantList argh;
	
	for(auto & f : from)
		argh.push_back(f);
	
	return argh;
}

QVariant getColumnTypesWithIcons()
{
	static QVariantList ColumnTypeAndIcons;

	if(ColumnTypeAndIcons.size() == 0)
	{
		//Positionally indexed by columnType (see columntype.h): unknown->"" and one entry per
		//type INCLUDING nominalText, so the indices line up with the enum values.
		ColumnTypeAndIcons.push_back("");							//unknown
		ColumnTypeAndIcons.push_back("variable-scale.svg");			//scale
		ColumnTypeAndIcons.push_back("variable-ordinal.svg");		//ordinal
		ColumnTypeAndIcons.push_back("variable-nominal.svg");		//nominal
		ColumnTypeAndIcons.push_back("variable-nominal-text.svg");	//nominalText
		ColumnTypeAndIcons.push_back("variable-currency.svg");		//currency
		ColumnTypeAndIcons.push_back("variable-date.svg");			//date
		ColumnTypeAndIcons.push_back("variable-datetime.svg");		//datetime
	}

	return QVariant(ColumnTypeAndIcons);
}

QString getIconFilename(columnType colType, varIconType type)
{
	QString iconType;
	
	switch(type)
	{
	default:
	case varIconType::DefaultIconType:		iconType = "";				break;
	case varIconType::DisabledIconType:		iconType = "-disabled";		break;
	case varIconType::InactiveIconType:		iconType = "-inactive";		break;		
	case varIconType::TransformedIconType:	iconType = "-transformed";	break;
	}
	
	return QString("variable-%1%2.svg").arg(columnTypeToQString(colType)).arg(iconType);
}

bool isWholeWordOccurrence(const QString & cell, int pos, int length)
{
	return	(pos == 0 || cell[pos - 1].isSpace()) &&
			(pos + length >= cell.length() || cell[pos + length].isSpace());
}

bool containsWholeWordOccurrence(const QString & cell, const QString & searchText, Qt::CaseSensitivity caseSensitivity)
{
	for(int pos = cell.indexOf(searchText, 0, caseSensitivity); pos >= 0; pos = cell.indexOf(searchText, pos + 1, caseSensitivity))
		if(isWholeWordOccurrence(cell, pos, searchText.length()))
			return true;

	return false;
}
