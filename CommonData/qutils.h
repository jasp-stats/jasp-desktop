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

#ifndef QUTILS_H
#define QUTILS_H

#include <QJSValueIterator>
#include <QStringList>
#include <QQuickItem>
#include <QProcess>
#include <QJSValue>
#include <QString>
#include <QVector>
#include <QRegularExpression>
#include <QMap>
#include <QTimeZone>
#include <QDir>
#include <map>
#include <set>
#include "utils.h"
#include <string>
#include <vector>
#include <functional>
#include <json/json.h>
#include "columntype.h"
#include <QItemSelection>

/// This file collect a set of useful functions for interop between Qt and stdlib, like `fq` and `tq` for easily converting to and fro normal strings and whatnot
/// These could have been collected into a class but because we use `fq` and `tq` in so many places that would probably not have made our life easier anyway.

typedef std::vector<QString>				qstringvec;

enum Encryption { NoEncryption, SimpleCryptEncryption };

typedef std::set<QString>					qstringset;
typedef std::vector<QString>				qstringvec;

//fq -> fromQt, tq -> toQt
//tql -> toQtList (the tql is reasonable for going from a set to a vector because Qt no doubt has a QSet or something as well, which would then be reached through tq if we ever need it)
//fqj and tqj are for from/to QtJson
inline	std::string							fq (const QString							 & from)	{ return from.toUtf8().toStdString(); }
		std::vector<std::string>			fq (const QVector<QString>					 & vec);
		std::vector<std::string>			fq (const std::vector<QString>				 & vec);
		std::map<std::string, std::string>	fq (const QMap<QString, QString>			 & map);
		QMap<QString, QString>				tq (const std::map<std::string, std::string> & map);
inline	QString								tq (const std::string						 & from)	{ return QString::fromUtf8(from.c_str(), from.length()); }
		QVector<QString>					tq (const std::vector<std::string>			 & vec);
inline	QStringList							tql(const std::set<std::string>				 & from)	{ return tq(std::vector<std::string>(from.begin(), from.end())); }
inline	QList<int>							tql(const std::set<int>						 & from)	{ return QList<int>(from.begin(), from.end()); }
		std::set<std::string>				fql(const QStringList						 & from);
		QVariantList						tvl(const QStringList						 & from);

		//These need to have a different name because otherwise the default Json::Value(const std::string & str) constructor steals any fq(std::string()) call...
		Json::Value							fqj(const QJSValue							 & jsVal);
		QJSValue							tqj(const Json::Value						 & json,	const QQuickItem * qItem);
		QPoint								minQModelIndex(const QItemSelection			 & list);
		QPoint								maxQModelIndex(const QItemSelection			 & list);
		QVariant							jsonToQVariant(const Json::Value & jsonValue);
		Json::Value							qvariantToJson(const QVariant & varValue);

		//Whole-word matching: an occurrence of searchText is "whole" when it is delimited by
		//whitespace or the string's edges. Word borders are WHITESPACE ONLY, so "12.3" is one word
		//("3" is not found inside it - this is a statistics program), and "app" matches neither
		//"apple" nor "app.banana". The find machinery shares this one definition (the data layer's
		//Column::matchingRows and the view's whole-word replace).
		bool								isWholeWordOccurrence(const QString & cell, int pos, int length);
		bool								containsWholeWordOccurrence(const QString & cell, const QString & searchText, Qt::CaseSensitivity caseSensitivity);

template<typename T> inline		std::vector<T>	fq(QVector<T>		in) { return in.toStdVector();				}
template<typename T> inline		QVector<T>		tq(std::vector<T>	in) { return QVector<T>::fromStdVector(in); }

QString stripFirstAndLastChar(QString in, const QString &strip);
QString getShortCutKey();
QString encrypt(const QString &input);
QString decrypt(const QString &input);
QString getSortableTimestamp();
QString QJSErrorToString(QJSValue::ErrorType errorType);

QVariant getColumnTypesWithIcons();
QString getIconFilename(columnType colType, varIconType type);


void	copyQDirRecursively(QDir copyThis, QDir toHere);

bool pathIsSafeForR(const QString & checkThis);

const char * QProcessErrorToString(QProcess::ProcessError error);

inline std::ostream& operator<<(std::ostream& os, const QString & qStr) { return (os << qStr.toStdString()); }

#define GENERIC_SET_FUNCTION(WHAT_TO_SET, VARIABLE_TO_SET, EMIT_THIS, TYPE)	\
void set##WHAT_TO_SET(TYPE new##WHAT_TO_SET)								\
{																			\
	if(new##WHAT_TO_SET != VARIABLE_TO_SET)									\
	{																		\
		VARIABLE_TO_SET = new##WHAT_TO_SET;									\
		emit EMIT_THIS();													\
	}																		\
}

class QColumnUtils : public QObject
{
	Q_OBJECT
	
public:	
	static bool					getIntValue(	const QString		& value, int	& intValue);
	static bool					getIntValue(	const QVariant		& value, int	& intValue);
	static bool					getDoubleValue(	const QString		& value, double	& doubleValue, bool useLocale = true);
	static bool					getDoubleValue(	const QVariant		& value, double	& doubleValue, bool useLocale = true);
	static doubleset			getDoubleValues(const QStringList	& values, bool stripNAN = true);

	static bool					isIntValue(		const QString		& value);
	static bool					isIntValue(		const QVariant		& value);
	static bool					isDoubleValue(	const QString		& value);
	static bool					isDoubleValue(	const QVariant		& value);
	
	static QLocale				currentQLocale();
	
	static QString				decimalPoint();
	static QString				doubleToString(			double dbl, bool sepas = true, int precision = 10);
	static QString				doubleToStringMaxPrec(	double dbl, bool sepas = true);
	static QString				currencyString(			double money, const QString &symbol = QString());
	static QString				getTypeFriendly(columnType colType);

	/// The one QTimeZone resolver (S5): empty (zone-less) ids and unknown ids read as UTC -
	/// everywhere (display, parse, cross-unit interpretation), so an invalid id behaves the same
	/// on every read path. Unknown ids log once.
	static QTimeZone				timeZoneFor(const std::string & timezoneId);
	/// The string-level twin of timeZoneFor: "" stays "" (zone-less = UTC), an unknown id becomes
	/// "UTC" (what every consumer reads it as), a valid id passes through unchanged.
	static std::string				timeZoneIdFor(const std::string & timezoneId);
	
    static void					setOmitGroupSeparatorOnQLocale(QLocale & locale);
	///The defaultCurrencySymbol is what QColumnUtils::currencyString uses when the caller hands it no symbol, i.e. the currency chosen in the preferences
	static void					setCallbacksAndDefaultLocale(const QLocale & locale, bool useThousandSeps, const QString & defaultCurrencySymbol = QString());
	static std::function<bool(std::string, double &)>	stringToDoubleFor(const QLocale & locale);	///< A ColumnUtils::toDoubleF reading numbers written in locale, for a csv whose numbers are written in another locale than the interface, see CSVImportColumn::valueLookup
	static bool					readNumber(const std::string & text, double & number, const std::function<bool(std::string, double &)> & readNumbersAs); ///< How such a csv reads a number: with readNumbersAs, else the way C writes numbers, never the way the interface does
	

private:
	static QString				_lastQLocaleId;
	static QLocale				_lastQLocale;
};

#endif // QUTILS_H
