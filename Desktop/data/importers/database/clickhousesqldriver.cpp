#include "clickhousesqldriver.h"

#include <mutex>
#include <QCoreApplication>
#include <QDate>
#include <QDateTime>
#include <QEventLoop>
#include <QJsonArray>
#include <QJsonDocument>
#include <QJsonObject>
#include <QNetworkAccessManager>
#include <QNetworkReply>
#include <QNetworkRequest>
#include <QSqlDatabase>
#include <QSqlError>
#include <QSqlField>
#include <QUrlQuery>

const char * ClickHouseSqlDriver::driverName = "QCLICKHOUSE";

namespace
{
	//How long a single request may stay without any data transferred before it is aborted
	constexpr int	transferTimeoutMs	= 10 * 60 * 1000;
	constexpr int	defaultHttpPort		= 8123,
					defaultHttpsPort	= 8443;

	QString translate(const char * text)
	{
		return QCoreApplication::translate("ClickHouseSqlDriver", text);
	}

	QVariant convertValue(const QJsonValue & value, QMetaType type)
	{
		if(value.isNull() || value.isUndefined())
			return QVariant(type);

		switch(type.id())
		{
		case QMetaType::Bool:
			return value.isBool() ? value.toBool() : QVariant(value.toVariant().toBool());

		case QMetaType::Int:
			return value.isDouble() ? QVariant(value.toInt()) : QVariant(value.toString().toInt());

		case QMetaType::LongLong:
			//64 bit integers come quoted so they don't lose precision in JSON
			return value.isString() ? QVariant(value.toString().toLongLong()) : QVariant(qlonglong(value.toDouble()));

		case QMetaType::ULongLong:
			return value.isString() ? QVariant(value.toString().toULongLong()) : QVariant(qulonglong(value.toDouble()));

		case QMetaType::Double:
		{
			if(value.isDouble())
				return value.toDouble();

			bool	ok;
			double	d = value.toString().toDouble(&ok);
			return ok ? QVariant(d) : QVariant(type);
		}

		case QMetaType::QDate:
			return QDate::fromString(value.toString(), Qt::ISODate);

		case QMetaType::QDateTime:
			return QDateTime::fromString(value.toString(), Qt::ISODateWithMs);

		default:
			if(value.isString())	return value.toString();
			if(value.isArray())		return QString::fromUtf8(QJsonDocument(value.toArray()).toJson(QJsonDocument::Compact));
			if(value.isObject())	return QString::fromUtf8(QJsonDocument(value.toObject()).toJson(QJsonDocument::Compact));
			return value.toVariant().toString();
		}
	}
}

void ClickHouseSqlDriver::registerDriver()
{
	static std::once_flag registered;
	std::call_once(registered, []() { QSqlDatabase::registerSqlDriver(driverName, new QSqlDriverCreator<ClickHouseSqlDriver>()); });
}

ClickHouseSqlDriver::ClickHouseSqlDriver(QObject * parent) : QSqlDriver(parent)
{
}

bool ClickHouseSqlDriver::hasFeature(DriverFeature feature) const
{
	switch(feature)
	{
	case QuerySize:
	case Unicode:
		return true;
	default:
		return false;
	}
}

bool ClickHouseSqlDriver::open(const QString & db, const QString & user, const QString & password, const QString & host, int port, const QString &)
{
	if(isOpen())
		close();

	QString hostname = host.trimmed();
	if(hostname.isEmpty())
		hostname = "localhost";

	_url = QUrl(hostname.contains("://") ? hostname : "http://" + hostname);

	if(!_url.isValid() || _url.host().isEmpty() || (_url.scheme() != "http" && _url.scheme() != "https"))
	{
		setLastError(QSqlError(translate("Invalid ClickHouse host"), translate("Expected a host like 'localhost' or 'https://example.com', got '%1'").arg(host), QSqlError::ConnectionError));
		setOpenError(true);
		return false;
	}

	if(port > 0)				_url.setPort(port);
	else if(_url.port() == -1)	_url.setPort(_url.scheme() == "https" ? defaultHttpsPort : defaultHttpPort);

	_url.setPath("/");

	_database	= db;
	_user		= user;
	_password	= password;

	QByteArray	body;
	QString		error;

	if(!execute("SELECT 1", body, error))
	{
		setLastError(QSqlError(translate("Could not connect to ClickHouse"), error, QSqlError::ConnectionError));
		setOpenError(true);
		return false;
	}

	setOpen(true);
	setOpenError(false);
	return true;
}

void ClickHouseSqlDriver::close()
{
	setOpen(false);
	setOpenError(false);
}

QSqlResult * ClickHouseSqlDriver::createResult() const
{
	return new ClickHouseSqlResult(this);
}

QString ClickHouseSqlDriver::escapeIdentifier(const QString & identifier, IdentifierType) const
{
	if(identifier.size() >= 2 && identifier.startsWith('`') && identifier.endsWith('`'))
		return identifier;

	QString escaped = identifier;
	escaped.replace("\\", "\\\\").replace("`", "\\`");
	return '`' + escaped + '`';
}

bool ClickHouseSqlDriver::execute(const QString & statement, QByteArray & body, QString & error) const
{
	QUrl		url = _url;
	QUrlQuery	params;

	if(!_database.isEmpty())
		params.addQueryItem("database", _database);

	//Used for statements without their own FORMAT clause, which is what the result parser expects
	params.addQueryItem("default_format",							"JSONCompact");
	params.addQueryItem("output_format_json_quote_64bit_integers",	"1");
	params.addQueryItem("date_time_output_format",					"iso");
	url.setQuery(params);

	QNetworkRequest request(url);
	request.setHeader(QNetworkRequest::ContentTypeHeader, "text/plain; charset=utf-8");
	request.setTransferTimeout(transferTimeoutMs);

	if(!_user.isEmpty())		request.setRawHeader("X-ClickHouse-User",	_user.toUtf8());
	if(!_password.isEmpty())	request.setRawHeader("X-ClickHouse-Key",	_password.toUtf8());

	//A local manager and event loop keep this synchronous, as QSqlDriver expects, and work in whichever thread runs the query
	QNetworkAccessManager	manager;
	QNetworkReply		*	reply = manager.post(request, statement.toUtf8());
	QEventLoop				loop;

	QObject::connect(reply, &QNetworkReply::finished, &loop, &QEventLoop::quit);
	if(!reply->isFinished())
		loop.exec();

	body			= reply->readAll();
	int httpStatus	= reply->attribute(QNetworkRequest::HttpStatusCodeAttribute).toInt();
	bool ok			= reply->error() == QNetworkReply::NoError && httpStatus == 200;

	if(!ok)
	{
		//ClickHouse puts its exception message in the body, prefer that over the generic network error
		QString serverMessage = QString::fromUtf8(body).trimmed();
		error = serverMessage.isEmpty() ? reply->errorString() : serverMessage;
	}

	reply->deleteLater();
	return ok;
}

ClickHouseSqlResult::ClickHouseSqlResult(const ClickHouseSqlDriver * driver) : QSqlResult(driver), _driver(driver)
{
}

QMetaType ClickHouseSqlResult::metaTypeFor(const QString & clickHouseType)
{
	QString type = clickHouseType.trimmed();

	//Wrappers that don't change how a value is represented
	for(const QString & wrapper : { QString("Nullable("), QString("LowCardinality(") })
		while(type.startsWith(wrapper) && type.endsWith(')'))
			type = type.mid(wrapper.size(), type.size() - wrapper.size() - 1).trimmed();

	if(type == "Bool")
		return QMetaType(QMetaType::Bool);

	if(type == "Int8" || type == "Int16" || type == "Int32" || type == "UInt8" || type == "UInt16")
		return QMetaType(QMetaType::Int);

	if(type == "Int64" || type == "UInt32")
		return QMetaType(QMetaType::LongLong);

	if(type == "UInt64")
		return QMetaType(QMetaType::ULongLong);

	if(type.startsWith("Float") || type == "BFloat16" || type.startsWith("Decimal"))
		return QMetaType(QMetaType::Double);

	if(type == "Date" || type == "Date32")
		return QMetaType(QMetaType::QDate);

	if(type.startsWith("DateTime"))
		return QMetaType(QMetaType::QDateTime);

	//Strings, UUIDs, enums, IPs, 128/256 bit integers and composite types are handed over as text
	return QMetaType(QMetaType::QString);
}

bool ClickHouseSqlResult::parseJsonCompact(const QByteArray & body, QSqlRecord & record, QVector<QVector<QVariant>> & rows, QString & error)
{
	record.clear();
	rows.clear();

	QJsonParseError	parseError;
	QJsonDocument	doc = QJsonDocument::fromJson(body, &parseError);

	if(parseError.error != QJsonParseError::NoError || !doc.isObject())
	{
		error = translate("Could not read the result from ClickHouse (%1). Remove any FORMAT clause from the query, JASP requests the format itself.").arg(parseError.errorString());
		return false;
	}

	const QJsonObject	root	= doc.object();
	const QJsonArray	meta	= root.value("meta").toArray(),
						data	= root.value("data").toArray();

	QVector<QMetaType> types;
	types.reserve(meta.size());

	for(const QJsonValue & column : meta)
	{
		const QJsonObject	columnObj	= column.toObject();
		QMetaType			type		= metaTypeFor(columnObj.value("type").toString());

		types.push_back(type);
		record.append(QSqlField(columnObj.value("name").toString(), type));
	}

	rows.reserve(data.size());

	for(const QJsonValue & rowValue : data)
	{
		const QJsonArray	rowArray = rowValue.toArray();
		QVector<QVariant>	row;
		row.reserve(types.size());

		for(qsizetype col = 0; col < types.size(); col++)
			row.push_back(convertValue(col < rowArray.size() ? rowArray.at(col) : QJsonValue(), types[col]));

		rows.push_back(row);
	}

	return true;
}

bool ClickHouseSqlResult::reset(const QString & query)
{
	setActive(false);
	setAt(QSql::BeforeFirstRow);
	_record.clear();
	_rows.clear();

	if(!_driver || !_driver->isOpen())
	{
		setLastError(QSqlError(translate("Not connected to ClickHouse"), QString(), QSqlError::ConnectionError));
		return false;
	}

	QByteArray	body;
	QString		error;

	if(!_driver->execute(query, body, error))
	{
		setLastError(QSqlError(translate("ClickHouse query failed"), error, QSqlError::StatementError));
		return false;
	}

	//Statements like CREATE or INSERT return an empty body
	if(body.trimmed().isEmpty())
	{
		setSelect(false);
		setActive(true);
		return true;
	}

	if(!parseJsonCompact(body, _record, _rows, error))
	{
		setLastError(QSqlError(translate("ClickHouse query failed"), error, QSqlError::StatementError));
		return false;
	}

	setSelect(true);
	setActive(true);
	return true;
}

bool ClickHouseSqlResult::fetch(int index)
{
	if(index < 0 || index >= _rows.size())
		return false;

	setAt(index);
	return true;
}

bool ClickHouseSqlResult::fetchFirst()
{
	return fetch(0);
}

bool ClickHouseSqlResult::fetchLast()
{
	return fetch(_rows.size() - 1);
}

QVariant ClickHouseSqlResult::data(int column)
{
	if(at() < 0 || at() >= _rows.size() || column < 0 || column >= _rows[at()].size())
		return QVariant();

	return _rows[at()][column];
}

bool ClickHouseSqlResult::isNull(int column)
{
	return data(column).isNull();
}

int ClickHouseSqlResult::size()
{
	return isSelect() ? int(_rows.size()) : -1;
}

int ClickHouseSqlResult::numRowsAffected()
{
	return -1;
}

QSqlRecord ClickHouseSqlResult::record() const
{
	return _record;
}
