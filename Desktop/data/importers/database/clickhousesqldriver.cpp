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

		//ClickHouse quotes 64 bit integers by default (output_format_json_quote_64bit_integers) so they don't lose precision in JSON.
		//A server set up not to quote them sends numbers, which are exact as long as they fit in a qint64.
		case QMetaType::LongLong:
			return value.isString() ? QVariant(value.toString().toLongLong()) : QVariant(qlonglong(value.toInteger()));

		case QMetaType::ULongLong:
		{
			if(value.isString())
				return value.toString().toULongLong();

			const qint64 integer = value.toInteger(-1);
			return integer >= 0 ? QVariant(qulonglong(integer)) : QVariant(qulonglong(value.toDouble()));
		}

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
		{
			//ClickHouse writes "YYYY-MM-DD hh:mm:ss[.fff]" in the timezone of the column or server by default (date_time_output_format).
			//That is read as a time without a zone, which is what the other drivers do for a timestamp.
			QString text = value.toString();
			if(text.size() > 10 && text[10] == ' ')
				text[10] = 'T';
			return QDateTime::fromString(text, Qt::ISODateWithMs);
		}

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
	_networkThread.setObjectName("ClickHouseSqlDriver");
}

ClickHouseSqlDriver::~ClickHouseSqlDriver()
{
	stopNetwork();
}

void ClickHouseSqlDriver::startNetwork()
{
	if(_networkThread.isRunning())
		return;

	//Moved before its first use, so everything it creates lives in the network thread
	_network = new QNetworkAccessManager();
	_network->moveToThread(&_networkThread);
	QObject::connect(&_networkThread, &QThread::finished, _network, &QObject::deleteLater);

	_networkThread.start();
}

void ClickHouseSqlDriver::stopNetwork()
{
	if(!_networkThread.isRunning())
		return;

	//Deletes the manager, and with it any connection it kept open to the server
	_networkThread.quit();
	_networkThread.wait();
	_network = nullptr;
}

bool ClickHouseSqlDriver::isNetworkRunning() const
{
	return _networkThread.isRunning();
}

QUrl ClickHouseSqlDriver::serverUrl(const QString & host, int port)
{
	QString hostname = host.trimmed();
	if(hostname.isEmpty())
		hostname = "localhost";

	const bool hasScheme = hostname.contains("://");

	//A bare IPv6 address needs brackets to be the host of a URL
	if(!hasScheme && hostname.count(':') > 1 && !hostname.startsWith('['))
		hostname = '[' + hostname + ']';

	QUrl url(hasScheme ? hostname : (port == defaultHttpsPort ? "https://" : "http://") + hostname);

	if(!url.isValid() || url.host().isEmpty() || (url.scheme() != "http" && url.scheme() != "https"))
		return QUrl();

	if(port > 0)				url.setPort(port);
	else if(url.port() == -1)	url.setPort(url.scheme() == "https" ? defaultHttpsPort : defaultHttpPort);

	url.setPath("/");

	return url;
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

	_url = serverUrl(host, port);

	if(!_url.isValid())
	{
		setLastError(QSqlError(translate("Invalid ClickHouse host"), translate("Expected a host like 'localhost' or 'https://example.com', got '%1'").arg(host), QSqlError::ConnectionError));
		setOpenError(true);
		return false;
	}

	_database	= db;
	_user		= user;
	_password	= password;

	startNetwork();

	QByteArray	body;
	QString		error;

	if(!execute("SELECT 1", body, error))
	{
		stopNetwork();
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
	stopNetwork();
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
	if(!_network)
	{
		error = translate("Not connected to ClickHouse");
		return false;
	}

	QUrl		url = _url;
	QUrlQuery	params;

	if(!_database.isEmpty())
		params.addQueryItem("database", _database);

	//Used for statements without their own FORMAT clause, which is what the result parser expects
	params.addQueryItem("default_format",							"JSONCompact");
	//No settings (like output_format_*) are sent along, as an account with readonly=1 may not change any and its every request would fail.
	//Have the server finish the query before it sends the status, so an error halfway through can't arrive after a "200 OK" with part of the rows
	params.addQueryItem("wait_end_of_query",						"1");
	url.setQuery(params);

	QNetworkRequest request(url);
	request.setHeader(QNetworkRequest::ContentTypeHeader, "text/plain; charset=utf-8");
	request.setTransferTimeout(transferTimeoutMs);

	if(!_user.isEmpty())		request.setRawHeader("X-ClickHouse-User",	_user.toUtf8());
	if(!_password.isEmpty())	request.setRawHeader("X-ClickHouse-Key",	_password.toUtf8());

	const QByteArray	payload = statement.toUtf8();
	bool				ok		= false;

	//The calling thread blocks until the request is done, like with the other Qt SQL drivers, instead of running an event loop of its own,
	//which would process clicks and timers that start other queries on this connection while this one is still running.
	QMetaObject::invokeMethod(_network, [&]()
	{
		QNetworkReply	*	reply = _network->post(request, payload);
		QEventLoop			loop;

		QObject::connect(reply, &QNetworkReply::finished, &loop, &QEventLoop::quit);
		if(!reply->isFinished())
			loop.exec();

		body					= reply->readAll();
		int			httpStatus	= reply->attribute(QNetworkRequest::HttpStatusCodeAttribute).toInt();
		QByteArray	exception	= reply->rawHeader("X-ClickHouse-Exception-Code");

		ok = reply->error() == QNetworkReply::NoError && httpStatus == 200 && exception.isEmpty();

		if(!ok)
		{
			//ClickHouse puts its exception message in the body, prefer that over the generic network error
			QString serverMessage = QString::fromUtf8(body).trimmed();
			error = serverMessage.isEmpty() ? reply->errorString() : serverMessage;
		}

		delete reply;
	}, Qt::BlockingQueuedConnection);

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

	//An error after the first rows were sent ends the document with an "exception", what came before it is incomplete
	if(root.contains("exception"))
	{
		error = root.value("exception").toString();
		return false;
	}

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
