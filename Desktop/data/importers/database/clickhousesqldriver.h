#ifndef CLICKHOUSESQLDRIVER_H
#define CLICKHOUSESQLDRIVER_H

#include <QSqlDriver>
#include <QSqlResult>
#include <QSqlRecord>
#include <QThread>
#include <QUrl>
#include <QVariant>
#include <QVector>

class QNetworkAccessManager;

///
/// A Qt SQL driver ("QCLICKHOUSE") that talks to ClickHouse over its HTTP interface.
/// Qt has no ClickHouse driver of its own, and going through ODBC requires users to install and configure a separate driver.
/// The HTTP interface is always available on a ClickHouse server, so this needs nothing beyond JASP itself.
///
/// Connection settings map as follows:
///  - hostname:	the server, optionally with a scheme, e.g. "localhost", "::1" or "https://abc.clickhouse.cloud"
///  				(without a scheme: https for port 8443, http otherwise)
///  - port:		the HTTP(S) port, defaults to 8123 (or 8443 for https)
///  - database:	the default database for queries (optional)
///  - username/password: sent as X-ClickHouse-User/X-ClickHouse-Key
///
/// Query results are requested as JSONCompact and are read completely before being handed to Qt, which is fine for the dataset sizes JASP loads.
///
/// Requests run on a thread of the driver's own, while the calling thread blocks like it does with the other Qt SQL drivers.
/// That keeps one connection open across queries and means no events (clicks, timers) get processed in the middle of a query.
/// The thread, and with it the connection to the server, exists only while the driver is open.
///
class ClickHouseSqlDriver : public QSqlDriver
{
	Q_OBJECT
public:
	static const char *		driverName;

	///Registers the driver with QSqlDatabase under driverName, safe to call more than once
	static void				registerDriver();

	explicit				ClickHouseSqlDriver(QObject * parent = nullptr);
							~ClickHouseSqlDriver()																															override;

	///Turns the hostname and port as entered into the URL of the HTTP interface, or an invalid QUrl if the hostname can't be one
	static QUrl				serverUrl(const QString & host, int port);

	bool					hasFeature(DriverFeature feature)																										const	override;
	bool					open(const QString & db, const QString & user, const QString & password, const QString & host, int port, const QString & connOpts)				override;
	void					close()																																			override;
	QSqlResult *			createResult()																															const	override;
	QString					escapeIdentifier(const QString & identifier, IdentifierType type)																		const	override;

	///Runs a statement and returns the raw response body, or sets error and returns false
	bool					execute(const QString & statement, QByteArray & body, QString & error)																	const;

	///Whether the network thread runs, which it does only while open, exposed for testing
	bool					isNetworkRunning()																														const;

private:
	void					startNetwork();
	void					stopNetwork();

	QUrl					_url;
	QString					_database,
							_user,
							_password;
	QThread					_networkThread;
	QNetworkAccessManager *	_network	= nullptr; ///< Lives in _networkThread
};

class ClickHouseSqlResult : public QSqlResult
{
public:
	explicit				ClickHouseSqlResult(const ClickHouseSqlDriver * driver);

	///Parses a JSONCompact response, exposed for testing
	static bool				parseJsonCompact(const QByteArray & body, QSqlRecord & record, QVector<QVector<QVariant>> & rows, QString & error);

	///Turns a ClickHouse type name (e.g. "Nullable(Int32)") into the QMetaType JASP should treat the column as
	static QMetaType		metaTypeFor(const QString & clickHouseType);

protected:
	bool					reset(const QString & query)	override;
	bool					fetch(int index)				override;
	bool					fetchFirst()					override;
	bool					fetchLast()						override;
	QVariant				data(int column)				override;
	bool					isNull(int column)				override;
	int						size()							override;
	int						numRowsAffected()				override;
	QSqlRecord				record()				const	override;

private:
	const ClickHouseSqlDriver	*	_driver;
	QSqlRecord						_record;
	QVector<QVector<QVariant>>		_rows;
};

#endif // CLICKHOUSESQLDRIVER_H
