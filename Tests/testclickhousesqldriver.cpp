#include <QtTest>
#include <QSqlDatabase>
#include <QSqlError>
#include <QSqlField>
#include <QSqlQuery>
#include <QSqlRecord>
#include "../Desktop/data/importers/database/clickhousesqldriver.h"

///
/// Unit tests for the result parsing, plus tests against a real ClickHouse server that run when
/// JASP_TEST_CLICKHOUSE_HOST is set (e.g. "localhost", or "https://..."), optionally with
/// JASP_TEST_CLICKHOUSE_PORT, JASP_TEST_CLICKHOUSE_USER and JASP_TEST_CLICKHOUSE_PASSWORD.
///
class TestClickHouseSqlDriver : public QObject
{
	Q_OBJECT

	QSqlDatabase openTestDatabase(const QString & connectionName, const QString & password)
	{
		ClickHouseSqlDriver::registerDriver();

		QSqlDatabase db = QSqlDatabase::addDatabase(ClickHouseSqlDriver::driverName, connectionName);
		db.setHostName(qEnvironmentVariable("JASP_TEST_CLICKHOUSE_HOST"));
		db.setPort(qEnvironmentVariableIntValue("JASP_TEST_CLICKHOUSE_PORT"));
		db.setUserName(qEnvironmentVariable("JASP_TEST_CLICKHOUSE_USER"));
		db.setPassword(password);
		db.open();
		return db;
	}

	bool haveServer() const { return qEnvironmentVariableIsSet("JASP_TEST_CLICKHOUSE_HOST"); }

private slots:
	void metaTypes()
	{
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("Int32").id(),							QMetaType::Int);
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("Nullable(Int64)").id(),					QMetaType::LongLong);
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("UInt64").id(),							QMetaType::ULongLong);
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("Float64").id(),							QMetaType::Double);
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("Decimal(18, 4)").id(),					QMetaType::Double);
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("Bool").id(),								QMetaType::Bool);
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("Date32").id(),							QMetaType::QDate);
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("DateTime64(3, 'UTC')").id(),				QMetaType::QDateTime);
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("LowCardinality(Nullable(String))").id(),	QMetaType::QString);
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("Array(UInt8)").id(),						QMetaType::QString);
		QCOMPARE(ClickHouseSqlResult::metaTypeFor("UInt128").id(),							QMetaType::QString);
	}

	void parseJsonCompact()
	{
		const QByteArray body = R"json({
			"meta": [
				{"name": "id",		"type": "UInt64"},
				{"name": "score",	"type": "Nullable(Float64)"},
				{"name": "name",	"type": "String"},
				{"name": "day",		"type": "Date"},
				{"name": "tags",	"type": "Array(String)"}
			],
			"data": [
				["18446744073709551615", 1.5, "a", "2024-01-02", ["x", "y"]],
				["2", null, "b", "2024-01-03", []]
			],
			"rows": 2
		})json";

		QSqlRecord					record;
		QVector<QVector<QVariant>>	rows;
		QString						error;

		QVERIFY2(ClickHouseSqlResult::parseJsonCompact(body, record, rows, error), qPrintable(error));

		QCOMPARE(record.count(),					5);
		QCOMPARE(record.fieldName(1),				QString("score"));
		QCOMPARE(record.field(1).metaType().id(),	QMetaType::Double);
		QCOMPARE(rows.size(),						2);

		QCOMPARE(rows[0][0].toULongLong(),			18446744073709551615ULL);
		QCOMPARE(rows[0][1].toDouble(),				1.5);
		QCOMPARE(rows[0][2].toString(),				QString("a"));
		QCOMPARE(rows[0][3].toDate(),				QDate(2024, 1, 2));
		QCOMPARE(rows[0][4].toString(),				QString(R"(["x","y"])"));

		QVERIFY(rows[1][1].isNull());
		QCOMPARE(rows[1][1].typeId(),				int(QMetaType::Double));
	}

	void parseInvalidResponse()
	{
		QSqlRecord					record;
		QVector<QVector<QVariant>>	rows;
		QString						error;

		QVERIFY(!ClickHouseSqlResult::parseJsonCompact("1\ta\n", record, rows, error));
		QVERIFY(error.contains("FORMAT"));
	}

	void serverQuery()
	{
		if(!haveServer())
			QSKIP("JASP_TEST_CLICKHOUSE_HOST not set");

		QSqlDatabase db = openTestDatabase("serverQuery", qEnvironmentVariable("JASP_TEST_CLICKHOUSE_PASSWORD"));
		QVERIFY2(db.isOpen(), qPrintable(db.lastError().text()));

		QSqlQuery query(db);
		query.setForwardOnly(true);
		QVERIFY2(query.exec(
			"SELECT number AS n, number / 2 AS half, toString(number) AS s, "
			"if(number = 1, NULL, number) AS maybe, toDate('2024-01-01') + number AS day "
			"FROM system.numbers LIMIT 3"), qPrintable(query.lastError().text()));
		QVERIFY(query.isSelect());
		QVERIFY(query.isActive());

		QSqlRecord record = query.record();
		QCOMPARE(record.count(),					5);
		QCOMPARE(record.fieldName(0),				QString("n"));
		QCOMPARE(record.field(0).metaType().id(),	QMetaType::ULongLong);
		QCOMPARE(record.field(1).metaType().id(),	QMetaType::Double);
		QCOMPARE(record.field(4).metaType().id(),	QMetaType::QDate);

		//This is how DatabaseImporter reads the rows
		QVERIFY(query.next());
		int rowCount = 0;
		do
		{
			QCOMPARE(query.value(0).toULongLong(),	qulonglong(rowCount));
			QCOMPARE(query.value(1).toDouble(),		rowCount / 2.0);
			QCOMPARE(query.value(2).toString(),		QString::number(rowCount));
			QCOMPARE(query.value(3).isNull(),		rowCount == 1);
			QCOMPARE(query.value(4).toDate(),		QDate(2024, 1, 1).addDays(rowCount));
			rowCount++;
		}
		while(query.next());

		QCOMPARE(rowCount, 3);
	}

	void serverQueryError()
	{
		if(!haveServer())
			QSKIP("JASP_TEST_CLICKHOUSE_HOST not set");

		QSqlDatabase db = openTestDatabase("serverQueryError", qEnvironmentVariable("JASP_TEST_CLICKHOUSE_PASSWORD"));
		QVERIFY2(db.isOpen(), qPrintable(db.lastError().text()));

		QSqlQuery query(db);
		QVERIFY(!query.exec("SELECT * FROM table_that_does_not_exist_for_jasp"));
		QVERIFY(query.lastError().text().contains("table_that_does_not_exist_for_jasp"));
	}

	void serverWrongPassword()
	{
		if(!haveServer())
			QSKIP("JASP_TEST_CLICKHOUSE_HOST not set");

		QSqlDatabase db = openTestDatabase("serverWrongPassword", "definitely-not-the-password");
		QVERIFY(!db.isOpen());
		QVERIFY(!db.lastError().text().isEmpty());
	}
};

QTEST_GUILESS_MAIN(TestClickHouseSqlDriver)
#include "testclickhousesqldriver.moc"
