#ifndef QMLUTILS_H
#define QMLUTILS_H

#include <QObject>
#include <QJSValue>
#include <QQuickItem>
#include <QDir>
#include <QQmlEngine>
#include <QStringList>
#include <QVariantList>

struct qmlLoadError  : public std::runtime_error
{
	qmlLoadError(std::string msg) : std::runtime_error(msg) {}
	const char* what() const noexcept override;
};

/// Simply links through utilities for use in and around QML
class QmlUtils : public QObject
{
	Q_OBJECT
public:
	explicit QmlUtils(QObject *parent = nullptr);

	static void setGlobalPropertiesInQMLContext(QQmlContext * ctxt);
	static void setupQMLEngine(QQmlEngine* engine);
	static void registerQmlModuleTypes();

#ifdef linux
// Functions for qml cache bug workaround on linux
public:
	static void configureQMLCacheDir();
private:
	static QDir generateQMLCacheDir();
#endif


public slots:
	///Shared fuzzy subsequence search for QML; see Common/fuzzysearch.h.
	///Returns { index, text, positions } for every matching candidate, in candidate order.
	QVariantList	fuzzyMatches(		const QStringList & candidates, const QString & query, int maxResults = 50);

	QString		encodeAllColumnNames(	const QString	& str);
	QString		decodeAllColumnNames(	const QString	& str);

	QJSValue	encodeJson(				const QJSValue	& val, QQuickItem * caller);
	QJSValue	decodeJson(				const QJSValue	& val, QQuickItem * caller);
	
	double		variantToDouble(		const QVariant	& val);
	int			variantToInt(			const QVariant	& val);

};

QObject * instantiateQml(							const QUrl 	& filePath, const std::string & moduleName,																		QQmlContext * ctxt = nullptr);
QObject * instantiateQml(const QString 	& qmlTxt, 	const QUrl & url, 		const std::string & moduleName, const std::string & whatAmILoading, const std::string & filename, 	QQmlContext * ctxt = nullptr);

#endif // QMLUTILS_H
