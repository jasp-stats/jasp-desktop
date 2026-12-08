#ifndef TESTQML_H
#define TESTQML_H

#include <QtQuickTest>
#include <QObject>
#include "workspace.h"
#include "utilities/allhelp.h"

class PreferencesModelBase;
class DataSetProvider;
class QQmlEngine;
class JaspTheme;

/// Minimal stand-in for MainWindow in the QML test engine (the harness never constructs
/// the real one, whose registration happens in its constructor): just the DataSetWindow
/// visibility flag, so DataSetWindow.qml's close() and any test toggling have something
/// to bind to.
class QmlTestMainWindowStub : public QObject
{
	Q_OBJECT
	Q_PROPERTY(bool dataSetWindowVisible READ dataSetWindowVisible WRITE setDataSetWindowVisible NOTIFY dataSetWindowVisibleChanged)

public:
	explicit QmlTestMainWindowStub(QObject * parent = nullptr) : QObject(parent) {}

	bool	dataSetWindowVisible()	const	{ return _dataSetWindowVisible; }
	void	setDataSetWindowVisible(bool dataSetWindowVisible)
	{
		if(dataSetWindowVisible == _dataSetWindowVisible) return;
		_dataSetWindowVisible = dataSetWindowVisible;
		emit dataSetWindowVisibleChanged();
	}

signals:
	void	dataSetWindowVisibleChanged();

private:
	bool	_dataSetWindowVisible	= false;
};

/// Minimal stand-in for HelpModel (the harness has none): HelpButton's onHelpMDChanged
/// touches helpModel.visible/markdown, which would ReferenceError on every help-page switch.
class QmlTestHelpModelStub : public QObject
{
	Q_OBJECT
	Q_PROPERTY(bool		visible		READ visible		CONSTANT)
	Q_PROPERTY(QString	markdown	READ markdown		WRITE setMarkdown	NOTIFY markdownChanged)

public:
	explicit QmlTestHelpModelStub(QObject * parent = nullptr) : QObject(parent) {}

	bool		visible()	const	{ return false; }
	QString		markdown()	const	{ return _markdown; }
	void		setMarkdown(const QString & markdown) { if(markdown == _markdown) return; _markdown = markdown; emit markdownChanged(); }

signals:
	void	markdownChanged();

private:
	QString	_markdown;
};

/// Minimal stand-in for DataSetPackage in the QML test engine (the harness never constructs
/// the real one): it exposes the harness's real Workspace singleton, so windows that read
/// `dataSetPackage.workspace` bind to actual data (shown dataset, computed state, ...) and
/// pane-visibility flows can be driven in tests.
class QmlTestDataSetPackageStub : public QObject
{
	Q_OBJECT
	Q_PROPERTY(Workspace * workspace READ workspace CONSTANT)

public:
	explicit QmlTestDataSetPackageStub(QObject * parent = nullptr) : QObject(parent) {}

	Workspace *	workspace() const;
};

class TestQml : public QObject
{
	Q_OBJECT
public:
	explicit TestQml(QObject *parent = nullptr);

public slots:
	void applicationAvailable();

	void qmlEngineAvailable(QQmlEngine *engine);

	void cleanupTestCase();

private:
	QmlTestMainWindowStub		_qmlTestMainWindow;
	QmlTestHelpModelStub		_qmlTestHelpModel;
	QmlTestDataSetPackageStub	_qmlTestDataSetPackage;
	AllHelp						_qmlTestAllHelp{ nullptr };
};

#endif // TESTQML_H
