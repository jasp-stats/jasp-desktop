#include "datalibrarylistmodel.h"
#include "filesystementry.h"
#include <QFileInfo>
#include <QDir>
#include "log.h"
#include "datalibrary.h"
#include "modules/dynamicmodules.h"
#include "utilities/messageforwarder.h"

DataLibraryListModel::DataLibraryListModel(FileMenuObject *parent, DataLibraryBreadCrumbsListModel* crumbs) : FileMenuBasicListModel(parent, new DataLibraryFileSystem(parent,  DataLibraryFileSystem::rootelementname )), _dataLibraryBreadCrumbsListModel(crumbs)
{
	_fsbmDataLibrary = static_cast<DataLibraryFileSystem*>(_model);

	//The Data Library is made of the DataLibrary.qml files of JASP and of the modules: when they (or their translations) change, it is rebuilt.
	//The modules are initialized one by one, so wait a moment before refreshing.
	_refreshTimer.setSingleShot(true);
	_refreshTimer.setInterval(200);
	connect(&_refreshTimer,		&QTimer::timeout,						this,			&DataLibraryListModel::refresh);
	connect(_fsbmDataLibrary,	&DataLibraryFileSystem::libraryChanged,	&_refreshTimer,	qOverload<>(&QTimer::start));

	if(DynamicModules::dynMods())
	{
		connect(DynamicModules::dynMods(), &DynamicModules::loadedModulesChanged,	&_refreshTimer,	qOverload<>(&QTimer::start));
		connect(DynamicModules::dynMods(), &DynamicModules::dynamicModuleAdded,		&_refreshTimer,	qOverload<>(&QTimer::start));
		connect(DynamicModules::dynMods(), &DynamicModules::dynamicModuleChanged,	&_refreshTimer,	qOverload<>(&QTimer::start));
		connect(DynamicModules::dynMods(), &DynamicModules::dynamicModuleReplaced,	&_refreshTimer,	qOverload<>(&QTimer::start)); //A developer module replaces the installed one
		connect(DynamicModules::dynMods(), &DynamicModules::dynamicModuleUninstalled,&_refreshTimer,	qOverload<>(&QTimer::start));
		connect(DynamicModules::dynMods(), &DynamicModules::dataLibraryChanged,		&_refreshTimer,	qOverload<>(&QTimer::start));
	}

	//Not right away: the QML types of DataLibrary.qml are not registered yet when the file menu is constructed
	_refreshTimer.start();
}

void DataLibraryListModel::refresh()
{
	//The folders may have changed, so go back to the root
	beginResetModel();
	_fsbmDataLibrary->setPath(DataLibraryFileSystem::rootelementname);
	_fsbmDataLibrary->refresh();
	endResetModel();

	_dataLibraryBreadCrumbsListModel->refresh();
}

void DataLibraryListModel::changePath(const QString &name, const QString &path)
{
	// Called from datalibrarylist
	beginResetModel();
	_dataLibraryBreadCrumbsListModel->appendCrumb(name , path);

	_fsbmDataLibrary->setPath(path);
	_fsbmDataLibrary->refresh();

	endResetModel();
}

void DataLibraryListModel::changePathCrumbIndex(const int &index)
{
	// Called from breadcrumbs
	beginResetModel();

	QString path;

	path = _dataLibraryBreadCrumbsListModel->switchCrumb(index);

	_fsbmDataLibrary->setPath(path);
	_fsbmDataLibrary->refresh();

	endResetModel();

}

void DataLibraryListModel::openFile(const QString &path)
{
	const QString missingModuleMessage = _fsbmDataLibrary->missingModuleMessage(path);

	if(!missingModuleMessage.isEmpty())
	{
		MessageForwarder::showWarning(tr("Module missing"), missingModuleMessage);
		return;
	}

	FileMenuBasicListModel::openFile(path);
	
	changePathCrumbIndex(0);  //Reset begin screen datalibrary (the same as with key navigation).
}
