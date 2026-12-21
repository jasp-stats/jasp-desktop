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

	//The DataLibraryFileSystem rebuilds itself whenever the modules or their translations change, and tells us exactly what changed.
	//The crumbs are derived from the path of the filesystem, so they can never hold on to the crumbs of an older folder.
	connect(_fsbmDataLibrary, &DataLibraryFileSystem::entriesReset,		this, &DataLibraryListModel::onEntriesReset);
	connect(_fsbmDataLibrary, &DataLibraryFileSystem::entriesReplaced,	this, &DataLibraryListModel::onEntriesReplaced);
}

///Back to the root, rebuilding the whole library
void DataLibraryListModel::refresh()
{
	_fsbmDataLibrary->setPath(DataLibraryFileSystem::rootelementname); //This refreshes and resets the view
}

void DataLibraryListModel::changePath(const QString &name, const QString &path)
{
	// Called from datalibrarylist. The name is not needed: the crumbs are derived from the path.
	Q_UNUSED(name)
	_fsbmDataLibrary->setPath(path); //This refreshes and resets the view
}

void DataLibraryListModel::changePathCrumbIndex(const int &index)
{
	// Called from the breadcrumbs: the folder of crumb i is the prefix of the current path up to its (i + 1) segments
	const QStringList	parts	= _fsbmDataLibrary->path().split('/', Qt::SkipEmptyParts);
	QString				path;

	for(int i = 0; i < parts.size() && i <= index; i++)
		path += (i ? "/" : "") + parts[i];

	_fsbmDataLibrary->setPath(path); //This refreshes and resets the view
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

	_fsbmDataLibrary->setPath(DataLibraryFileSystem::rootelementname);  //Reset begin screen datalibrary (the same as with key navigation).
}

void DataLibraryListModel::onEntriesReset()
{
	beginResetModel();
	endResetModel();

	syncCrumbs();
}

void DataLibraryListModel::onEntriesReplaced(int first, int removedCount, int insertedCount)
{
	if(removedCount == insertedCount)
	{
		if(removedCount > 0)
			emit dataChanged(index(first, 0), index(first + removedCount - 1, 0));
	}
	else if(removedCount == 0)
	{
		beginInsertRows(QModelIndex(), first, first + insertedCount - 1);
		endInsertRows();
	}
	else if(insertedCount == 0)
	{
		beginRemoveRows(QModelIndex(), first, first + removedCount - 1);
		endRemoveRows();
	}
	else
	{
		beginRemoveRows(QModelIndex(), first, first + removedCount - 1);
		endRemoveRows();
		beginInsertRows(QModelIndex(), first, first + insertedCount - 1);
		endInsertRows();
	}
}

void DataLibraryListModel::syncCrumbs()
{
	QStringList names { _dataLibraryBreadCrumbsListModel->rootName() };
	names.append(_fsbmDataLibrary->crumbNames(_fsbmDataLibrary->path()));
	_dataLibraryBreadCrumbsListModel->setCrumbs(names);
}
