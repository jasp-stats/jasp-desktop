//
// Copyright (C) 2018-2026 University of Amsterdam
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

#include "datalibraryfilesystem.h"

#include <QDir>
#include <QFileInfo>
#include <QUrl>

#include "utilities/appdirs.h"
#include "utilities/qmlutils.h"
#include "qutils.h"
#include "log.h"
#include "mainwindow.h"
#include "modules/dynamicmodules.h"
#include "modules/ribbonmodel.h"
#include "gui/preferencesmodel.h"
#include "modules/datalibrary/datalibrarydescription.h"
#include "modules/datalibrary/datafile.h"

const QString	DataLibraryFileSystem::rootelementname		= "Categories",
				DataLibraryFileSystem::_builtInKey			= "b",
				DataLibraryFileSystem::_modulePrefix		= "m:",
				DataLibraryFileSystem::_missingModulePrefix	= "missingModule:";

DataLibraryFileSystem::DataLibraryFileSystem(QObject * parent, QString root) : FileSystem(parent)
{
	_rootPath = _path = root;

	//The Data Library is made of the DataLibrary.qml files of JASP and of the modules: when they (or their translations) change, it is rebuilt.
	//The modules are initialized one by one, so wait a moment before refreshing (and do not refresh right away:
	//the QML types of DataLibrary.qml are not registered yet when the file menu is constructed).
	_debounceTimer.setSingleShot(true);
	_debounceTimer.setInterval(200);
	connect(&_debounceTimer, &QTimer::timeout, this, &DataLibraryFileSystem::refresh);
	_debounceTimer.start();

	if(DynamicModules::dynMods())
	{
		connect(DynamicModules::dynMods(), &DynamicModules::loadedModulesChanged,		&_debounceTimer, qOverload<>(&QTimer::start));
		connect(DynamicModules::dynMods(), &DynamicModules::dynamicModuleAdded,			&_debounceTimer, qOverload<>(&QTimer::start));
		connect(DynamicModules::dynMods(), &DynamicModules::dynamicModuleChanged,		&_debounceTimer, qOverload<>(&QTimer::start));
		connect(DynamicModules::dynMods(), &DynamicModules::dynamicModuleReplaced,		&_debounceTimer, qOverload<>(&QTimer::start)); //A developer module replaces the installed one
		connect(DynamicModules::dynMods(), &DynamicModules::dynamicModuleUninstalled,	&_debounceTimer, qOverload<>(&QTimer::start));
		connect(DynamicModules::dynMods(), &DynamicModules::dataLibraryChanged,			&_debounceTimer, qOverload<>(&QTimer::start));
	}

	if(PreferencesModel::prefs()) //The debug entries come and go with the developer mode
		connect(PreferencesModel::prefs(), &PreferencesModel::developerModeChanged,		&_debounceTimer, qOverload<>(&QTimer::start));
}

///The entries marked as debug (such as debug.csv) are for developers: shown in a debug build of JASP or in developer mode
bool DataLibraryFileSystem::showDebugEntries()
{
#ifdef JASP_DEBUG
	return true;
#else
	return PreferencesModel::prefs() && PreferencesModel::prefs()->developerMode();
#endif
}

QQmlContext * DataLibraryFileSystem::qmlContext() const
{
	return MainWindow::singleton() ? MainWindow::singleton()->giveRootQmlContext() : nullptr;
}

Modules::DataLibraryDescription * DataLibraryFileSystem::builtIn()
{
	if(_builtInLoadTried || !qmlContext())
		return _builtIn;

	_builtInLoadTried = true;

	const QString dataLibraryFile = AppDirs::examples() + "/" + Modules::DynamicModule::getQmlDataLibraryFilename();

	if(!QFileInfo::exists(dataLibraryFile))
	{
		Log::log() << "The Data Library of JASP is missing: " << dataLibraryFile << std::endl;
		return nullptr;
	}

	try
	{
		QObject * obj	= instantiateQml(QUrl::fromLocalFile(dataLibraryFile), "JASP", qmlContext());
		_builtIn		= qobject_cast<Modules::DataLibraryDescription *>(obj);

		if(!_builtIn)
		{
			Log::log() << dataLibraryFile << " should have DataLibrary as root item." << std::endl;
			delete obj;
			return nullptr;
		}
	}
	catch(std::runtime_error & error)
	{
		Log::log() << "Loading the Data Library of JASP failed: " << error.what() << std::endl;
		return nullptr;
	}

	_builtIn->setParent(this);
	_builtIn->setFolder(AppDirs::examples());
	connect(_builtIn, &Modules::DataLibraryDescription::changed, &_debounceTimer, qOverload<>(&QTimer::start));

	return _builtIn;
}

Modules::DataLibraryDescription * DataLibraryFileSystem::libraryForRootKey(const QString & key)
{
	if(key == _builtInKey)
		return builtIn();

	if(key.startsWith(_modulePrefix) && DynamicModules::dynMods())
	{
		Modules::DynamicModule * mod = DynamicModules::dynMods()->dynamicModule(fq(key.mid(_modulePrefix.size())));
		return mod && mod->hasDataLibrary() ? mod->dataLibrary(qmlContext()) : nullptr;
	}

	return nullptr;
}

void DataLibraryFileSystem::setPath(QString path)
{
	_pathChangedSinceRefresh = true; //The user navigated: the refresh that setPath triggers must reset the view

	FileSystem::setPath(path); //This refreshes
}

void DataLibraryFileSystem::refresh()
{
	refreshImpl(_pathChangedSinceRefresh);
	_pathChangedSinceRefresh = false;
}

///Rebuilds the entries of the current path and compares them with the previous ones. Only when something really changed
///a signal is emitted, and then as small as possible. Navigate means the user went to another folder (or the folder is
///gone), in which case the view should simply be reset.
void DataLibraryFileSystem::refreshImpl(bool navigate)
{
	emit processingEntries();

	FileSystemEntryList			freshEntries;
	QMap<QString, QString>		freshMissingModuleMessages;

	buildEntries(freshEntries, freshMissingModuleMessages);

	const bool pathStillValid = _path == rootelementname || resolve(_path).folder;

	if(!navigate && pathStillValid && freshEntries == _entries && freshMissingModuleMessages == _missingModuleMessages)
		return; //Nothing changed: do not touch the view, so that it keeps its scroll position, its current item, etc.

	navigate = navigate || !pathStillValid;

	_missingModuleMessages = std::move(freshMissingModuleMessages);

	if(navigate)
	{
		_entries = std::move(freshEntries);

		if(!pathStillValid)
			_path = rootelementname; //The folder of the user disappeared, for instance because its module was uninstalled or replaced

		emit entriesReset();
		return;
	}

	//The same folder with changed content: emit the smallest change that covers it
	const int	oldSize = _entries.size(),
				newSize = freshEntries.size();

	int prefix = 0;
	while(prefix < oldSize && prefix < newSize && _entries[prefix] == freshEntries[prefix])
		prefix++;

	int suffix = 0;
	while(suffix < oldSize - prefix && suffix < newSize - prefix && _entries[oldSize - 1 - suffix] == freshEntries[newSize - 1 - suffix])
		suffix++;

	const int	first		= prefix,
				removed		= oldSize - prefix - suffix,
				inserted	= newSize - prefix - suffix;

	_entries = std::move(freshEntries); //Committed before the signal: the model reads the new entries when the view re-queries it

	if(removed == 0 && inserted == 0)
		emit entriesReset(); //Only the missing-module messages changed, which come from the same entries as the list: this cannot really happen, but reset to be safe
	else
		emit entriesReplaced(first, removed, inserted);
}

///The modules in the order of the ribbon, and then the others (if any) sorted by title
QStringList DataLibraryFileSystem::moduleNamesInOrder() const
{
	QStringList names;

	if(!DynamicModules::dynMods())
		return names;

	if(RibbonModel::singleton())
		for(const QString & name : RibbonModel::singleton()->getModuleOrder())
			if(DynamicModules::dynMods()->dynamicModule(fq(name)))
				names.append(name);

	QList<Modules::DynamicModule*> others;
	for(const auto & nameModule : DynamicModules::dynMods()->modules())
		if(!names.contains(tq(nameModule.first)))
			others.append(nameModule.second);

	std::sort(others.begin(), others.end(), [](Modules::DynamicModule * a, Modules::DynamicModule * b) { return a->titleQ().toLower() < b->titleQ().toLower(); });

	for(Modules::DynamicModule * mod : others)
		names.append(mod->nameQ());

	return names;
}

void DataLibraryFileSystem::buildEntries(FileSystemEntryList & entries, QMap<QString, QString> & missingModuleMessages)
{
	if (_path == rootelementname)	loadRootElements(entries, missingModuleMessages);
	else							loadFilesAndFolders(entries, missingModuleMessages, _path);
}

///The folders of JASP (the Books), then the folders of the modules, and then the files of JASP (the debug data sets)
void DataLibraryFileSystem::loadRootElements(FileSystemEntryList & entries, QMap<QString, QString> & missingModuleMessages)
{
	if(builtIn())
		addEntries(entries, missingModuleMessages, _builtIn, _path + "/" + _builtInKey, _builtIn->folder());

	FileSystemEntryList folders, files;
	for(const FileSystemEntry & entry : std::as_const(entries))
		(entry.entryType == FileSystemEntry::Folder ? folders : files).append(entry);

	if(DynamicModules::dynMods())
		loadModuleFolders(folders);

	entries = std::move(folders);
	entries.append(files);
}

void DataLibraryFileSystem::loadModuleFolders(FileSystemEntryList & entries)
{
	for(const QString & moduleName : moduleNamesInOrder())
	{
		Modules::DynamicModule			* mod	= DynamicModules::dynMods()->dynamicModule(fq(moduleName));
		Modules::DataLibraryDescription	* lib	= mod && mod->hasDataLibrary() ? mod->dataLibrary(qmlContext()) : nullptr;

		if(!lib || lib->children().isEmpty())
			continue;

		const QString	name		= lib->name().isEmpty()			? mod->titleQ()			: lib->name(),
						description	= lib->description().isEmpty()	? mod->description()	: lib->description();

		entries.append(createEntry(_path + "/" + _modulePrefix + moduleName, name, description, FileSystemEntry::Folder));
	}
}

///Path is "Categories/<b or m:moduleName>/<index of subfolder>/<index of subsubfolder>/..."
DataLibraryFileSystem::Location DataLibraryFileSystem::resolve(const QString & path)
{
	QStringList parts = path.split('/', Qt::SkipEmptyParts);

	if(parts.size() < 2 || parts[0] != rootelementname)
		return {};

	Modules::DataLibraryDescription * lib = libraryForRootKey(parts[1]);

	if(!lib)
		return {};

	Modules::DataFolder * folder = lib;

	for(int i=2; i<parts.size() && folder; i++)
	{
		bool	ok;
		int		index = parts[i].toInt(&ok);

		folder = ok && index >= 0 && index < folder->children().size() ? qobject_cast<Modules::DataFolder*>(folder->children()[index].data()) : nullptr;
	}

	return { folder, lib->folder() };
}

void DataLibraryFileSystem::loadFilesAndFolders(FileSystemEntryList & entries, QMap<QString, QString> & missingModuleMessages, const QString & path)
{
	Location location = resolve(path);

	if(location.folder)
		addEntries(entries, missingModuleMessages, location.folder, path, location.baseFolder);
	else
		Log::log() << "Data Library folder " << path << " not found." << std::endl;
}

void DataLibraryFileSystem::addEntries(FileSystemEntryList & entries, QMap<QString, QString> & missingModuleMessages, const Modules::DataFolder * folder, const QString & path, const QString & baseFolder)
{
	for(int i=0; i<folder->children().size(); i++)
	{
		const Modules::DataLibraryEntry * entry = folder->children()[i];

		if(!entry)
			continue;
		if(entry->debug() && !showDebugEntries())
			continue;

		if(const Modules::DataFolder * subFolder = qobject_cast<const Modules::DataFolder*>(entry))
			entries.append(createEntry(path + "/" + QString::number(i), subFolder->name(), subFolder->description(), FileSystemEntry::Folder));

		else if(const Modules::DataFile * file = qobject_cast<const Modules::DataFile*>(entry))
		{
			if(file->module().isEmpty())	addFileEntry(entries, file, baseFolder);
			else							addModuleFileEntry(entries, missingModuleMessages, file);
		}
	}
}

void DataLibraryFileSystem::addFileEntry(FileSystemEntryList & entries, const Modules::DataFile * file, const QString & baseFolder)
{
	const QString	filePath	= QDir::cleanPath(baseFolder + "/" + file->path()),
					dataFile	= file->dataFile().isEmpty() ? "" : QDir::cleanPath(baseFolder + "/" + file->dataFile()),
					name		= file->name().isEmpty() ? QFileInfo(filePath).completeBaseName() : file->name();

	if(!QFileInfo::exists(filePath))
	{
		Log::log() << "Data Library file " << filePath << " does not exist." << std::endl;
		return;
	}

	entries.append(createEntry(filePath, name, file->description(), FileSystemEntry::getEntryTypeFromPath(filePath), dataFile));
}

///A file from the Data Library of another module (as in the Books): its name and description are by default the ones given by that module
void DataLibraryFileSystem::addModuleFileEntry(FileSystemEntryList & entries, QMap<QString, QString> & missingModuleMessages, const Modules::DataFile * file)
{
	Modules::DynamicModule			* mod		= DynamicModules::dynMods() ? DynamicModules::dynMods()->dynamicModule(fq(file->module())) : nullptr;
	Modules::DataLibraryDescription	* lib		= mod && mod->hasDataLibrary() ? mod->dataLibrary(qmlContext()) : nullptr;
	Modules::DataFile				* target	= lib ? lib->findFile(file->path()) : nullptr;
	const QString					  filePath	= target ? QDir::cleanPath(lib->folder() + "/" + target->path()) : "";

	if(target && QFileInfo::exists(filePath))
	{
		const QString	dataFile	= target->dataFile().isEmpty() ? "" : QDir::cleanPath(lib->folder() + "/" + target->dataFile()),
						name		= !file->name().isEmpty()			? file->name()			: !target->name().isEmpty() ? target->name() : QFileInfo(filePath).completeBaseName(),
						description	= !file->description().isEmpty()	? file->description()	: target->description();

		entries.append(createEntry(filePath, name, description, FileSystemEntry::getEntryTypeFromPath(filePath), dataFile));
		return;
	}

	const QString	moduleTitle	= mod ? mod->titleQ() : file->module(),
					message		= !mod	? tr("This example needs the module %1, which is not installed.").arg(moduleTitle)
										: tr("This example is not found in the module %1.").arg(moduleTitle),
					name		= file->name().isEmpty() ? QFileInfo(file->path()).completeBaseName() : file->name(),
					description	= (file->description().isEmpty() ? "" : file->description() + "<br><br>") + "<i>" + message + "</i>",
					path		= _missingModulePrefix + file->module() + "/" + file->path();

	missingModuleMessages[path] = message;
	entries.append(createEntry(path, name, description, FileSystemEntry::getEntryTypeFromPath(file->path())));
}

QString DataLibraryFileSystem::missingModuleMessage(const QString & path) const
{
	return _missingModuleMessages.value(path, "");
}

///The names of the crumbs for this path: the folder that the path starts from at the root of the Data Library (a module folder, or the Books),
///then the subfolders on the way. Derived from the path itself, so that a refresh can never leave the crumbs of an older folder behind.
QStringList DataLibraryFileSystem::crumbNames(const QString & path)
{
	QStringList parts = path.split('/', Qt::SkipEmptyParts);

	if(parts.size() < 2 || parts[0] != rootelementname)
		return {};

	Location location = resolve(path);

	if(!location.folder)
		return {};

	QStringList names;

	//The names of the folders on the way, up to but not including the root of the library itself
	for(Modules::DataFolder * folder = location.folder.data(); folder; folder = folder->parentFolder())
	{
		if(qobject_cast<Modules::DataLibraryDescription*>(folder))
			break;
		names.prepend(folder->name());
	}

	//The first crumb is the folder shown at the root of the Data Library: for a module that is the folder of the module
	if(parts[1].startsWith(_modulePrefix))
	{
		Modules::DataLibraryDescription	* lib	= libraryForRootKey(parts[1]);
		Modules::DynamicModule			* mod	= lib && DynamicModules::dynMods() ? DynamicModules::dynMods()->dynamicModule(fq(parts[1].mid(_modulePrefix.size()))) : nullptr;

		if(lib && mod)
			names.prepend(lib->name().isEmpty() ? mod->titleQ() : lib->name());
	}

	return names;
}

QString DataLibraryFileSystem::exampleRoot(const QString & path)
{
	if(path.isEmpty())
		return "";

	const QString filePath = QDir::fromNativeSeparators(path);

	auto isIn = [&filePath](const QString & folder) { return !folder.isEmpty() && (filePath == folder || filePath.startsWith(folder + "/")); };

	if(isIn(AppDirs::examples()))
		return AppDirs::examples();

	if(DynamicModules::dynMods())
		for(const auto & nameModule : DynamicModules::dynMods()->modules())
			if(isIn(nameModule.second->dataLibraryFolder()))
				return nameModule.second->dataLibraryFolder();

	return "";
}
