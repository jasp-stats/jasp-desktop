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
#include "modules/datalibrary/datalibrarydescription.h"
#include "modules/datalibrary/datafile.h"

const QString	DataLibraryFileSystem::rootelementname		= "Categories",
				DataLibraryFileSystem::_builtInKey			= "b",
				DataLibraryFileSystem::_modulePrefix		= "m:",
				DataLibraryFileSystem::_missingModulePrefix	= "missingModule:";

DataLibraryFileSystem::DataLibraryFileSystem(QObject * parent, QString root) : FileSystem(parent)
{
	_rootPath = _path = root;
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
	connect(_builtIn, &Modules::DataLibraryDescription::changed, this, &DataLibraryFileSystem::libraryChanged);

	return _builtIn;
}

void DataLibraryFileSystem::refresh()
{
	emit processingEntries();

	_entries.clear();
	_missingModuleMessages.clear();

	if (_path == rootelementname)	loadRootElements();
	else							loadFilesAndFolders(_path);

	emit entriesChanged();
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

///The folders of JASP (the Books), then the folders of the modules, and then the files of JASP (the debug data sets)
void DataLibraryFileSystem::loadRootElements()
{
	if(builtIn())
		addEntries(_builtIn, _path + "/" + _builtInKey, _builtIn->folder());

	FileSystemEntryList builtInFiles;
	for(int i=_entries.size() - 1; i>=0; i--)
		if(_entries[i].entryType != FileSystemEntry::Folder)
			builtInFiles.prepend(_entries.takeAt(i));

	if(DynamicModules::dynMods())
		loadModuleFolders();

	_entries.append(builtInFiles);
}

void DataLibraryFileSystem::loadModuleFolders()
{
	for(const QString & moduleName : moduleNamesInOrder())
	{
		Modules::DynamicModule			* mod	= DynamicModules::dynMods()->dynamicModule(fq(moduleName));
		Modules::DataLibraryDescription	* lib	= mod && mod->hasDataLibrary() ? mod->dataLibrary(qmlContext()) : nullptr;

		if(!lib || lib->children().isEmpty())
			continue;

		const QString	name		= lib->name().isEmpty()			? mod->titleQ()			: lib->name(),
						description	= lib->description().isEmpty()	? mod->description()	: lib->description();

		_entries.append(createEntry(_path + "/" + _modulePrefix + moduleName, name, description, FileSystemEntry::Folder));
	}
}

///Path is "Categories/<b or m:moduleName>/<index of subfolder>/<index of subsubfolder>/..."
DataLibraryFileSystem::Location DataLibraryFileSystem::resolve(const QString & path)
{
	QStringList parts = path.split('/', Qt::SkipEmptyParts);

	if(parts.size() < 2 || parts[0] != rootelementname)
		return {};

	Modules::DataLibraryDescription * lib = nullptr;

	if(parts[1] == _builtInKey)
		lib = builtIn();
	else if(parts[1].startsWith(_modulePrefix) && DynamicModules::dynMods())
	{
		Modules::DynamicModule * mod = DynamicModules::dynMods()->dynamicModule(fq(parts[1].mid(_modulePrefix.size())));
		lib = mod ? mod->dataLibrary(qmlContext()) : nullptr;
	}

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

void DataLibraryFileSystem::loadFilesAndFolders(const QString & path)
{
	Location location = resolve(path);

	if(location.folder)
		addEntries(location.folder, path, location.baseFolder);
	else
		Log::log() << "Data Library folder " << path << " not found." << std::endl;
}

void DataLibraryFileSystem::addEntries(const Modules::DataFolder * folder, const QString & path, const QString & baseFolder)
{
	for(int i=0; i<folder->children().size(); i++)
	{
		const Modules::DataLibraryEntry * entry = folder->children()[i];

		if(!entry)
			continue;
#ifndef JASP_DEBUG
		if(entry->debug())
			continue;
#endif

		if(const Modules::DataFolder * subFolder = qobject_cast<const Modules::DataFolder*>(entry))
			_entries.append(createEntry(path + "/" + QString::number(i), subFolder->name(), subFolder->description(), FileSystemEntry::Folder));

		else if(const Modules::DataFile * file = qobject_cast<const Modules::DataFile*>(entry))
		{
			if(file->module().isEmpty())	addFileEntry(file, baseFolder);
			else							addModuleFileEntry(file);
		}
	}
}

void DataLibraryFileSystem::addFileEntry(const Modules::DataFile * file, const QString & baseFolder)
{
	const QString	filePath	= QDir::cleanPath(baseFolder + "/" + file->path()),
					dataFile	= file->dataFile().isEmpty() ? "" : QDir::cleanPath(baseFolder + "/" + file->dataFile()),
					name		= file->name().isEmpty() ? QFileInfo(filePath).completeBaseName() : file->name();

	if(!QFileInfo::exists(filePath))
	{
		Log::log() << "Data Library file " << filePath << " does not exist." << std::endl;
		return;
	}

	_entries.append(createEntry(filePath, name, file->description(), FileSystemEntry::getEntryTypeFromPath(filePath), dataFile));
}

///A file from the Data Library of another module (as in the Books): its name and description are by default the ones given by that module
void DataLibraryFileSystem::addModuleFileEntry(const Modules::DataFile * file)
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

		_entries.append(createEntry(filePath, name, description, FileSystemEntry::getEntryTypeFromPath(filePath), dataFile));
		return;
	}

	const QString	moduleTitle	= mod ? mod->titleQ() : file->module(),
					message		= !mod	? tr("This example needs the module %1, which is not installed.").arg(moduleTitle)
										: tr("This example is not found in the module %1.").arg(moduleTitle),
					name		= file->name().isEmpty() ? QFileInfo(file->path()).completeBaseName() : file->name(),
					description	= (file->description().isEmpty() ? "" : file->description() + "<br><br>") + "<i>" + message + "</i>",
					path		= _missingModulePrefix + file->module() + "/" + file->path();

	_missingModuleMessages[path] = message;
	_entries.append(createEntry(path, name, description, FileSystemEntry::getEntryTypeFromPath(file->path())));
}

QString DataLibraryFileSystem::missingModuleMessage(const QString & path) const
{
	return _missingModuleMessages.value(path, "");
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
