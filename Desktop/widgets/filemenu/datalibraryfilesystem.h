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

#ifndef FSBMDATALIBRARY_H
#define FSBMDATALIBRARY_H

#include <QPointer>
#include <QTimer>
#include "filesystem.h"

class QQmlContext;

namespace Modules
{
	class DataFolder;
	class DataFile;
	class DataLibraryDescription;
}

///
/// The Data Library is built from DataLibrary.qml files:
///  - the one of JASP itself in Resources/Data Sets, with the Books (and the debug data sets),
///  - one in the inst folder of each module that has examples: each of them is shown as a folder with the title of the module.
/// A DataFile with a module (as in the Books) refers to a file of that module: if the module is not there, the entry says so.
///
/// The path of a folder is made of the indices of the folders from the root ("Categories/m:jaspAnova/2"),
/// so that it stays valid when the names of the folders get translated.
///
/// The filesystem owns the rebuilds: the DataLibrary.qml files of the modules and their translations change while the modules load,
/// which is debounced, and every rebuild is compared with the previous one. Only when something really changed a signal is emitted,
/// and then as small as possible: the view of the user is left alone when nothing changed, and it keeps its folder when only the
/// content of that folder changed.
class DataLibraryFileSystem : public FileSystem
{
	Q_OBJECT

public:
	DataLibraryFileSystem(QObject * parent = nullptr, QString root = "");

	void					refresh() override;
	void					setPath(QString path) override;

	///The module that the entry with this path needs but that is not available, empty if nothing is missing
	QString					missingModuleMessage(const QString & path) const;

	///The names of the crumbs for this path: the folder it starts from at the root of the Data Library (a module folder, or the Books), then the subfolders on the way
	QStringList				crumbNames(const QString & path);

	///The folder of the examples (of JASP or of a module) that contains this file, empty if it is not an example
	static QString			exampleRoot(const QString & path);
	static bool				isExample(const QString & path) { return !exampleRoot(path).isEmpty(); }

	///Whether the entries marked as debug are shown: in a debug build of JASP, or in developer mode
	static bool				showDebugEntries();

	static const QString	rootelementname;

private:
	struct Location
	{
		QPointer<Modules::DataFolder>	folder;
		QString							baseFolder; ///< The paths of the DataFile items are relative to it
	};

	QQmlContext						*	qmlContext()	const;
	Modules::DataLibraryDescription	*	builtIn();
	///The library of JASP itself for "b", or the one of the module for "m:<moduleName>"
	Modules::DataLibraryDescription	*	libraryForRootKey(const QString & key);
	QStringList							moduleNamesInOrder() const;
	Location							resolve(const QString & path);
	void								refreshImpl(bool navigate);
	void								buildEntries(FileSystemEntryList & entries, QMap<QString, QString> & missingModuleMessages);
	void								loadRootElements(FileSystemEntryList & entries, QMap<QString, QString> & missingModuleMessages);
	void								loadModuleFolders(FileSystemEntryList & entries);
	void								loadFilesAndFolders(FileSystemEntryList & entries, QMap<QString, QString> & missingModuleMessages, const QString & path);
	void								addEntries(FileSystemEntryList & entries, QMap<QString, QString> & missingModuleMessages, const Modules::DataFolder * folder, const QString & path, const QString & baseFolder);
	void								addFileEntry(FileSystemEntryList & entries, const Modules::DataFile * file, const QString & baseFolder);
	void								addModuleFileEntry(FileSystemEntryList & entries, QMap<QString, QString> & missingModuleMessages, const Modules::DataFile * file);

	QPointer<Modules::DataLibraryDescription>	_builtIn;
	bool										_builtInLoadTried			= false;
	QMap<QString, QString>						_missingModuleMessages;
	QTimer										_debounceTimer;
	bool										_pathChangedSinceRefresh	= false; ///< Set by setPath: the next refresh is a navigation and must reset the view

	static const QString						_builtInKey,
												_modulePrefix,
												_missingModulePrefix;

signals:
	///The whole list was replaced, for instance because the user navigated to another folder: the view should reset
	void entriesReset();
	///Only a stretch of the list changed: from row first, removedCount rows were replaced by insertedCount new ones
	void entriesReplaced(int first, int removedCount, int insertedCount);
};

#endif // FSBMDATALIBRARY_H
