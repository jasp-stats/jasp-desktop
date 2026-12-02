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
class DataLibraryFileSystem : public FileSystem
{
	Q_OBJECT

public:
	DataLibraryFileSystem(QObject * parent = nullptr, QString root = "");

	void					refresh() override;

	///The module that the entry with this path needs but that is not available, empty if nothing is missing
	QString					missingModuleMessage(const QString & path) const;

	///The folder of the examples (of JASP or of a module) that contains this file, empty if it is not an example
	static QString			exampleRoot(const QString & path);
	static bool				isExample(const QString & path) { return !exampleRoot(path).isEmpty(); }

	static const QString	rootelementname;

signals:
	void					libraryChanged();

private:
	struct Location
	{
		QPointer<Modules::DataFolder>	folder;
		QString							baseFolder; ///< The paths of the DataFile items are relative to it
	};

	QQmlContext						*	qmlContext()	const;
	Modules::DataLibraryDescription	*	builtIn();
	QStringList							moduleNamesInOrder() const;
	Location							resolve(const QString & path);
	void								loadRootElements();
	void								loadModuleFolders();
	void								loadFilesAndFolders(const QString & path);
	void								addEntries(const Modules::DataFolder * folder, const QString & path, const QString & baseFolder);
	void								addFileEntry(const Modules::DataFile * file, const QString & baseFolder);
	void								addModuleFileEntry(const Modules::DataFile * file);

	QPointer<Modules::DataLibraryDescription>	_builtIn;
	bool										_builtInLoadTried = false;
	QMap<QString, QString>						_missingModuleMessages;

	static const QString						_builtInKey,
												_modulePrefix,
												_missingModulePrefix;
};

#endif // FSBMDATALIBRARY_H
