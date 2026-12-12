//
// Copyright (C) 2013-2026 University of Amsterdam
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

#ifndef DATAFILE_H
#define DATAFILE_H

#include "datalibraryentry.h"

namespace Modules
{

/// A file (.jasp or a data file) in the Data Library.
///
/// Without module, path (and dataFile) are relative to the folder of the DataLibrary.qml that declares it.
/// With module set, the entry refers to a file of the DataLibrary.qml of that module: path is then the file name
/// (or the relative path) of a DataFile of that module, and an empty name or description is taken from that DataFile,
/// so that it gets the translation of the module. This is how the Books of the Data Library refer to the examples of the modules.
class DataFile : public DataLibraryEntry
{
	Q_OBJECT

	Q_PROPERTY(QString path		READ path		WRITE setPath		NOTIFY pathChanged		)
	Q_PROPERTY(QString dataFile	READ dataFile	WRITE setDataFile	NOTIFY dataFileChanged	) ///< Data file (csv, sav, ...) used by the .jasp file, should be in the same folder
	Q_PROPERTY(QString module	READ module		WRITE setModule		NOTIFY moduleChanged	)

public:
	explicit DataFile(QQuickItem * parent = nullptr);

	const QString & path()		const { return _path;		}
	const QString & dataFile()	const { return _dataFile;	}
	const QString & module()	const { return _module;		}

public slots:
	void setPath(		const QString & path);
	void setDataFile(	const QString & dataFile);
	void setModule(		const QString & module);

signals:
	void pathChanged();
	void dataFileChanged();
	void moduleChanged();

private:
	QString _path,
			_dataFile,
			_module;
};

}

#endif // DATAFILE_H
