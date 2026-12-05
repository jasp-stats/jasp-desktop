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

#ifndef DATALIBRARYDESCRIPTION_H
#define DATALIBRARYDESCRIPTION_H

#include <QTimer>
#include "datafolder.h"

namespace Modules
{

class DataFile;

/// Root item of a DataLibrary.qml, registered in QML as DataLibrary.
/// A module has one in its inst folder to describe its examples, JASP itself has one in Resources/Data Sets (with the Books).
/// It is a folder: its name and description are used for the folder of the module (by default the title and description of the module).
/// Its folder is the folder of the DataLibrary.qml file, the paths of its DataFile items are relative to it.
class DataLibraryDescription : public DataFolder
{
	Q_OBJECT

public:
	explicit DataLibraryDescription(QQuickItem * parent = nullptr);

	const QString	&	folder()						const	{ return _folder;		}
	void				setFolder(const QString & folder)		{ _folder = folder;		}

	///Finds the DataFile with this path (relative to the folder) or with just this file name
	DataFile		*	findFile(const QString & path)	const;

	void componentComplete() override;

signals:
	void changed(); ///< Something in the library changed (after a translation for instance), debounced

private:
	QString		_folder;
	QTimer		_changedTimer;
	bool		_complete		= false;
};

}

#endif // DATALIBRARYDESCRIPTION_H
