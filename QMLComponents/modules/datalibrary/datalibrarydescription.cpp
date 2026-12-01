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

#include "datalibrarydescription.h"
#include "datafile.h"
#include <QFileInfo>
#include <QDir>
#include <functional>

namespace Modules
{

DataLibraryDescription::DataLibraryDescription(QQuickItem * parent) : DataFolder(parent)
{
	_changedTimer.setSingleShot(true);
	_changedTimer.setInterval(100);

	connect(&_changedTimer,	&QTimer::timeout,					this,			&DataLibraryDescription::changed);
	connect(this,			&DataLibraryEntry::somethingChanged,	this,			[this]() { if(_complete) _changedTimer.start(); });
}

void DataLibraryDescription::componentComplete()
{
	DataFolder::componentComplete();
	_complete = true; //Only the changes after loading are interesting, like a retranslation
}

DataFile * DataLibraryDescription::findFile(const QString & path) const
{
	const QString fileName = QFileInfo(path).fileName();
	DataFile	* byName	= nullptr;

	std::function<DataFile*(const DataFolder *)> search = [&](const DataFolder * folder) -> DataFile *
	{
		for(DataLibraryEntry * entry : folder->children())
		{
			if(DataFile * file = qobject_cast<DataFile*>(entry))
			{
				if(!file->module().isEmpty())
					continue;

				if(QDir::cleanPath(file->path()) == QDir::cleanPath(path))
					return file;

				if(!byName && QFileInfo(file->path()).fileName() == fileName)
					byName = file;
			}
			else if(DataFolder * subFolder = qobject_cast<DataFolder*>(entry))
				if(DataFile * found = search(subFolder))
					return found;
		}
		return nullptr;
	};

	DataFile * found = search(this);
	return found ? found : byName;
}

}
