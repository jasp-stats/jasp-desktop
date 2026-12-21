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

#include "datafolder.h"

namespace Modules
{

DataFolder::DataFolder(QQuickItem * parent) : DataLibraryEntry(parent) {}

DataFolder::~DataFolder()
{
	//The children may outlive this folder for a moment (they are deleted by ~QObject), they should not call it back anymore
	for(DataLibraryEntry * child : std::as_const(_children))
		if(child && child->_parentFolder == this)
			child->_parentFolder = nullptr;
}

void DataFolder::addChild(DataLibraryEntry * child)
{
	if (!child || _children.contains(child))
		return;

	_children.append(child);
	connect(child, &DataLibraryEntry::somethingChanged, this, &DataLibraryEntry::somethingChanged, Qt::UniqueConnection);
	emit somethingChanged();
}

void DataFolder::removeChild(DataLibraryEntry * child)
{
	if (_children.removeAll(child) == 0)
		return;

	disconnect(child, &DataLibraryEntry::somethingChanged, this, &DataLibraryEntry::somethingChanged);
	emit somethingChanged();
}

}
