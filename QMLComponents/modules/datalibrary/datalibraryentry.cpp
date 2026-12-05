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

#include "datalibraryentry.h"
#include "datafolder.h"

namespace Modules
{

DataLibraryEntry::DataLibraryEntry(QQuickItem * parent) : QQuickItem(parent)
{
	setVisible(false);
	connect(this, &QQuickItem::parentChanged, this, &DataLibraryEntry::registerParent);
}

DataLibraryEntry::~DataLibraryEntry()
{
	//~QQuickItem unparents this item, which would call registerParent on a half destroyed object
	disconnect(this, &QQuickItem::parentChanged, this, &DataLibraryEntry::registerParent);

	if(_parentFolder)
		_parentFolder->removeChild(this);
}

void DataLibraryEntry::setName(const QString & name)
{
	if (_name == name)
		return;

	_name = name;
	emit nameChanged();
	emit somethingChanged();
}

void DataLibraryEntry::setDescription(const QString & description)
{
	if (_description == description)
		return;

	_description = description;
	emit descriptionChanged();
	emit somethingChanged();
}

void DataLibraryEntry::setDebug(bool debug)
{
	if (_debug == debug)
		return;

	_debug = debug;
	emit debugChanged();
	emit somethingChanged();
}

void DataLibraryEntry::registerParent(QQuickItem * parent)
{
	if(_parentFolder)
		_parentFolder->removeChild(this);

	_parentFolder = qobject_cast<DataFolder *>(parent);

	if(_parentFolder)
		_parentFolder->addChild(this);
}

}
