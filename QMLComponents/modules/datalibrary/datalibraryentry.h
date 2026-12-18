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

#ifndef DATALIBRARYENTRY_H
#define DATALIBRARYENTRY_H

#include <QQuickItem>

namespace Modules
{

class DataFolder;

/// Base of the items of a DataLibrary.qml: DataFolder and DataFile.
/// An entry registers itself with its parent DataFolder (or the DataLibrary root, which is a DataFolder too),
/// the same way DescriptionChildBase registers with Description.
class DataLibraryEntry : public QQuickItem
{
	Q_OBJECT

	Q_PROPERTY(QString	name		READ name			WRITE setName			NOTIFY nameChanged			)
	Q_PROPERTY(QString	description	READ description	WRITE setDescription	NOTIFY descriptionChanged	)
	Q_PROPERTY(bool		debug		READ debug			WRITE setDebug			NOTIFY debugChanged			) ///< Only shown in a debug build of JASP or in developer mode

public:
	explicit DataLibraryEntry(QQuickItem * parent = nullptr);
	~DataLibraryEntry();

	const QString	&	name()			const { return _name;			}
	const QString	&	description()	const { return _description;	}
	bool				debug()			const { return _debug;			}
	DataFolder	*		parentFolder()	const { return _parentFolder;	}

public slots:
	void setName(			const QString & name);
	void setDescription(	const QString & description);
	void setDebug(			bool debug);

signals:
	void nameChanged();
	void descriptionChanged();
	void debugChanged();
	void somethingChanged();

private slots:
	void registerParent(QQuickItem * parent);

private:
	friend class DataFolder;

	QString			_name,
					_description;
	bool			_debug			= false;
	DataFolder	*	_parentFolder	= nullptr;
};

}

#endif // DATALIBRARYENTRY_H
