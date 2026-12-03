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

#ifndef DATALIBRARYBREADCRUMBSLISTMODEL_H
#define DATALIBRARYBREADCRUMBSLISTMODEL_H

#include <QAbstractListModel>

///Just the list of names of the crumbs, derived by DataLibraryListModel from the path of the Data Library:
///it does not keep any path, so it can never hold on to the crumbs of an older folder.
class DataLibraryBreadCrumbsListModel : public QAbstractListModel
{
	Q_OBJECT

public:
	enum Roles
	{
		NameRole = Qt::UserRole
	};

	explicit DataLibraryBreadCrumbsListModel(QObject *parent = nullptr);

	int						rowCount(const QModelIndex &parent = QModelIndex()) const override;
	QVariant				data(const QModelIndex &index, int role = Qt::DisplayRole) const override;
	QHash<int, QByteArray>	roleNames() const override;

	QString					rootName() const { return tr("Categories"); }

public slots:
	void	setCrumbs(const QStringList & crumbNames);
	void	indexChanged(const int &index);

signals:
	void	crumbIndexChanged(const int &index);

private:
	QStringList _crumbNameList = { tr("Categories") };

};

#endif // DATALIBRARYBREADCRUMBSLISTMODEL_H
