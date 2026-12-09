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

#include "datalibrarybreadcrumbsmodel.h"

DataLibraryBreadCrumbsListModel::DataLibraryBreadCrumbsListModel(QObject *parent) : QAbstractListModel(parent)
{
}

int DataLibraryBreadCrumbsListModel::rowCount(const QModelIndex &parent) const
{
	// For list models only the root node (an invalid parent) should return the list's size. For all
	// other (valid) parents, rowCount() should return 0 so that it does not become a tree model.

	return parent.isValid() ? 0 : _crumbNameList.count();
}

QVariant DataLibraryBreadCrumbsListModel::data(const QModelIndex &index, int role) const
{
	if (!index.isValid() || index.row() < 0 || index.row() >= _crumbNameList.count())
		return QVariant();

	return role == NameRole ? _crumbNameList[index.row()] : QVariant();
}

QHash<int, QByteArray> DataLibraryBreadCrumbsListModel::roleNames() const
{
	return { { NameRole, "name" } };
}

void DataLibraryBreadCrumbsListModel::setCrumbs(const QStringList & crumbNames)
{
	if(crumbNames == _crumbNameList)
		return;

	beginResetModel();
	_crumbNameList = crumbNames;
	endResetModel();
}

void DataLibraryBreadCrumbsListModel::indexChanged(const int &index)
{
	emit crumbIndexChanged(index);
}
