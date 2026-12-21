//
// Copyright (C) 2013-2018 University of Amsterdam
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

#include "filtereddata.h"
#include "dataset.h"
#include "sorteddata.h"
#include <QPointer>
#include <QThread>

FilteredData::FilteredData(QObject * parent, Filter * filter)
: QSortFilterProxyModel(nullptr),
  _filter(filter)
{
	if(parent)
	{
		QThread * target = parent->thread();
		if(thread() != target)
			moveToThread(target);
		if(QThread::currentThread() == target)
			setParent(parent);
		else
		{
			QPointer<FilteredData> self(this);
			QPointer<QObject> targetParent(parent);
			QMetaObject::invokeMethod(targetParent, [self, targetParent]() { if(self && targetParent) self->setParent(targetParent); }, Qt::QueuedConnection);
		}
	}

	//The mask is materialized together with the resets that carry it (engine dbLoad -> refresh,
	//filter swaps), so a dynamic re-filter on every forwarded data change only burns cycles on
	//big datasets (and Amplifies import storms for no gain). filterAcceptsRow is fully overridden
	//below, so no filter role/key needs setting either.
	setDynamicSortFilter(false);
}

Filter * FilteredData::governingFilter() const
{
	return _filter;
}

bool FilteredData::filterAcceptsRow(int source_row, const QModelIndex & source_parent)	const
{
	Q_UNUSED(source_parent);

	//showInactive bypasses the row filter entirely (the desktop data view shows inactive rows
	//greyed out). An empty mask (not computed yet) accepts everything, like before.
	if(_showInactive)
		return true;

	Filter * filter = governingFilter();

	if(!filter)
		return true;

	//source_row is a row of OUR SOURCE - the SortedData, whose rows are a permutation of the
	//dataset's - but the filter mask is indexed by RAW dataset rows. Translate first, or the
	//mask selects sorted *positions* instead of rows and the wrong rows get dropped.
	SortedData * sorted = qobject_cast<SortedData*>(sourceModel());

	const int rawRow = sorted && sorted->dataSetSource()
					? sorted->mapToSource(sorted->index(source_row, 0)).row()
					: source_row;

	return filter->acceptsRow(size_t(rawRow));
}
