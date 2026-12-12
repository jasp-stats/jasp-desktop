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

#ifndef FILTEREDDATA_H
#define FILTEREDDATA_H

#include <QSortFilterProxyModel>
#include "filter.h"

class SortedData;

///
/// The masked row view of one Filter: shows only the rows the filter accepts (its mask), in
/// the order the filter's SortedData defines (sorted, when the filter carries a sort). Chained
/// on the filter's SortedData: DataSet -> SortedData -> FilteredData.
///
/// The row-filter is THE dedup point of the two mask consumers: DataSetTableModel inherits
/// this class and flips showInactive to true (the desktop data view shows inactive rows
/// greyed out), while this per-filter instance always obeys the mask (showInactive == false).
///
/// With a sort active the rows come out sorted - different from the old unsorted var-info
/// order, but consistent with "a filter is a dataset view": what the data view shows is what
/// every consumer of this filter's view sees.
class FilteredData : public QSortFilterProxyModel
{
	Q_OBJECT

public:
	explicit				FilteredData(QObject * parent, Filter * filter);
	bool					filterAcceptsRow(	int source_row,		const QModelIndex & source_parent)	const override;

			void			setShowInactive(	bool showInactive)			{ _showInactive = showInactive; }
			bool			showInactive()		const						{ return _showInactive;			}

protected:
	///< Which filter's mask selects the rows here. The per-filter instance always serves its
	/// own filter; DataSetTableModel overrides this to serve the filter it currently follows.
	virtual	Filter	*		governingFilter()	const;

private:
	Filter				*	_filter			= nullptr;
	bool					_showInactive	= false;
};

#endif // FILTEREDDATA_H
