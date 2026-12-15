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

#ifndef ROWSORTER_H
#define ROWSORTER_H

#include "columntype.h"
#include "utils.h"
#include "qutils.h"

class Column;

///
/// The one per-column-type row comparison that both the live view sort (DataSetTableModel::lessThan)
/// and the sorted delivery to R must go through, so a filter's sort shows and delivers exactly the
/// same order.
///
/// scale	: numerically on the double values (empties come out of dataAsRDoubles as NaN)
/// ordinal	: on the label index (the user-ordered level list), not alphabetically
/// nominal	: locale-aware on the label string
/// currency/date/datetime : numerically like scale - they store canonical doubles (amounts,
///             days-since-1970, epoch-seconds-UTC) and dataAsRDoubles applies the same
///             read-conversion the display and R use
///
/// Empty values always sort LAST, in ascending AND descending order. QSortFilterProxyModel implements
/// descending by swapping the arguments of lessThan (QSortFilterProxyModelGreaterThan), so a caller
/// just passes on the row indices it was handed together with whether the sort is descending.
class RowSorter
{
public:
			bool		matches(int rowCount)					const;	///< Keys were built for this many rows (and for some column at all)
			void		build(const Column * column, int rowCount);		///< (Re)build the per-row sort keys; empties get their sentinel (NaN / -1 / "")
			void		clear();

			///< Whether rowLeft sorts strictly before rowRight in the final order. For an unbuilt
			///< sorter, an unknown column type or out-of-range rows this answers false - which is
			///< exactly what the QSortFilterProxyModel::lessThan fallback answered for the only rows
			///< that can ever reach it: the filter-accepted ones, whose filter-role values compare
			///< equal (both true, or both invalid when the filter vector is empty).
			bool		lessThan(int rowLeft, int rowRight, bool descending)	const;

private:
	columnType			_type			= columnType::unknown;
	bool				_built			= false;
	int					_rowCount		= 0;

	//Per-row keys, only the one for the column's type is filled (empties are the sentinels:
	//NaN for scale, -1 for ordinal, "" for nominal).
	doublevec			_doubles;
	intvec				_labelIndexes;
	qstringvec			_labels;
};

#endif // ROWSORTER_H
