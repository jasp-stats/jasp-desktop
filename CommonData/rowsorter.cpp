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

#include "rowsorter.h"
#include "column.h"
#include "log.h"

#include <cmath>
#include <algorithm>

bool RowSorter::matches(int rowCount) const
{
	return _built && _rowCount == rowCount;
}

void RowSorter::clear()
{
	_built		= false;
	_type		= columnType::unknown;
	_rowCount	= 0;

	_doubles		. clear();
	_labelIndexes	. clear();
	_labels			. clear();
}

void RowSorter::build(const Column * column, int rowCount)
{
	clear();

	if(!column || rowCount < 0)
		return;

	_type		= column->type();
	_rowCount	= rowCount;

	switch(_type)
	{
	case columnType::scale:
	case columnType::currency:
	case columnType::date:
	case columnType::datetime:
		//currency/date/datetime store canonical doubles too (amounts, days-since-1970,
		//epoch-seconds-UTC), and dataAsRDoubles runs them through the same read-converter the
		//display and R use (cross-unit markers convert, unparseable text lands as NaN) - so
		//they sort numerically on exactly the values the rest of JASP sees.
		_doubles = column->dataAsRDoubles(boolvec()); //empties come out as missingValueDouble (NaN)
		break;

	case columnType::ordinal:
	{
		_labelIndexes.resize(rowCount);

		for(int row = 0; row < rowCount; row++)
		{
			Label * label = column->labelByRow(row);
			_labelIndexes[row] = label ? column->labelIndexNonEmpty(label) : -1; //-1 = empty/unlabelled
		}
		break;
	}

	case columnType::nominal:
	{
		_labels.resize(rowCount);

		for(int row = 0; row < rowCount; row++)
		{
			//Two lookups per row on purpose: emptiness comes from getValue (which reliably yields
			//"" for any empty value, while getLabel hands back EmptyValues::displayString() for
			//empty rows when an NA-label is set - e.g. "." - which would sort as a normal string),
			//and the sort key comes from getLabel. The empty rows get the "" sentinel.
			const bool empty = column->getValue(size_t(row), false, false, false).empty();
			_labels[row] = empty ? QString() : tq(column->getLabel(size_t(row), false, true));
		}
		break;
	}

	default:
		break;
	}

	_built = true;
}

bool RowSorter::lessThan(int rowLeft, int rowRight, bool descending) const
{
	if(!_built || _type == columnType::unknown)
		return false;

	//Empty values always sort last, in ascending AND descending order. QSortFilterProxyModel implements
	//descending by swapping the arguments of lessThan, hence the descending-dependent bool math.
	auto emptyLast = [&](bool leftIsEmpty)
	{
		return leftIsEmpty == descending;
	};

	switch(_type)
	{
	case columnType::scale:
	case columnType::currency:
	case columnType::date:
	case columnType::datetime:
	{
		if(int(_doubles.size()) <= std::max(rowLeft, rowRight))
			return false;

		const double dblL = _doubles[rowLeft],
					 dblR = _doubles[rowRight];
		const bool	emptyL = std::isnan(dblL),
					emptyR = std::isnan(dblR);

		if(emptyL != emptyR)	return emptyLast(emptyL);
		if(emptyL)				return false;
		return dblL < dblR;
	}

	case columnType::ordinal:
	{
		if(int(_labelIndexes.size()) <= std::max(rowLeft, rowRight))
			return false;

		const int idxL = _labelIndexes[rowLeft],
				  idxR = _labelIndexes[rowRight];
		const bool emptyL = idxL < 0,
				   emptyR = idxR < 0;

		if(emptyL != emptyR)	return emptyLast(emptyL);
		if(emptyL)				return false;
		return idxL < idxR;
	}

	case columnType::nominal:
	{
		if(int(_labels.size()) <= std::max(rowLeft, rowRight))
			return false;

		const QString labL = _labels[rowLeft],
					  labR = _labels[rowRight];
		const bool emptyL = labL.isEmpty(),
				   emptyR = labR.isEmpty();

		if(emptyL != emptyR)	return emptyLast(emptyL);
		if(emptyL)				return false;
		return QString::localeAwareCompare(labL, labR) < 0;
	}

	default:
		return false;
	}
}
