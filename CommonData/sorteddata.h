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

#ifndef SORTEDDATA_H
#define SORTEDDATA_H

#include <QAbstractProxyModel>
#include "filter.h"
#include "rowsorter.h"

class DataSet;

///
/// The sorted row view of one Filter ("a filter is a dataset view"): a hand-rolled
/// QAbstractProxyModel that owns the row-order mapping of its dataset as the filter's sort
/// spec defines it. It sorts ALL rows - the mask plays no role here, the rows the filter
/// accepts are simply the ones downstream consumers (FilteredData, DataSetTableModel, the
/// delivery to R) pick out of this order.
///
/// Why hand-rolled instead of QSortFilterProxyModel: the mapping vector IS the product. The
/// engine reads it directly to deliver rows to R in view order, and owning it lets us cache
/// it across reads: a stale-check against cheap revision stamps decides whether the order
/// must be rebuilt, so an analysis that changes none of the data pays no re-sort at all.
/// (QSortFilterProxyModel keeps its permutation private, so the delivery path could only
/// extract it by building a throwaway proxy per read - which is exactly what this replaces.)
///
/// Invalidation is stamp-based, never signal-based: in the engine process data changes
/// arrive through sqlite (dbLoad/checkForUpdates), not through per-cell signals, so signals
/// are only ever a *timing* hint here (they make the desktop view re-sort promptly), while
/// the stamps are what guarantees correctness of everything read from the mapping.
///
/// The comparator is RowSorter - the one per-column-type row comparison the (former) live
/// view sort and the delivery both went through - so this order is byte-for-byte the order
/// the data view shows and the order R used to get through the throwaway-proxy path.
///
/// Structure changes (imports, dataset reloads) are handled *lightly* on purpose: they mark the
/// mapping stale and queue ONE coalesced rebuild - never a rebuild per event, which is what made
/// a running import (one structure event per column) live-lock against the importer's
/// worker-thread refreshes. The reset itself IS forwarded per event (it arrives queued on our
/// thread, so that is safe); the cheap per-event work is the point. While the mapping is stale,
/// mapToSource/mapFromSource fall back to the storage order, exactly like the old view fell back
/// to storage order between a structure change and its queued re-sort.
class SortedData : public QAbstractProxyModel
{
	Q_OBJECT

public:
	explicit				SortedData(Filter * filter);

	//QAbstractItemModel/QAbstractProxyModel surface (hand-rolled: nothing is forwarded for us)
	QModelIndex				index(			int row, int column, const QModelIndex & parent = QModelIndex())				const	override;
	QModelIndex				parent(			const QModelIndex & child)														const	override;
	int						rowCount(		const QModelIndex & parent = QModelIndex())										const	override;
	int						columnCount(	const QModelIndex & parent = QModelIndex())										const	override;
	QVariant				data(			const QModelIndex & index, int role = Qt::DisplayRole)							const	override;
	bool					setData(		const QModelIndex & index, const QVariant & value, int role = Qt::EditRole)				override;
	Qt::ItemFlags			flags(			const QModelIndex & index)														const	override;
	QVariant				headerData(		int section, Qt::Orientation orientation, int role = Qt::DisplayRole)			const	override;
	QHash<int, QByteArray>	roleNames()																						const	override;
	QModelIndex				mapToSource(	const QModelIndex & proxyIndex)													const	override;
	QModelIndex				mapFromSource(	const QModelIndex & sourceIndex)												const	override;
	void					setSourceModel(	QAbstractItemModel * sourceModel)														override;

			DataSet		*	dataSetSource()		const;	///< the DataSet this sorts (source of source), nullptr if not set
			Filter		*	filter()			const	{ return _filter;							}

	///< The raw row indices of the dataset this filter accepts (its mask), in the order this
	/// sort defines them - what the data view shows is what R gets delivered. Runs a
	/// *synchronous* stamp check first: delivery must never serve a stale order, even when no
	/// signal got around to scheduling the desktop's re-sort yet. The reference is only valid
	/// until the next deliveryRows() call (it is refilled from scratch each time); copy it if
	/// it must outlive that.
	const intvec	&		deliveryRows();

	///< The raw row per proxy row, over ALL rows in view order (the mask plays no role here;
	/// consumers pick the rows they show out of this order). Identity when the filter carries no
	/// (resolvable) sort. The reference is valid until the next REBUILD (a stale stamp does not
	/// change the content, only a rebuild does), so a synchronous walk that does not touch the
	/// model can hold it across its whole iteration - the find does exactly that.
	const intvec	&		rowOrder();

	///< All matches of the search over the given raw columns, as QPoints (x = position in
	/// rawColumns, y = my proxy row) in VIEW order - the order the model that chains on me
	/// shows, mask and sort included. The rows are my own proxy rows; the caller owns the
	/// column choice (it knows its column filter). Synchronous stamp check first, like
	/// deliveryRows. The per-column matching itself is Column::matchingRows; this applies the
	/// row order the data view shows to it.
	std::vector<QPoint>		findMatches(const QString & searchText, Qt::CaseSensitivity caseSensitivity, bool wholeWords, const std::vector<int> & rawColumns);

	///< Synchronous stamp check + rebuild. Emits layoutAboutToBeChanged/layoutChanged when the
	/// order changed, or when the rebuild started from a stale stamp (observers may have built
	/// their mappings through the stale window, where mapToSource serves the storage order, so
	/// they must re-map even for an identical permutation). Returns whether it did. This is the
	/// view-facing path (the desktop model calls it after the filter's sort spec changed); the
	/// delivery path uses deliveryRows().
			bool			refreshSort();

private:
	///< What the mapping was built from: one struct instead of seven loose fields, so the
	/// invalidation story is a single comparison. All mutation happens on the owning thread.
	struct Stamp
	{
		int					revision	= -1;
		std::string			sortColumn;
		bool				ascending	= true;
		int					rowCount	= -1;
		columnType			type		= columnType::unknown;

		bool operator==(const Stamp & other) const
		{
			return	revision	== other.revision
				&&	sortColumn	== other.sortColumn
				&&	ascending	== other.ascending
				&&	rowCount	== other.rowCount
				&&	type		== other.type;
		}
		bool operator!=(const Stamp & other) const { return !(*this == other); }
	};

	///< Stamps vs current state: whether the cached mapping may still be served. The stamp is
	/// the dataset's nestedRevision (dataset + columns + labels + filters revisions: covers
	/// data edits, label reorders, type changes, mask updates and the sort spec itself),
	/// narrowed by the spec, the row count and the sort column's type.
			bool			stampsMatch()	const;

	///< Synchronous stamp check + rebuild, *without* any signal emission. Returns whether the
	/// order changed (a stale stamp whose rebuild reproduces the identical permutation changes
	/// nothing and answers false). Used by the delivery path (inside a read, where emitting
	/// layout signals would be re-entrant nonsense).
			bool			ensureSorted()	const;

			int				buildRows(intvec & rows)	const;	///< Build the row order the current sort spec defines into `rows` (also (re)builds _rowSorter); returns the row count, 0 when there is nothing to sort
			void			adoptRows(intvec && rows)	const;	///< Swap a freshly built row order in: (re)builds _rowsInverse and drops the delivery scratch
			Stamp			currentStamp()				const;	///< What the dataset + the filter's sort spec say right now
			void			queueReSort();			///< Queued re-sort for the view: a data change must not move rows mid-delivery
			void			processQueuedReSort();
			void			onSourceDataChanged(const QModelIndex & topLeft, const QModelIndex & bottomRight, const QVector<int> & roles);
			void			onSourceStructureChanged();	///< resets/inserts/removals: mark stale + one coalesced rebuild, nothing heavy

private:
	Filter				*	_filter;

	//The product: proxy row -> source row, over ALL rows (the mask is applied downstream by
	//the consumers). Identity when the filter carries no (resolvable) sort. _rowsInverse is
	//its inverse (source row -> proxy row) for mapFromSource. While the size does not match
	//the dataset's row count the mapping is stale and the storage order is served instead.
	mutable intvec			_rows;
	mutable intvec			_rowsInverse;
	mutable intvec			_deliveryRowsScratch;

	//Per-sort comparison keys, rebuilt with the mapping. The per-type comparison itself lives
	//in RowSorter so this order is exactly the one the data view shows.
	mutable RowSorter		_rowSorter;

	//The stamp: what the mapping was built from.
	mutable Stamp			_stamp;
	mutable bool			_stampValid		= false;

	bool					_reSortQueued	= false;
	std::vector<QMetaObject::Connection>	_sourceConnections;
};

#endif // SORTEDDATA_H
