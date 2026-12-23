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

#include "sorteddata.h"
#include "dataset.h"
#include "column.h"
#include "log.h"

#include <QPointer>
#include <QThread>
#include <QTimer>
#include <algorithm>

SortedData::SortedData(Filter * filter)
: QAbstractProxyModel(nullptr),
  _filter(filter)
{
	Q_ASSERT(_filter);

	//Filters can be constructed on AsyncLoaderThread while already moved to the GUI thread by
	//DataSetBaseNode; match our affinity to _filter before connecting or parenting so queued
	//re-sorts run on the GUI thread and never outlive a destroyed DataSet on a worker thread.
	QThread * target = _filter->thread();
	if(thread() != target)
		moveToThread(target);
	if(QThread::currentThread() == target)
		setParent(_filter);
	else
	{
		QPointer<SortedData> self(this);
		QPointer<Filter> parent(_filter);
		QMetaObject::invokeMethod(parent, [self, parent]() { if(self && parent) self->setParent(parent); }, Qt::QueuedConnection);
	}

	//A changed sort spec moves the rows SYNCHRONOUSLY, like the old live view sort did: whoever
	//changed the sort wants the rows to move right away (and tests count the layout changes
	//without an event-loop turn in between). Data-driven re-sorts stay queued (see queueReSort);
	//the delivery path needs neither: deliveryRows() checks the stamps synchronously.
	connect(_filter, &Filter::sortChanged, this, &SortedData::refreshSort);
}

void SortedData::setSourceModel(QAbstractItemModel * sourceModel)
{
	for(QMetaObject::Connection & connection : _sourceConnections)
		if(connection)
			disconnect(connection);
	_sourceConnections.clear();

	_stampValid	= false;
	_rows		. clear();
	_rowsInverse	. clear();
	_deliveryRowsScratch . clear();
	_rowSorter	. clear();

	QAbstractProxyModel::setSourceModel(sourceModel);

	DataSet * dataSet = dataSetSource();

	if(dataSet)
	{
		_sourceConnections.push_back(connect(dataSet,	&DataSet::dataChanged,			this, &SortedData::onSourceDataChanged		));
		_sourceConnections.push_back(connect(dataSet,	&DataSet::modelReset,			this, &SortedData::onSourceStructureChanged	));
		_sourceConnections.push_back(connect(dataSet,	&DataSet::rowsInserted,			this, &SortedData::onSourceStructureChanged	));
		_sourceConnections.push_back(connect(dataSet,	&DataSet::rowsRemoved,			this, &SortedData::onSourceStructureChanged	));
		_sourceConnections.push_back(connect(dataSet,	&DataSet::columnsInserted,		this, &SortedData::onSourceStructureChanged	));
		_sourceConnections.push_back(connect(dataSet,	&DataSet::columnsRemoved,		this, &SortedData::onSourceStructureChanged	));
		_sourceConnections.push_back(connect(dataSet,	&DataSet::headerDataChanged,	this, &SortedData::headerDataChanged		));

		//These name-carried changes may not emit a dataChanged on their own: the stamps catch
		//them for the delivery path, this makes the desktop view re-sort promptly too.
		_sourceConnections.push_back(connect(dataSet,	&DataSet::labelsReordered,		this, &SortedData::queueReSort				));
		_sourceConnections.push_back(connect(dataSet,	&DataSet::columnTypeChanged,	this, &SortedData::queueReSort				));
	}

	//Whoever observes us gets a clean slate (the dataset under an existing SortedData can be swapped).
	beginResetModel();
	endResetModel();
}

DataSet * SortedData::dataSetSource() const
{
	return qobject_cast<DataSet*>(sourceModel());
}

QModelIndex SortedData::index(int row, int column, const QModelIndex & parent) const
{
	return parent.isValid() || row < 0 || column < 0 || row >= rowCount() || column >= columnCount()
			? QModelIndex()
			: createIndex(row, column);
}

QModelIndex SortedData::parent(const QModelIndex & child) const
{
	Q_UNUSED(child);
	return QModelIndex();	//flat table
}

int SortedData::rowCount(const QModelIndex & parent) const
{
	return parent.isValid() || !sourceModel() ? 0 : sourceModel()->rowCount();
}

int SortedData::columnCount(const QModelIndex & parent) const
{
	return parent.isValid() || !sourceModel() ? 0 : sourceModel()->columnCount();
}

QVariant SortedData::data(const QModelIndex & index, int role) const
{
	return sourceModel() ? sourceModel()->data(mapToSource(index), role) : QVariant();
}

bool SortedData::setData(const QModelIndex & index, const QVariant & value, int role)
{
	return sourceModel() ? sourceModel()->setData(mapToSource(index), value, role) : false;
}

Qt::ItemFlags SortedData::flags(const QModelIndex & index) const
{
	return sourceModel() ? sourceModel()->flags(mapToSource(index)) : Qt::NoItemFlags;
}

QVariant SortedData::headerData(int section, Qt::Orientation orientation, int role) const
{
	if(!sourceModel())
		return QVariant();

	//Vertical header sections are rows: they follow the sort like everything else
	if(orientation == Qt::Vertical)
		section = mapToSource(index(section, 0)).row();

	return sourceModel()->headerData(section, orientation, role);
}

QHash<int, QByteArray> SortedData::roleNames() const
{
	//QAbstractProxyModel does not forward roleNames on its own (QIdentityProxyModel does)
	return sourceModel() ? sourceModel()->roleNames() : QAbstractProxyModel::roleNames();
}

QModelIndex SortedData::mapToSource(const QModelIndex & proxyIndex) const
{
	if(!sourceModel() || !proxyIndex.isValid() || proxyIndex.model() != this)
		return QModelIndex();

	const int n = rowCount();

	if(proxyIndex.row() < 0 || proxyIndex.row() >= n)
		return QModelIndex();

	//Mapping stale or not (yet) rebuilt for the current row count (a structure change just landed
	//and the coalesced rebuild is still queued): serve the storage order, like the old view did
	//between a structure change and its queued re-sort. The stamp check is what makes "stale"
	//precise - a remove+insert burst that lands back on the old row count must not serve the old
	//permutation (it would read re-used row indices as if they still held their old content).
	if(!_stampValid || int(_rows.size()) != n)
		return sourceModel()->index(proxyIndex.row(), proxyIndex.column());

	return sourceModel()->index(_rows[proxyIndex.row()], proxyIndex.column());
}

QModelIndex SortedData::mapFromSource(const QModelIndex & sourceIndex) const
{
	if(!sourceModel() || !sourceIndex.isValid() || sourceIndex.model() != sourceModel())
		return QModelIndex();

	const int n = rowCount();

	if(sourceIndex.row() < 0 || sourceIndex.row() >= n)
		return QModelIndex();

	//Stale mapping (see mapToSource): the storage order means source row == proxy row.
	if(!_stampValid || int(_rows.size()) != n)
		return createIndex(sourceIndex.row(), sourceIndex.column());

	return createIndex(_rowsInverse[sourceIndex.row()], sourceIndex.column());
}

bool SortedData::stampsMatch() const
{
	DataSet * dataSet = dataSetSource();

	return dataSet && _stampValid && _stamp == currentStamp();
}

SortedData::Stamp SortedData::currentStamp() const
{
	Stamp		stamp;
	DataSet	*	dataSet		= dataSetSource();
	Column	*	sortColumn	= dataSet ? dataSet->column(_filter->sortColumn()) : nullptr;

	stamp.revision		= dataSet ? dataSet->nestedRevision() : -1;
	stamp.sortColumn	= _filter->sortColumn();
	stamp.ascending		= _filter->sortAscending();
	stamp.rowCount		= dataSet ? int(dataSet->rowCount()) : -1;
	stamp.type			= sortColumn ? sortColumn->type() : columnType::unknown;

	return stamp;
}

bool SortedData::ensureSorted() const
{
	if(stampsMatch())
		return false;

	intvec		rows;
	DataSet	*	dataSet		= dataSetSource();
	const bool	haveRows	= dataSet && buildRows(rows) > 0;

	if(!haveRows)
	{
		//Nothing to sort (no dataset or no rows): the mapping stays empty and the stamp invalid,
		//so every read serves the storage order - which is trivially the order of zero rows.
		const bool changed = !_rows.empty();

		_rows		. clear();
		_rowsInverse. clear();
		_stampValid	= false;

		return changed;
	}

	//A stale stamp does not have to mean a moved row: the common case is a plain cell edit, which
	//bumps a revision and queues a re-sort even when the order came out identical. Only a changed
	//permutation counts as a change (and only that may cost the inverse rebuild).
	const bool changed = rows != _rows;

	if(changed)
		adoptRows(std::move(rows));

	_stamp		= currentStamp();
	_stampValid	= true;

	return changed;
}

bool SortedData::refreshSort()
{
	//Was the mapping stale when we came in? Then the proxies above us may have built their row
	//mappings through the stale window, where mapToSource serves the storage order - they need
	//the layout signals to re-map even when the rebuild reproduces the identical permutation
	//(the queueReSort that follows every structure change lands exactly there). Only a rebuild
	//from a *valid* stamp with an unchanged permutation may stay silent: that is the plain
	//cell edit, whose scoped dataChanged already updated the one cell - emitting layout signals
	//for it would end it with a full viewport rebuild in the data view.
	const bool wasStale = !_stampValid;

	if(!wasStale && stampsMatch())
		return false;

	intvec		rows;
	DataSet	*	dataSet		= dataSetSource();
	const bool	haveRows	= dataSet && buildRows(rows) > 0;

	_stamp		= currentStamp();
	_stampValid	= haveRows;

	if(!haveRows)
	{
		if(_rows.empty() && !wasStale)
			return false;

		emit layoutAboutToBeChanged();
		_rows		. clear();
		_rowsInverse. clear();
		emit layoutChanged();
		return true;
	}

	const bool changed = rows != _rows;

	if(!changed && !wasStale)
		return false;

	//Coordinate-stable proxy: row r stays row r, only the source row behind it changes, so no
	//persistent-index remapping is needed between the two signals - observers re-resolve
	//through the (freshly swapped-in) mapping. The mapping is swapped in between the two
	//signals, like Qt expects.
	emit layoutAboutToBeChanged();
	adoptRows(std::move(rows));
	emit layoutChanged();
	return true;
}

int SortedData::buildRows(intvec & rows) const
{
	rows.clear();

	DataSet * dataSet = dataSetSource();

	if(!dataSet || dataSet->rowCount() <= 0)
	{
		_rowSorter.clear();	//no (resolvable) sort: keep the storage order
		return 0;
	}

	const int n = int(dataSet->rowCount());

	rows.resize(n);

	for(int i = 0; i < n; i++)
		rows[i] = i;

	Column * sortColumn = dataSet->column(_filter->sortColumn());

	if(sortColumn && (	sortColumn->type() == columnType::scale ||
						sortColumn->type() == columnType::currency ||
						sortColumn->type() == columnType::date ||
						sortColumn->type() == columnType::datetime ||
						sortColumn->type() == columnType::ordinal ||
						sortColumn->type() == columnType::nominal))
	{
		_rowSorter.build(sortColumn, n);

		const bool descending = !_filter->sortAscending();

		//Qt implements descending order by swapping the arguments of lessThan
		//(QSortFilterProxyModelGreaterThan): the sort must be called exactly like that, or
		//this order is not the order the live view sort used to produce.
		std::stable_sort(rows.begin(), rows.end(), [this, descending](int left, int right)
		{
			return descending ? _rowSorter.lessThan(right, left, true) : _rowSorter.lessThan(left, right, false);
		});
	}
	else
		_rowSorter.clear();	//no (resolvable) sort: keep the storage order

	return n;
}

void SortedData::adoptRows(intvec && rows) const
{
	const int n = int(rows.size());

	_rows		= std::move(rows);
	_rowsInverse. resize(n);

	for(int proxyRow = 0; proxyRow < n; proxyRow++)
		_rowsInverse[_rows[proxyRow]] = proxyRow;

	_deliveryRowsScratch . clear();
}

const intvec & SortedData::rowOrder()
{
	ensureSorted();	//synchronous on purpose, like deliveryRows: never serve a stale order

	return _rows;
}

std::vector<QPoint> SortedData::findMatches(const QString & searchText, Qt::CaseSensitivity caseSensitivity, bool wholeWords, const std::vector<int> & rawColumns)
{
	std::vector<QPoint> matches;

	if(rawColumns.empty() || searchText.isEmpty())
		return matches;

	ensureSorted();	//synchronous on purpose: _rowsInverse must be current before it maps raw -> proxy

	DataSet * dataSet = dataSetSource();

	if(!dataSet)
		return matches;

	const Columns & columns = dataSet->columns();

	for(size_t colPos = 0; colPos < rawColumns.size(); colPos++)
	{
		const int rawCol = rawColumns[colPos];

		if(rawCol < 0 || rawCol >= int(columns.size()))
			continue;

		//The per-column matching is Column's (its data, its label maps); this applies the row
		//order: a matching raw row shows up at _rowsInverse[rawRow] in the chaining model.
		for(int rawRow : columns[size_t(rawCol)]->matchingRows(searchText, caseSensitivity, wholeWords))
			matches.push_back(QPoint(int(colPos), _rowsInverse[size_t(rawRow)]));
	}

	//View order: row-major over (proxy row, column position), exactly the order a walk over the
	//chaining model's cells would visit them in.
	std::sort(matches.begin(), matches.end(), [](const QPoint & left, const QPoint & right)
	{
		return left.y() != right.y() ? left.y() < right.y() : left.x() < right.x();
	});

	return matches;
}

const intvec & SortedData::deliveryRows()
{
	ensureSorted();	//synchronous on purpose: delivery must never serve a stale order

	_deliveryRowsScratch . clear();

	for(int sourceRow : _rows)
		if(_filter->acceptsRow(size_t(sourceRow)))
			_deliveryRowsScratch.push_back(sourceRow);

	return _deliveryRowsScratch;
}

void SortedData::queueReSort()
{
	if(_reSortQueued)
		return;

	_reSortQueued = true;

	//Queued on purpose: a committed edit is delivered through dataChanged while the edit item
	//still exists on the stack; the rows must only move after that unwinds (which also coalesces
	//pastes and import bursts into one re-sort).
	QTimer::singleShot(0, this, &SortedData::processQueuedReSort);
}

void SortedData::processQueuedReSort()
{
	_reSortQueued = false;

	if(sourceModel())
		refreshSort();
}

void SortedData::onSourceDataChanged(const QModelIndex & topLeft, const QModelIndex & bottomRight, const QVector<int> & roles)
{
	const int n = rowCount();

	//Forward the change to whoever chains on us, with the same scope the source announced. The
	//affected source rows can be scattered all over our order, so map them: a full-column
	//change stays one signal, anything narrower is announced per contiguous run of affected
	//proxy rows (a single-cell edit stays a single precise signal, which the edit tests and
	//the selection code count on).
	if(n > 0 && sourceModel() && topLeft.column() >= 0 && bottomRight.column() < columnCount() && topLeft.row() >= 0 && bottomRight.row() < n)
	{
		if(topLeft.row() == 0 && bottomRight.row() == n - 1)
		{
			emit dataChanged(index(0, topLeft.column()), index(n - 1, bottomRight.column()), roles);
		}
		else
		{
			//Collect the proxy rows and merge runs on the SORTED list: an ascending sort keeps a
			//contiguous source range contiguous, but a descending one reverses it, and merging the
			//raw walk order would degenerate to one signal per row.
			std::vector<int> proxyRows;
			proxyRows.reserve(size_t(bottomRight.row() - topLeft.row() + 1));

			for(int sourceRow = topLeft.row(); sourceRow <= bottomRight.row(); sourceRow++)
			{
				const int proxyRow = mapFromSource(sourceModel()->index(sourceRow, topLeft.column())).row();

				if(proxyRow >= 0)	//outside the current mapping: nothing to announce for it
					proxyRows.push_back(proxyRow);
			}

			std::sort(proxyRows.begin(), proxyRows.end());

			int runStart = -1,
				runEnd	= -1;

			const auto flushRun = [&]()
			{
				if(runStart >= 0)
					emit dataChanged(index(runStart, topLeft.column()), index(runEnd, bottomRight.column()), roles);

				runStart = -1;
			};

			for(int proxyRow : proxyRows)
			{
				if(runStart >= 0 && proxyRow == runEnd + 1)
					runEnd = proxyRow;
				else
				{
					flushRun();
					runStart = runEnd = proxyRow;
				}
			}

			flushRun();
		}
	}

	//Did the sort column itself change? Then the rows may need to move (queued, so the change
	//is fully committed before they do).
	DataSet * dataSet = dataSetSource();

	if(dataSet && !_filter->sortColumn().empty())
	{
		const int sortColumnIndex = dataSet->getColumnIndex(_filter->sortColumn());

		if(sortColumnIndex >= 0 && topLeft.column() <= sortColumnIndex && bottomRight.column() >= sortColumnIndex)
			queueReSort();
	}
}

void SortedData::onSourceStructureChanged()
{
	//Structure changes (rows/columns added or removed, dataset reload): mark the mapping stale
	//and let the coalesced rebuild announce the new state with layoutChanged (while it is
	//stale, mapToSource/mapFromSource serve the storage order - see there).
	//
	//The reset itself is always forwarded, like the old direct chain did - views and tests count
	//on it. That is safe for import bursts too: the DataSet's reset arrives here through an
	//AutoConnection, so the slot runs on OUR thread even when the importer emitted it from a
	//worker thread (queued delivery), and beginResetModel is legal. What keeps a running import
	//(one reset per column) cheap is not this handler's cost but that it never rebuilds the
	//mapping: only a stale-mark plus ONE queued rebuild, shared by the whole burst.
	_stampValid	= false;
	_rowSorter	. clear();
	_deliveryRowsScratch . clear();

	//EXCEPT inside an import/sync batch that deferred the DataSet's own announcements: there
	//the per-event forwarded reset is exactly the storm (one reset per column, two with
	//createColumn's refresh) - the batch end emits ONE reset that supersedes the whole burst.
	//The stale-mark + queued re-sort above still run, so the delivery mapping is rebuilt once
	//for the batch like always.
	DataSet * batchedSource = dataSetSource();

	if(!(batchedSource && batchedSource->modelAnnouncementsDeferred()))
	{
		beginResetModel();
		endResetModel();
	}

	queueReSort();
}
