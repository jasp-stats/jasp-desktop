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

#include "datasettablemodel.h"
#include "qutils.h"
#include "log.h"
#include "dataenums.h"
#include "variableinfo.h"
#include "filter.h"
#include "undostack.h"
#include <QTimer>

DataSetTableModel::DataSetTableModel(QObject * parent, bool showInactive) 
: QSortFilterProxyModel(parent), 
  _showInactive(showInactive)
{
	connect(this, &DataSetTableModel::sourceModelChanged, this, &DataSetTableModel::onSourceModelChanged);
	
	setFilterRole(int(dataPkgRoles::filter));

	//We own the re-sort timing completely (queueReSort after committed edits etc.): with Qt's dynamic
	//sorting the proxy would re-sort on its own through the private path - bypassing our sort() override
	//and its cache invalidation - and its early-return in sort() would swallow our explicit re-sorts.
	setDynamicSortFilter(false);

	//Row-sort upkeep: any data change invalidates the per-sort caches, and if the sort column itself
	//changed the rows are re-sorted (queued, so a committed edit is fully written before the rows move).
	connect(this, &QAbstractItemModel::dataChanged,			this, &DataSetTableModel::onDataChangedForSort);
	connect(this, &QAbstractItemModel::columnsInserted,		this, &DataSetTableModel::onModelStructureChanged);
	connect(this, &QAbstractItemModel::columnsRemoved,		this, &DataSetTableModel::onModelStructureChanged);
	connect(this, &QAbstractItemModel::modelReset,			this, &DataSetTableModel::onModelStructureChanged);
	connect(this, &QAbstractItemModel::rowsInserted,		this, [this](){ _sortCacheColumn = -1; });
	connect(this, &QAbstractItemModel::rowsRemoved,			this, [this](){ _sortCacheColumn = -1; });
}

void DataSetTableModel::onSourceModelChanged()
{
	for(QMetaObject::Connection & connection : _connections)
		if(connection)
			disconnect(connection);
	_connections.clear();
	
	DataSet * dataSet = dataSetSourceModel();
	
	//A source swap must not leak the previous dataset's active filter (its sort spec and mask would
	//follow along), and the comparison keys belong to the old dataset regardless.
	if(_activeFilter && (!dataSet || _activeFilter->data() != dataSet))
		_activeFilter = nullptr;
	_sortCacheColumn = -1;

	if(!dataSet)
	{
		_connectActiveFilter();	//no source: nothing left to follow, drops a stale sortChanged connection too
		return;
	}

	_connections.push_back(connect(dataSet,	&DataSet::columnsLabelFilteredCountChanged,	this, &DataSetTableModel::columnsLabelFilteredCountChanged	, Qt::UniqueConnection));
	_connections.push_back(connect(dataSet,	&DataSet::labelChanged,						this, &DataSetTableModel::labelChanged						, Qt::UniqueConnection));
	_connections.push_back(connect(dataSet,	&DataSet::labelsReordered,					this, &DataSetTableModel::labelsReordered					, Qt::UniqueConnection));
	_connections.push_back(connect(dataSet,	&DataSet::columnTypeChanged,				this, &DataSetTableModel::columnTypeChanged					, Qt::UniqueConnection));
	
	_connections.push_back(connect(dataSet,	&DataSet::shownFilterChanged,			this, &DataSetTableModel::invalidateFilter			));

	//Switching the shown filter switches the row sort with it ("a filter is a dataset view"), unless
	//an explicit active filter overrides the shown one.
	_connections.push_back(connect(dataSet,	&DataSet::shownFilterChanged,			this, &DataSetTableModel::onShownFilterChanged		));
	_connections.push_back(connect(dataSet,	&DataSet::filterRemoved,				this, [this](Filter *){ _connectActiveFilter(); emit rowSortChanged(); applyRowSort(); }	));

	//The sort column is tracked by name, so these name-carried signals are enough to keep the sort current
	//(no UniqueConnection: that is member-function-only, and _connections is disconnected on source swaps anyway)
	_connections.push_back(connect(dataSet,	&DataSet::labelsReordered,				this, [this](QString columnName){ if(columnName == rowSortColumnName()) queueReSort(); }	));
	_connections.push_back(connect(dataSet,	&DataSet::columnTypeChanged,			this, [this](QString columnName){ if(columnName == rowSortColumnName()) queueReSort(); }	));

	_connectActiveFilter();
}

void DataSetTableModel::setActiveFilter(Filter * filter)
{
	//The active filter must belong to the source dataset: its mask is indexed by this model's rows.
	if(filter && filter->data() != dataSetSourceModel())
		return;

	if(_activeFilter == filter)
		return;

	_activeFilter = filter;

	_connectActiveFilter();

	//both the shown rows and their order can change with the active filter
	invalidate();
	beginResetModel();
	endResetModel();

	emit rowSortChanged();
	applyRowSort();
}

Filter * DataSetTableModel::activeFilter() const
{
	return _activeFilter ? _activeFilter.data() : (dataSetSourceModel() ? dataSetSourceModel()->shownFilter() : nullptr);
}

void DataSetTableModel::_connectActiveFilter()
{
	if(_activeFilterSortConnection)
		disconnect(_activeFilterSortConnection);

	Filter * filter = activeFilter();

	_activeFilterSortConnection = filter ? connect(filter, &Filter::sortChanged, this, &DataSetTableModel::onActiveFilterSortChanged) : QMetaObject::Connection();
}

void DataSetTableModel::onActiveFilterSortChanged()
{
	//synchronous on purpose: whoever changed the sort wants the rows to move right away (the
	//delivery path to R counts on this to extract the final order right after applying it)
	emit rowSortChanged();
	applyRowSort();
}

void DataSetTableModel::onShownFilterChanged()
{
	if(_activeFilter)	//an explicitly set active filter overrides whatever filter is shown
		return;

	_connectActiveFilter();
	emit rowSortChanged();
	applyRowSort();
}

intvec DataSetTableModel::sortedDeliveryRows(DataSet * dataSet, Filter * filter)
{
	if(!dataSet || !filter || filter->data() != dataSet || filter->sortColumn().empty())
		return {};

	//The exact proxy configuration the data view uses, reoriented per filter: showInactive == false
	//(the ctor default true bypasses the row filter entirely), the filter set as active and its sort
	//applied synchronously - so the mapping below IS the delivery order, identical to the view's.
	DataSetTableModel delivery(nullptr, false);
	delivery.setSourceModel(dataSet);
	delivery.setActiveFilter(filter);

	intvec order;
	order.reserve(delivery.rowCount());

	for(int row = 0; row < delivery.rowCount(); row++)
		order.push_back(delivery.mapToSource(delivery.index(row, 0)).row());

	return order;
}


void DataSetTableModel::setShowInactive(bool showInactive)
{
	if (_showInactive == showInactive)
		return;

	
	_showInactive = showInactive;
	emit showInactiveChanged(_showInactive);
	invalidate();
	beginResetModel();
	endResetModel();
}

void DataSetTableModel::handleDataSetChange(DataSet * dataSet)
{
	setSourceModel(dataSet);
	invalidate();
	beginResetModel();
	endResetModel();

	//the new dataset's (shown) filter may carry its own sort: follow it (onSourceModelChanged already
	//dropped any active filter that belonged to the previous dataset)
	_connectActiveFilter();
	emit rowSortChanged();
	applyRowSort();
}

bool DataSetTableModel::filterAcceptsRow(int source_row, const QModelIndex & source_parent)	const
{
	if(_showInactive || !dataSetSourceModel())
		return true;
	
	Filter * f = activeFilter();
	
	return !f || f->filtered().size() <= source_row || f->filtered()[source_row];
}

bool DataSetTableModel::filterAcceptsColumn(int source_column, const QModelIndex &source_parent) const
{
	if(!dataSetSourceModel())
		return false;
	
	Column *	column	= dataSetSourceModel()->column(source_column);
	QString		name	= column ? column->nameQ() : "";
	bool		pass	= _columnFilter == "" || name.contains(_columnFilter);
	
	columnType colType	= column ? column->type() : columnType::unknown;
	
	switch(colType)
	{
	case columnType::scale:
	case columnType::ordinal:
	case columnType::nominal:
		if(!_colTypesShown[colType == columnType::scale ? 0 : colType == columnType::ordinal ? 1 : 2])
			pass = false;
		break;
	
	default:
		break;
	}

	return pass;
}

QString DataSetTableModel::columnName(int column) const
{
  return data(index(0, column), int(dataPkgRoles::name)).toString();
}

void DataSetTableModel::setColumnName(int col, QString name)
{
	setData(index(0, col), name, int(dataPkgRoles::name));
}

bool DataSetTableModel::columnUsedInEasyFilter(int column) const
{
  return data(index(0, column), int(dataPkgRoles::inEasyFilter)).toBool();
}

void DataSetTableModel::pasteSpreadsheet(size_t row, size_t col, const std::vector<std::vector<QString> > & values, const std::vector<std::vector<QString>> & labels, const std::vector<int> & colTypes, const QStringList & colNames, const std::vector<boolvec> & selected)
{
	QModelIndex idx = mapToSource(index(row, col));
	dataSetSourceModel()->pasteSpreadsheet(idx.row() == -1 ? row : idx.row(), idx.column() == -1 ? col : idx.column(), values, labels, colTypes, colNames, selected);
}

QString DataSetTableModel::insertColumnSpecial(int column, const QMap<QString, QVariant>& props)
{
	if(column >= columnCount())
		return dataSetSourceModel()->insertColumnSpecial(sourceModel()->columnCount(), props);

	int sourceColumn = column > columnCount() ? columnCount() : column;
	sourceColumn = mapToSource(index(0, sourceColumn)).column();

	return dataSetSourceModel()->insertColumnSpecial(sourceColumn == -1 ? sourceModel()->columnCount() : sourceColumn, props);
}

QString DataSetTableModel::columnFilter() const
{
	return _columnFilter;
}

void DataSetTableModel::setColumnFilter(const QString &newColumnFilter)
{
	if (_columnFilter == newColumnFilter)
		return;

	beginFilterChange();
	_columnFilter = newColumnFilter;
	emit columnFilterChanged(_columnFilter);
	endFilterChange(QSortFilterProxyModel::Direction::Columns);
	beginResetModel();
	endResetModel();

	queueReSort(); //the column set changed, so the sort column must be re-resolved (it may have gone dormant or come back)
}


QStringList DataSetTableModel::currentTypeIcons() const
{
	const auto _columnType = [](int i){ return i == 0 ? columnType::scale : i == 1 ? columnType::ordinal : columnType::nominal; };
	QStringList list;
	for(int i=0; i<_colTypesShown.size(); i++)
		list.push_back(getIconFilename(_columnType(i), _colTypesShown[i] ? varIconType::DefaultIconType : varIconType::InactiveIconType));
	return list;
}

void DataSetTableModel::toggleColType(int i, bool doubleClick)
{
	beginFilterChange();
	
	if(!doubleClick)
	{
		if(i>=0 && i<_colTypesShown.size())
			_colTypesShown[i] = !_colTypesShown[i];
	}
	else
		for(int c=0; c<_colTypesShown.size(); c++)
			_colTypesShown[c] = c==i;
	
	emit currentTypeIconsChanged();
	
	endFilterChange(QSortFilterProxyModel::Direction::Columns);
	beginResetModel();
	endResetModel();
}

void DataSetTableModel::sortColumn(int viewColumn, bool ascending)
{
	const QString name = viewColumn >= 0 && viewColumn < columnCount() && rowCount() > 0
						? columnName(viewColumn)
						: QString();

	if(name.isEmpty())
		return;

	_writeRowSort(name, ascending);
}

void DataSetTableModel::clearRowSort()
{
	if(rowSortColumnName().isEmpty())
		return;

	_writeRowSort(QString(), true); //back to the natural (row storage) order
}

void DataSetTableModel::_writeRowSort(const QString & name, bool ascending)
{
	Filter * filter = activeFilter();

	if(!filter)
		return;	//no filter to carry the view state: no sort at all

	UndoStack * stack = filter->data() && filter->data()->undoStack() ? filter->data()->undoStack() : UndoStack::singleton();

	if(stack)
		stack->pushCommand(new SetFilterSortCommand(filter, name, ascending));	//its redo applies the new spec
	else
		filter->setSortQ(name, ascending);	//no undo stack around (the engine process): apply directly

	applyRowSort();	//also revives a dormant sort when the spec did not change at all
}

QString DataSetTableModel::rowSortColumnName() const
{
	Filter * filter = activeFilter();

	return filter ? filter->sortColumnNameQ() : QString();
}

bool DataSetTableModel::rowSortAscending() const
{
	Filter * filter = activeFilter();

	return filter ? filter->sortAscending() : true;
}

int DataSetTableModel::rowSortStateForColumn(int viewColumn) const
{
	const QString name = rowSortColumnName();

	if(name.isEmpty() || viewColumn < 0 || viewColumn >= columnCount() || rowCount() == 0)
		return 0;

	return columnName(viewColumn) == name ? (rowSortAscending() ? 1 : 2) : 0;
}

int DataSetTableModel::rowSortProxyColumn() const
{
	const QString name = rowSortColumnName();

	if(name.isEmpty() || !sourceModel())
		return -1;

	for(int col = 0; col < columnCount(); col++)
		if(columnName(col) == name)
			return col;

	return -1; //hidden by the columnfilter or gone entirely: the sort goes dormant
}

void DataSetTableModel::applyRowSort()
{
	sort(rowSortProxyColumn(), rowSortAscending() ? Qt::AscendingOrder : Qt::DescendingOrder);
}

void DataSetTableModel::queueReSort()
{
	if(rowSortColumnName().isEmpty() || _rowSortQueued)
		return;

	_rowSortQueued = true;

	//Queued on purpose: a committed edit is delivered through dataChanged *while* the edit item still
	//exists on the stack; the rows must only move after that unwinds (which also coalesces pastes).
	QTimer::singleShot(0, this, [this]()
	{
		_rowSortQueued = false;

		if(!sourceModel())
			return;

		applyRowSort(); //also clears the sort (sort(-1)) while the sort column is dormant
	});
}

void DataSetTableModel::onDataChangedForSort(const QModelIndex & topLeft, const QModelIndex & bottomRight, const QVector<int> & roles)
{
	_sortCacheColumn = -1; //any data change invalidates the per-sort caches

	if(rowSortColumnName().isEmpty() || _rowSortQueued)
		return;

	const int sortColumn = rowSortProxyColumn();

	if(sortColumn >= 0 && topLeft.column() <= sortColumn && bottomRight.column() >= sortColumn)
		queueReSort();
}

void DataSetTableModel::onModelStructureChanged()
{
	_sortCacheColumn = -1;
	queueReSort();
}

void DataSetTableModel::sort(int column, Qt::SortOrder order)
{
	_sortCacheColumn = -1; //fresh comparison caches for every sort run
	QSortFilterProxyModel::sort(column, order);
}

void DataSetTableModel::buildSortCaches(int sourceColumn) const
{
	DataSet * ds = dataSetSourceModel();
	if(!ds || sourceColumn < 0 || sourceColumn >= ds->columnCount())
		return;

	Column * column = ds->column(sourceColumn);
	if(!column)
		return;

	if(_sortCacheColumn == sourceColumn && _rowSorter.matches(int(ds->rowCount())))
		return; //caches still match this column and the current row count

	_sortCacheColumn	= sourceColumn;
	_rowSorter			. build(column, int(ds->rowCount()));
}

bool DataSetTableModel::lessThan(const QModelIndex &source_left, const QModelIndex &source_right) const
{
	DataSet * ds = dataSetSourceModel();

	if(!ds || source_left.column() != source_right.column() || source_left.column() < 0 || source_left.column() >= ds->columnCount())
		return QSortFilterProxyModel::lessThan(source_left, source_right);

	Column * column = ds->column(source_left.column());
	if(!column)
		return QSortFilterProxyModel::lessThan(source_left, source_right);

	buildSortCaches(source_left.column());

	//Empty values always sort last, in ascending AND descending order - the sorting math (and the
	//QSortFilterProxyModelGreaterThan argument-swapping it anticipates) lives in RowSorter.
	return _rowSorter.lessThan(source_left.row(), source_right.row(), sortOrder() == Qt::DescendingOrder);
}
