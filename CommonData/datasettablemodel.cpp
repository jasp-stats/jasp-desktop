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
#include "sorteddata.h"
#include "qutils.h"
#include "dataenums.h"
#include "variableinfo.h"
#include "filter.h"
#include "undostack.h"

#include <QTimer>

DataSetTableModel::DataSetTableModel(QObject * parent, bool showInactive)
: FilteredData(parent, nullptr)
{
	FilteredData::setShowInactive(showInactive);

	connect(this, &DataSetTableModel::sourceModelChanged, this, &DataSetTableModel::onSourceModelChanged);

	//We own the filter timing completely: with Qt's dynamic sorting/filtering the proxy would
	//re-filter on its own through the private path on every data change - on a big dataset
	//that means re-evaluating the whole mask per cell edit for no reason. The mask only
	//re-applies on explicit invalidate() (source swaps, showInactive, column filter), and the
	//row order comes from SortedData's layoutChanged.
	setDynamicSortFilter(false);
}

Filter * DataSetTableModel::governingFilter() const
{
	//The filter whose view (mask + sort) this model serves: the owner of the SortedData we
	//chain on - its mask (via FilteredData::filterAcceptsRow) and its sort spec are what this
	//view shows. One name for the one concept: this is also the FilteredData interface override.
	SortedData * sorted = qobject_cast<SortedData*>(sourceModel());

	return sorted ? sorted->filter() : nullptr;
}

std::vector<QPoint> DataSetTableModel::findMatches(const QString & searchText, Qt::CaseSensitivity caseSensitivity, bool wholeWords) const
{
	SortedData * sorted = qobject_cast<SortedData*>(sourceModel());

	if(!sorted || searchText.isEmpty())
		return {};

	//The shown columns in view order, as raw columns: the column filter is this model's state,
	//so this is the one place that knows the mapping.
	std::vector<int> rawColumns;
	rawColumns.reserve(size_t(columnCount()));

	for(int shownCol = 0; shownCol < columnCount(); shownCol++)
		rawColumns.push_back(mapToDataSet(index(0, shownCol)).column());

	//SortedData answers in its own proxy rows, over ALL rows it sorts: map each match up through
	//this model's row filter - with showInactive (the desktop data view) that is the identity,
	//and rows a showInactive==false model filters out are simply not shown, so not matched. The
	//index must carry the match's own (shown) column: a source index in a column this model
	//filters out would map to nothing even though the row is perfectly visible.
	std::vector<QPoint> matches;

	for(const QPoint & match : sorted->findMatches(searchText, caseSensitivity, wholeWords, rawColumns))
	{
		const QModelIndex mapped = mapFromSource(sorted->index(match.y(), rawColumns[size_t(match.x())]));

		if(mapped.isValid())
			matches.push_back(QPoint(match.x(), mapped.row()));
	}

	return matches;
}

DataSet * DataSetTableModel::dataSetSourceModel() const
{
	SortedData * sorted = qobject_cast<SortedData*>(sourceModel());

	return sorted ? sorted->dataSetSource() : nullptr;
}

QModelIndex DataSetTableModel::mapToDataSet(const QModelIndex & proxyIndex) const
{
	SortedData * sorted = qobject_cast<SortedData*>(sourceModel());

	if(!sorted)
		return QModelIndex();

	//two hops: this -> SortedData -> DataSet
	return sorted->mapToSource(QSortFilterProxyModel::mapToSource(proxyIndex));
}

void DataSetTableModel::onSourceModelChanged()
{
	for(QMetaObject::Connection & connection : _connections)
		if(connection)
			disconnect(connection);
	_connections.clear();

	_connectFollowedFilter();	//no source: nothing left to follow, drops a stale sortChanged connection too

	DataSet * dataSet = dataSetSourceModel();

	if(!dataSet)
		return;

	_connections.push_back(connect(dataSet,	&DataSet::columnsLabelFilteredCountChanged,	this, &DataSetTableModel::columnsLabelFilteredCountChanged	, Qt::UniqueConnection));
	_connections.push_back(connect(dataSet,	&DataSet::labelChanged,						this, &DataSetTableModel::labelChanged						, Qt::UniqueConnection));
	_connections.push_back(connect(dataSet,	&DataSet::labelsReordered,					this, &DataSetTableModel::labelsReordered					, Qt::UniqueConnection));
	_connections.push_back(connect(dataSet,	&DataSet::columnTypeChanged,				this, &DataSetTableModel::columnTypeChanged					, Qt::UniqueConnection));

	//Switching the shown filter switches the whole view with it ("a filter is a dataset view"):
	//its SortedData carries the mask AND the sort.
	_connections.push_back(connect(dataSet,	&DataSet::shownFilterChanged,				this, &DataSetTableModel::onShownFilterChanged				));
	_connections.push_back(connect(dataSet,	&DataSet::filterRemoved,					this, [this](Filter * removed)
	{
		//only the filter we follow matters: its SortedData dies with it, so re-follow the shown one.
		//Deferred on purpose: DataSet::removeFilter emits filterRemoved BEFORE it reassigns
		//_shownFilter, so shownFilter() still *is* the doomed filter here - re-anchoring onto it
		//would follow its dying SortedData. One event-loop turn later removeFilter has fully
		//finished (shownFilterChanged fired and swapped the source already when the shown filter
		//changed), so this only catches the case where the swap has not happened for us.
		if(!removed || removed != governingFilter())
			return;

		QTimer::singleShot(0, this, [this]()
		{
			DataSet * dataSet = dataSetSourceModel();
			Filter	* shown	  = dataSet ? dataSet->shownFilter() : nullptr;

			if(shown && shown != governingFilter())
				setSourceModel(shown->sortedData());
		});
	}));
}

void DataSetTableModel::onShownFilterChanged()
{
	DataSet * dataSet = dataSetSourceModel();
	Filter	* shown	  = dataSet ? dataSet->shownFilter() : nullptr;

	SortedData * sorted = qobject_cast<SortedData*>(sourceModel());

	//Already following it? DataSet::refresh() announces the shown filter on every reset, and a
	//same-filter announcement needs no swap (the mask update rode in on the reset).
	if(!shown || (sorted && sorted->filter() == shown))
		return;

	setSourceModel(shown->sortedData());

	emit rowSortChanged();
}

void DataSetTableModel::handleDataSetChange(DataSet * dataSet)
{
	QAbstractItemModel * model = dataSet ? dataSet->shownFilter()->sortedData() : nullptr;

	//Re-anchoring onto the source we already follow would invalidate() + reset() the proxy for
	//nothing: shownDataSetChanged also fires when the shown dataset did not actually change,
	//and each of those resets nukes the viewport for a full recalculation. The source's own
	//signals carry any real content change; the swap itself only matters when it IS a swap
	//(a shown-filter change swaps the source in onShownFilterChanged, so it is unaffected).
	//When the source was destroyed (deleting its dataset) QSortFilterProxyModel has already
	//nulled its source pointer WITHOUT emitting sourceModelChanged/modelReset, so a null model
	//must still run the reset path below even though sourceModel() == nullptr already.
	if(model && sourceModel() == model)
		return;

	setSourceModel(model);

	invalidate();
	beginResetModel();
	endResetModel();

	emit rowSortChanged();
}

bool DataSetTableModel::filterAcceptsColumn(int source_column, const QModelIndex &source_parent) const
{
	if(!dataSetSourceModel())
		return false;

	Column *	column	= dataSetSourceModel()->column(source_column);
	QString		name	= column ? column->nameQ() : "";
	bool		pass	= _columnFilter == "" || name.contains(_columnFilter);

	columnType colType	= column ? column->type() : columnType::unknown;

	//Each toggle hides exactly its own type (indices follow _colTypesShown / _toggleTypes).
	//nominalText (unused) and unknown fall through to always shown.
	switch(colType)
	{
	case columnType::scale:		if(!_colTypesShown[0])	pass = false;	break;
	case columnType::ordinal:	if(!_colTypesShown[1])	pass = false;	break;
	case columnType::nominal:	if(!_colTypesShown[2])	pass = false;	break;
	case columnType::date:		if(!_colTypesShown[3])	pass = false;	break;
	case columnType::datetime:	if(!_colTypesShown[4])	pass = false;	break;
	case columnType::currency:	if(!_colTypesShown[5])	pass = false;	break;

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
	QModelIndex idx = mapToDataSet(index(row, col));
	dataSetSourceModel()->pasteSpreadsheet(idx.row() == -1 ? row : idx.row(), idx.column() == -1 ? col : idx.column(), values, labels, colTypes, colNames, selected);
}

QString DataSetTableModel::insertColumnSpecial(int column, const QMap<QString, QVariant>& props)
{
	if(column >= columnCount())
		return dataSetSourceModel()->insertColumnSpecial(dataSetSourceModel()->columnCount(), props);

	//column < columnCount() here, so no clamping is needed before the hop to DataSet coordinates.
	const int sourceColumn = mapToDataSet(index(0, column)).column();

	return dataSetSourceModel()->insertColumnSpecial(sourceColumn == -1 ? dataSetSourceModel()->columnCount() : sourceColumn, props);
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
}

QStringList DataSetTableModel::currentTypeIcons() const
{
	//One toggle per shown type, in the same order as _colTypesShown (see the header) and the
	//tooltip names in DataTableView.qml.
	static const std::vector<columnType> toggleTypes = {
		columnType::scale, columnType::ordinal, columnType::nominal,
		columnType::date, columnType::datetime, columnType::currency
	};

	QStringList list;
	for(size_t i=0; i<_colTypesShown.size(); i++)
		list.push_back(getIconFilename(toggleTypes.at(i), _colTypesShown[i] ? varIconType::DefaultIconType : varIconType::InactiveIconType));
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
	//The sort SPEC is per-filter state, not per-visible-row: it must be settable even when the
	//current filter matches nothing (clearRowSort works on the same state) - the order applies
	//once rows show up again.
	const QString name = viewColumn >= 0 && viewColumn < columnCount()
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
	Filter * filter = governingFilter();

	if(!filter)
		return;	//no filter to carry the view state: no sort at all

	//A re-click of the spec that is already set must not push a command: SetFilterSortCommand's
	//redo would short-circuit and Ctrl+Z would consume a do-nothing step (and drop the clean
	//state). The rows may still need to move now, though: an edit since the last build.
	if(filter->sortColumnNameQ() == name && filter->sortAscending() == ascending)
	{
		if(SortedData * sorted = qobject_cast<SortedData*>(sourceModel()))
			sorted->refreshSort();
		return;
	}

	UndoStack * stack = filter->data() && filter->data()->undoStack() ? filter->data()->undoStack() : UndoStack::singleton();

	if(stack)
		stack->pushCommand(new SetFilterSortCommand(filter, name, ascending));	//its redo applies the new spec
	else
		filter->setSortQ(name, ascending);	//no undo stack around (the engine process): apply directly

	//Re-apply synchronously, exactly like the old view's applyRowSort did after every spec
	//write: setSort short-circuits without sortChanged when the spec did not change at all (a
	//re-click of the same column/direction), but an edit since the last build still requires
	//the rows to move now. A no-op state makes refreshSort do nothing.
	if(SortedData * sorted = qobject_cast<SortedData*>(sourceModel()))
		sorted->refreshSort();
}

QString DataSetTableModel::rowSortColumnName() const
{
	Filter * filter = governingFilter();

	return filter ? filter->sortColumnNameQ() : QString();
}

bool DataSetTableModel::rowSortAscending() const
{
	Filter * filter = governingFilter();

	return filter ? filter->sortAscending() : true;
}

int DataSetTableModel::rowSortStateForColumn(int viewColumn) const
{
	const QString name = rowSortColumnName();

	if(name.isEmpty() || viewColumn < 0 || viewColumn >= columnCount() || rowCount() == 0)
		return 0;

	return columnName(viewColumn) == name ? (rowSortAscending() ? 1 : 2) : 0;
}

void DataSetTableModel::setShowInactive(bool showInactive)
{
	if (FilteredData::showInactive() == showInactive)
		return;

	FilteredData::setShowInactive(showInactive);
	emit showInactiveChanged(showInactive);
	invalidate();
	beginResetModel();
	endResetModel();
}

void DataSetTableModel::_connectFollowedFilter()
{
	if(_governingFilterSortConnection)
		disconnect(_governingFilterSortConnection);

	Filter * filter = governingFilter();

	//the sort spec itself is applied by SortedData; the view only needs to know when the
	//indicator (which column, which direction) must be redrawn
	_governingFilterSortConnection = filter ? connect(filter, &Filter::sortChanged, this, &DataSetTableModel::rowSortChanged) : QMetaObject::Connection();
}
