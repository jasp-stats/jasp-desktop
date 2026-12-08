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

#ifndef DATASETTABLEMODEL_H
#define DATASETTABLEMODEL_H

#include <QSortFilterProxyModel>
#include <QPointer>
#include "dataset.h"
#include "rowsorter.h"
#include "qutils.h"
#include "utils.h"

class Filter;

///
/// Makes sure that the data from DataSetPackage is properly filtered (and possible sorted) and then passed on as a normal table-model to QML
class DataSetTableModel : public QSortFilterProxyModel
{
	Q_OBJECT
	Q_PROPERTY(int			columnsLabelFilteredCount	READ columnsLabelFilteredCount							NOTIFY columnsLabelFilteredCountChanged) ///< Columns with filters selected *in* them
	Q_PROPERTY(bool			showInactive			READ showInactive			WRITE setShowInactive	NOTIFY showInactiveChanged)
	Q_PROPERTY(QString		columnFilter			READ columnFilter			WRITE setColumnFilter	NOTIFY columnFilterChanged) ///< The filter used on columnnames for display
	Q_PROPERTY(QStringList	currentTypeIcons		READ currentTypeIcons								NOTIFY currentTypeIconsChanged		)
	Q_PROPERTY(QString		rowSortColumnName		READ rowSortColumnName									NOTIFY rowSortChanged				) ///< The name of the column the rows are sorted on ("" = no sort), a live view state like columnFilter
	Q_PROPERTY(bool			rowSortAscending		READ rowSortAscending									NOTIFY rowSortChanged				)
	
public:
	explicit				DataSetTableModel(QObject * parent, bool showInactive = true);
	bool					filterAcceptsRow(	int source_row,		const QModelIndex & source_parent)	const override;
	bool					filterAcceptsColumn(int source_column,	const QModelIndex &source_parent)	const override;
	
				int			columnsLabelFilteredCount()					const				{ return dataSetSourceModel()->columnsLabelFilteredCount();								}
	Q_INVOKABLE bool		isColumnNameFree(QString name)								{ return dataSetSourceModel()->isColumnNameFree(fq(name));								}
				QString		columnFilter() const;

	Q_INVOKABLE void		setColumnName(int col, QString name);
	Q_INVOKABLE QVariant	columnTypesWithIcons()				const				{ return getColumnTypesWithIcons();							}
				void		setColumnFilter(const QString &newColumnFilter);
	Q_INVOKABLE bool		columnUsedInEasyFilter(int column)		const;
	Q_INVOKABLE void		resetAllFilters()											{		 dataSetSourceModel()->resetAllFilters();									}

	//Live row sorting: the sort spec is stored on the ACTIVE filter ("a filter is a dataset view",
	//nullptr = follow shownFilter()). scale columns sort numerically, ordinal by label-index, nominal
	//by alphanumeric label string, empty values always last.
	Q_INVOKABLE void		sortColumn(int viewColumn, bool ascending);
	using QSortFilterProxyModel::sortColumn;	///< keep the base getter (sortColumn()) reachable next to our setter overload
	Q_INVOKABLE void		clearRowSort();
	Q_INVOKABLE int			rowSortStateForColumn(int viewColumn)	const;	///< 0 = not sorted, 1 = ascending, 2 = descending
			QString			rowSortColumnName()						const;
			bool			rowSortAscending()						const;
			void			setActiveFilter(Filter * filter);				///< Read/write the row sort (and the shown rows) through this filter instead of shownFilter(); nullptr = follow shownFilter() again. Must belong to the source dataset.
			Filter	*		activeFilter()							const;

	static	intvec			sortedDeliveryRows(DataSet * dataSet, Filter * filter);	///< The raw row indices of dataSet as filter shows them, in the order the view sorts them (empty when the filter has no sort): what the data view shows is what R gets delivered

				DataSet *	dataSetSourceModel() const { return qobject_cast<DataSet*>(sourceModel()); }
	
	//the following column-int passthroughs will fail once columnfiltering is added...

	int						getColumnIndex(const std::string& col)	const				{ return dataSetSourceModel()->getColumnIndex(col);								}
	bool					synchingData()							const				{ return dataSetSourceModel()->synchingData();										}
	void					pasteSpreadsheet(size_t row, size_t col, const std::vector<std::vector<QString>> & values, const std::vector<std::vector<QString>> & labels, const std::vector<int> & colTypes = std::vector<int>(), const QStringList & colNames = {}, const std::vector<boolvec> & selected = {});
	bool					showInactive()							const				{ return _showInactive;	}

	QString					insertColumnSpecial(int column, const QMap<QString, QVariant>& props);
	
	QStringList				currentTypeIcons() const;
	Q_INVOKABLE	void		toggleColType(int i, bool doubleClick);	

signals:
	void					columnsLabelFilteredCountChanged();
	void					showInactiveChanged(bool showInactive);
	void					labelChanged(const Column * column, QString originalLabel, QString newLabel);
	void					labelsReordered(QString columnName);
	void					columnTypeChanged(QString name);
	void					emptyValuesChanged();
	void					columnFilterChanged(QString);
	void					renameColumnDialog(int columnIndex);
	void					currentTypeIconsChanged();
	void					rowSortChanged();

public slots:
	QString					columnName(int column)					const;
	void					setShowInactive(bool showInactive);
	void					handleDataSetChange(DataSet * dataSet);
				//void		onDataChanged(const QModelIndex &topLeft, const QModelIndex &bottomRight, const QVector<int> &roles) { if( roles.count(int(dataPkgRoles::filter)) > 0) invalidateFilter(); }

private slots:
	void					onSourceModelChanged();
	void					onDataChangedForSort(const QModelIndex & topLeft, const QModelIndex & bottomRight, const QVector<int> & roles);
	void					onModelStructureChanged();
	void					onActiveFilterSortChanged();
	void					onShownFilterChanged();


private:
	//Row sorting. The sort column is tracked by NAME (not index) so insertions, removals, columnfilter
	//changes and dataset switches can never leave it pointing at the wrong column; it simply goes
	//"dormant" while the column is hidden or gone and re-applies the moment it is visible again. The
	//spec itself lives on the active filter, the proxy only resolves and applies it.
	void					applyRowSort();
	void					queueReSort();
	void					_writeRowSort(const QString & name, bool ascending);	///< Pushes a SetFilterSortCommand, or applies directly when there is no undo stack
	void					_connectActiveFilter();									///< (Re)follow the current active ?: shown filter's sortChanged
	int						rowSortProxyColumn() const;	///< Current proxy column of the sort column, -1 if hidden/absent
	void					buildSortCaches(int sourceColumn) const;
	bool					lessThan(const QModelIndex &source_left, const QModelIndex &source_right) const	override;
	void					sort(int column, Qt::SortOrder order = Qt::AscendingOrder)						override;

	bool					_showInactive;
	QString					_columnFilter;
	std::vector<bool>		_colTypesShown = {true, true, true };

	QPointer<Filter>		_activeFilter;					///< The filter whose sort spec (and shown-rows mask) this model serves; nullptr = follow shownFilter()
	QMetaObject::Connection	_activeFilterSortConnection;
	bool					_rowSortQueued			= false;

	//Per-sort comparison keys, indexed by source row and rebuilt inside sort() runs; the per-type
	//comparison itself lives in RowSorter so the delivery to R can use the exact same ordering.
	mutable int				_sortCacheColumn		= -1;
	mutable RowSorter		_rowSorter;

	std::vector<QMetaObject::Connection>	_connections;
};

#endif // DATASETTABLEMODEL_H
