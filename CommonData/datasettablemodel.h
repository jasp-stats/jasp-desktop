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
#include "filtereddata.h"
#include "dataset.h"
#include "qutils.h"
#include "utils.h"

class Filter;
class SortedData;

///
/// The QML data view model: chains on the shown filter's SortedData (DataSet -> SortedData ->
/// DataSetTableModel) and adds what the plain sorted+masked view does not have - the column
/// filter (name search + type toggles), the showInactive toggle (inactive rows shown greyed)
/// and the editing conveniences. Row sorting itself lives entirely in SortedData: the sort
/// spec is written to the active ("a filter is a dataset view") filter and SortedData applies
/// it, so the view order is BY CONSTRUCTION the order the rows are delivered to R in.
///
/// The row filter is inherited from FilteredData (one mask implementation for both consumers);
/// this subclass only overrides which filter's mask is served: the owner of the SortedData it
/// follows - which is the shown filter, always (the old setActiveFilter override existed only
/// for the per-read delivery proxy and is gone with it).
class DataSetTableModel : public FilteredData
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
				bool			filterAcceptsColumn(int source_column,	const QModelIndex &source_parent)	const override;

				int				columnsLabelFilteredCount()					const				{ return dataSetSourceModel()->columnsLabelFilteredCount();								}
	Q_INVOKABLE bool				isColumnNameFree(QString name)								{ return dataSetSourceModel()->isColumnNameFree(fq(name));								}
							QString			columnFilter() const;

	Q_INVOKABLE void				setColumnName(int col, QString name);
	Q_INVOKABLE QStringList	columnNames()						const;	///< names of the shown columns, in view order
	Q_INVOKABLE QVariant		columnTypesWithIcons()				const				{ return getColumnTypesWithIcons();							}
							void				setColumnFilter(const QString &newColumnFilter);
	Q_INVOKABLE bool				columnUsedInEasyFilter(int column)		const;
	Q_INVOKABLE void				resetAllFilters()											{		 dataSetSourceModel()->resetAllFilters();									}

	//Live row sorting: the spec is stored on the followed filter ("a filter is a dataset view"),
	//SortedData applies it. scale columns sort numerically, ordinal by label-index, nominal by
	//alphanumeric label string, empty values always last.
	Q_INVOKABLE void		sortColumn(int viewColumn, bool ascending);
	using QSortFilterProxyModel::sortColumn;	///< keep the base getter (sortColumn()) reachable next to our setter overload
	Q_INVOKABLE void		clearRowSort();
	Q_INVOKABLE int			rowSortStateForColumn(int viewColumn)	const;	///< 0 = not sorted, 1 = ascending, 2 = descending
			QString			rowSortColumnName()						const;
			bool			rowSortAscending()						const;

	///< All matches of the search in the shown columns (this model's column filter), as QPoints
	///(x = shown column, y = this model's row) in view order - the coordinates the data view
	///chains on. The per-column matching and the row order live in the data layer
	///(Column::matchingRows + SortedData::findMatches); this only knows which columns are shown
	///and maps the rows up through its own row filter (a showInactive model shows all rows, so
	///there the mapping is the identity).
	std::vector<QPoint>		findMatches(const QString & searchText, Qt::CaseSensitivity caseSensitivity, bool wholeWords)	const;

	//The full chain DataSet -> SortedData -> this: a QModelIndex in the DataSet coordinates.
	//Everything that must land on a raw DataSet cell goes through this, mapToSource alone only
	//reaches the SortedData level.
			QModelIndex		mapToDataSet(const QModelIndex & proxyIndex)	const;

				DataSet *	dataSetSourceModel() const;

	//the following column-int passthroughs will fail once columnfiltering is added...

	int						getColumnIndex(const std::string& col)	const				{ return dataSetSourceModel()->getColumnIndex(col);								}
	bool					synchingData()							const				{ return dataSetSourceModel()->synchingData();										}
	void					pasteSpreadsheet(size_t row, size_t col, const std::vector<std::vector<QString>> & values, const std::vector<std::vector<QString>> & labels, const std::vector<int> & colTypes = std::vector<int>(), const QStringList & colNames = {}, const std::vector<boolvec> & selected = {});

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
	void					currentTypeIconsChanged();
	void					rowSortChanged();

public slots:
	QString					columnName(int column)					const;
	void					setShowInactive(bool showInactive);
	void					handleDataSetChange(DataSet * dataSet);

protected:
			Filter	*		governingFilter()						const	override;	///< the filter whose view (mask + sort) this model serves: the owner of the SortedData it chains on; its mask selects the rows here

private slots:
	void					onSourceModelChanged();
	void					onShownFilterChanged();

private:
			void			_writeRowSort(const QString & name, bool ascending);	///< Pushes a SetFilterSortCommand, or applies directly when there is no undo stack
			void			_connectFollowedFilter();								///< (Re)follow the current SortedData owner's sortChanged for the header indicator

	QString					_columnFilter;
	//Per-type visibility toggles, one bool per entry of _toggleTypes in datasettablemodel.cpp
	//(order contract: scale, ordinal, nominal, date, datetime, currency - nominalText has no
	//toggle, it is unused and always shown). Keep in sync with the names in DataTableView.qml.
	std::vector<bool>		_colTypesShown = {true, true, true, true, true, true };

	QMetaObject::Connection	_governingFilterSortConnection;

	std::vector<QMetaObject::Connection>	_connections;
};

#endif // DATASETTABLEMODEL_H
