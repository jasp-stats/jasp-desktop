#include "datasetview.h"

#include <QSGFlatColorMaterial>
#include <QSGGeometry>
#include <QSGNode>
#include "log.h"
#include <QScreen>
#include "data/datasetpackage.h"
#include <iostream>
#include <QGuiApplication>
#include <QClipboard>
#include "utils.h"
#include "dataenums.h"
#include <QFile>
#include <QStandardPaths>
#include "column.h"
#include <algorithm>
#include "qutils.h"

DataSetView * DataSetView::_mainDataSetView = nullptr;


DataSetView::DataSetView(QQuickItem *parent)
	: DataSetViewBase (parent)
	, _expandedModel(new ExpandDataProxyModel(this))
{
	connect(DataSetPackage::pkg(),		&DataSetPackage::dataModeChanged,				this, &DataSetView::onDataModeChanged);
	connect(_expandedModel,				&ExpandDataProxyModel::undoChanged,				this, &DataSetView::undoChanged);
	connect(_selectionModel,			&QItemSelectionModel::currentColumnChanged,		this, &DataSetView::currentSelectedColumnHandler);
	connect(DataSetPackage::pkg(),		&DataSetPackage::workspaceChanged,				this, &DataSetViewBase::resetItems);

	//A dataset swap invalidates the selection: it is position-based, and positions of the old
	//dataset are meaningless in the new one - worse, a selection made in the virtual area (data
	//mode) becomes an INVALID index once the analysis mode shows (no virtual rows there), where
	//it then poisons every later select. NB: a plain refresh() also resets the model but must
	//KEEP the selection - the mode switch runs inside an action that is about to use it
	//(dataModeRequested), so the clear belongs on the swap only, not on the reset.
	connect(DataSetPackage::pkg(),		&DataSetPackage::shownDataSetChanged,			this, &DataSetViewBase::selectionClear);

	//Keep the blank (virtual) area around whatever the user looks at or navigates to, so the grid
	//behaves endless-ish. Queued so a scroll storm coalesces into at most one growth per loop pass.
	connect(this,						&DataSetViewBase::currentCellChanged,			this, &DataSetView::ensureVirtualAreaForCurrentCell);
	connect(this,						&DataSetViewBase::viewportXChanged,				this, &DataSetView::ensureVirtualAreaForViewport,	Qt::QueuedConnection);
	connect(this,						&DataSetViewBase::viewportYChanged,				this, &DataSetView::ensureVirtualAreaForViewport,	Qt::QueuedConnection);
	connect(this,						&DataSetViewBase::viewportWChanged,				this, &DataSetView::ensureVirtualAreaForViewport,	Qt::QueuedConnection);
	connect(this,						&DataSetViewBase::viewportHChanged,				this, &DataSetView::ensureVirtualAreaForViewport,	Qt::QueuedConnection);
}

void DataSetView::setModel(QAbstractItemModel * model)
{
	_expandedModel->setSourceModel(model);

	DataSetViewBase::setModel(_expandedModel);
}


void DataSetView::setMainData(bool newMainData)
{
	if (_mainData == newMainData)
		return;
	
	assert(!_mainData || ( !_mainDataSetView || _mainDataSetView == this));
	
	_mainData = newMainData;
	
	if(_mainData)						_mainDataSetView = this;
	else if(_mainDataSetView == this)	_mainDataSetView = nullptr;
	
	emit mainDataChanged();
}

void DataSetView::setExpandDataSet(bool expand)
{
	if (!_expandedModel || expand == expandDataSet())
		return;

	_expandedModel->setExpandDataSet(expand);
	emit expandDataSetChanged();
}

void DataSetView::setRolenames()
{
	_roleNameToRole.clear();

	if (!_expandedModel->sourceModel())	
	{
		DataSetViewBase::setRolenames();
		
	}
	else
	{	
		auto roles = _expandedModel->roleNames();
		for(const auto & rn : roles.keys())
			_roleNameToRole[roles[rn].toStdString()] = rn;
	}
	
	for(auto & roleAndName : dataPkgRolesToStringMap())
		_roleNameToRole[roleAndName.second] = roleAndName.first;
	
}

void DataSetView::requestEditMode()
{
	//Only when the mode is actually off: the edit actions run per action, so this fires exactly
	//once per action-invoked switch (and never when the data mode already shows).
	if(!DataSetPackage::pkg()->dataMode())
		emit dataModeRequested();
}

void DataSetView::_copy(QPoint where, bool clear)
{
	//A cut mutates (it clears after copying): while the analyses mode shows, switch to the data
	//(editing) mode first - per action, not when the menu opens. A plain copy never switches.
	if(clear)
		requestEditMode();

	if (!_selectionModel->hasSelection())
		return;

	_copiedColumns				. clear();
	_lastJaspCopyValues			. clear();
	_lastJaspCopyLabels			. clear();
	_lastJaspCopyIntoClipboard	= "";

	//QModelIndexList selected = _selectionModel->selectedIndexes();

	std::vector<QStringList>	rows;

	QPoint	minIdx		= selectionMin(),
		maxIdx		= selectionMax();
	bool	allSelected = minIdx.x() <= 0 && minIdx.y() <= 0 && maxIdx.x() + 1 >= _expandedModel->sourceModel()->columnCount() && maxIdx.y() + 1 >= _expandedModel->sourceModel()->rowCount();

	for(size_t r=minIdx.y(); r<=maxIdx.y(); r++)
	{
		rows.push_back({});

		for(size_t c=minIdx.x(); c<=maxIdx.x(); c++)
			if(_selectionModel->columnIntersectsSelection(c))
			{
				if(!isSelected(r, c))
					rows[ rows.size()-1 ].append("");
				else
				{
					QVariant valVar = _expandedModel->data(_expandedModel->index(r, c));
					std::string val = fq(valVar.toString());

					rows[ rows.size()-1 ].append(
						valVar.type() == QVariant::Double				?
							QLocale::system().toString(valVar.toDouble())	: //To make sure commas etc are formatted as the system expects.
							tq(val).replace('\n', ' ').replace('\t', ' ') )	; //Because Excel/etc use tab/newline for cell/row we make sure they are not in the cells at least.
				}
			}
	}

	if(rows.size() == 0)
		return; //Nothing to copy

	int rowsSelected = rows.size();

	if(isColumnHeader(where))
	{
		QStringList headerRow;

		for(int c=minIdx.x(); c<=maxIdx.x(); c++)
			if(_selectionModel->columnIntersectsSelection(c))
			{
				_copiedColumns.push_back(_expandedModel->serializedColumn(c));
				headerRow.push_back(_expandedModel->headerData(c, Qt::Horizontal).toString());
			}

		rows.insert(rows.begin(), headerRow);
	}

	_lastJaspCopyValues.clear();
	_lastJaspCopyLabels.clear();
	_lastJaspCopySelect.clear();

	std::vector<boolvec> localSelected; //Doesnt ignore columns in which nothing was selected!

	//Collect values and labels shown for internal lossless copying, will obviously not work for copying to external jasp.
	for(int c=minIdx.x(); c<=maxIdx.x(); c++)
		if(_selectionModel->columnIntersectsSelection(c))
		{
			qstringvec	vals,
				labs;

			for(size_t r=minIdx.y(); r<=maxIdx.y(); r++)
			{
				QModelIndex expandedIndex = _expandedModel->index(r, c);
				vals.push_back(_expandedModel->data(expandedIndex, int(dataPkgRoles::value)).toString());
				labs.push_back(_expandedModel->data(expandedIndex, int(dataPkgRoles::label)).toString());
			}

			_lastJaspCopyValues	.push_back(vals);
			_lastJaspCopyLabels	.push_back(labs);
		}

	for(int c=minIdx.x(); c<=maxIdx.x(); c++)
	{
		boolvec		sels;

		for(size_t r=minIdx.y(); r<=maxIdx.y(); r++)
			sels.push_back(isSelected(r, c));

		if(_selectionModel->columnIntersectsSelection(c))
			_lastJaspCopySelect.push_back(sels);

		localSelected.push_back(sels);
	}


	QStringList	all;
	for(const auto & row : rows)
		all.append(row.join("\t"));
	QString copyThis = all.join("\n");

	QGuiApplication::clipboard()->setText(copyThis);
	_lastJaspCopyIntoClipboard = copyThis;

	if(clear)
	{
		if(allSelected)
		{
			//One undo step for the whole cut: the removals/insertions below open their own macros,
			//which UndoStack folds into this outer one instead of destroying it.
			UndoStack::singleton()->startMacro(tr("Cutting all data"));
			_expandedModel->removeColumns(	minIdx.x(), 1+(maxIdx.x() - minIdx.x()));
			_expandedModel->removeRows(		minIdx.y(), rowsSelected);
			_expandedModel->insertColumns(0);
			_expandedModel->insertRows(0);
			UndoStack::singleton()->endMacro();//new PasteSpreadsheetCommand(_expandedModel->sourceModel(), 0, 0, {{""}}, {{""}}, {}, {}));
		}
		else if(isColumnHeader(where))
			_expandedModel->removeColumns(minIdx.x(), 1 + (maxIdx.x() - minIdx.x()));
		else if(isRowHeader(where))
			_expandedModel->removeRows(minIdx.y(), rowsSelected);
		else
		{
			Log::log() << "DataSetViewBase about to clear at row: " << minIdx.y() << " and col: " << minIdx.x() << std::endl;
			auto emptyCells = 	std::vector<std::vector<QString>>(
				1+(maxIdx.x() - minIdx.x()),
				std::vector<QString>(
					rowsSelected,
					""
					)
				);

			_expandedModel->pasteSpreadsheet(minIdx.y(), minIdx.x(), emptyCells, emptyCells, {}, localSelected);
		}
	}
}

void DataSetView::paste(QPoint where)
{
	requestEditMode();

	if (where == QPoint(-1, -1))
		where = selectionMin();

	QString clipboardStr = QGuiApplication::clipboard()->text();

	if (_lastJaspCopyIntoClipboard != clipboardStr)
	{
		// The text in the clipboard was not copied from the currently running JASP. So clear the reference to the "copied columns", so that they are not used for the paste action.
		_copiedColumns		.clear();
		_lastJaspCopyValues	.clear();
		_lastJaspCopyLabels	.clear();
		_lastJaspCopySelect	.clear();
	}

	if (isColumnHeader(where) && _copiedColumns.size() && where.x() >= 0) //internal column copy:
		_expandedModel->copyColumns(where.x(), _copiedColumns);
	else if(_lastJaspCopyValues.size()) //internal data copy:
	{
		if(!isColumnHeader(where))
			_expandedModel->pasteSpreadsheet(where.y(), where.x(), _lastJaspCopyValues, _lastJaspCopyLabels, {}, _lastJaspCopySelect);
		else
			//A copy of CELLS pasted onto a column header is plain data: its first row must stay
			//data, it is not a set of column names (a copy that includes headers goes through
			//copyColumns above). Columns pasted past the end get default names.
			_expandedModel->pasteSpreadsheet(0, where.x(), _lastJaspCopyValues, _lastJaspCopyLabels, {}, _lastJaspCopySelect);

	}
	else //its external data:
	{
		std::vector<qstringvec> newData;
		QStringList				colNames,
			rows = clipboardStr.contains("\r\n") ? clipboardStr.split("\r\n") : clipboardStr.split("\n");

		//An empty clipboard (or one holding only newlines) must paste nothing: splitting "" gives
		//one empty row, which used to land as a single cleared cell at the target. Trailing empty
		//rows are the "empty line some editors throw onto the end" the row loop already skips.
		while(!rows.isEmpty() && rows.last().isEmpty())
			rows.removeLast();

		if (rows.isEmpty()) return;

		if (isColumnHeader(where))
		{
			colNames = rows[0].split("\t");
			rows.removeFirst();
		}

		size_t row = 0, col = 0;
		for(const QString & rowStr : rows)
		{
			col = 0;
			if (rowStr.isEmpty() && row == rows.length() - 1) continue; // Some editors might throw an empty line onto the end of the clipboard. Should at least have one value on the row
			for(const QString & cellStr : rowStr.split("\t"))
			{
				if(newData.size()		<= col) newData.	 resize(col+1);
				if(newData[col].size()	<= row)	newData[col].resize(row+1);

				newData[col][row] = cellStr;
				col++;
			}
			row++;
		}
		for(auto& column : newData)
			column.resize(row); // Make sure that all columns have the same number of rows

		_expandedModel->pasteSpreadsheet(isColumnHeader(where) ? 0 : where.y(), where.x(), newData, {}, colNames);
	}
}

bool DataSetView::isVirtual(const QPoint& point)
{
	return isColumnVirtual(point.x()) || isRowVirtual(point.y());
}

bool DataSetView::isRowVirtual(int row)
{
	return row >= _expandedModel->sourceModel()->rowCount();
}

bool DataSetView::isColumnVirtual(int column)
{
	return column >= _expandedModel->sourceModel()->columnCount();
}

bool DataSetView::isFiltered(int row, int col)
{
	if (isRowVirtual(row) || isColumnVirtual(col))
		return true;

	QModelIndex ind(_expandedModel->sourceModel()->index(row, col));
	return _expandedModel->sourceModel()->data(ind, getRole("filter")).toBool();
}

void DataSetView::columnReverseValues(int columnIndex)
{
	requestEditMode();

	columnIndexSelectedApply(columnIndex, [&](intset col) { _expandedModel->columnReverseValues(col);  });
}

void DataSetView::columnautoSortByValues(int columnIndex)
{
	requestEditMode();

	columnIndexSelectedApply(columnIndex, [&](intset col) { _expandedModel->columnautoSortByValues(col);  });
}

QString DataSetView::columnInsertBefore(int col, bool computed, bool R)
{
	requestEditMode();

	destroyEditItem(false);

	if(col == -1)
		col = selectionMin().x() != -1 ? selectionMin().x() : 0;

	_expandedModel->insertColumn(col, computed, R);
	return _expandedModel->headerData(col, Qt::Horizontal).toString();
}

QString DataSetView::columnInsertAfter(int col, bool computed, bool R)
{
	if(col == -1)
		col = selectionMax().x() != -1 ? selectionMax().x() : _expandedModel->sourceModel()->columnCount() - 1;

	return columnInsertBefore(col + 1, computed, R);
}
void DataSetView::columnComputedInsertAfter(int col, bool R)
{
	columnInsertAfter(col, true, R);
}

void DataSetView::columnComputedInsertBefore(int col, bool R)
{
	columnInsertBefore(col, true, R);
}

void DataSetView::columnsDeleteSelected()
{
	columnsDelete(-1);
}

void DataSetView::columnsDelete(int col)
{
	requestEditMode();

	if(_expandedModel->sourceModel()->columnCount() <= 1 || (selectionMin().x() == -1 && col == -1))
		return;

	int columnA	= selectionMin().x(),
		columnB	= selectionMax().x();

	destroyEditItem(false);

	if(columnA > columnB)
		std::swap(columnA, columnB);

	if(col == -1)
		col = columnA;

	if(col == -1)
		col = _expandedModel->sourceModel()->columnCount() - 1;

	if(columnA == -1 || columnA > col || columnB < col || (columnA == col && columnB == col))
		_expandedModel->removeColumns(col, 1);
	else
	{
		//Go through all columns and make separate removals for each contiguously selected set of columns
		std::vector<std::pair<int, int>> removals;
		int lastStart = columnA,
			c;
		for(c=columnA; c<=columnB; c++)
			if(!_selectionModel->columnIntersectsSelection(c))
			{
				if(lastStart > -1)
					removals.push_back(std::make_pair(lastStart, (c - lastStart))); //Dont do +1 because c is not selected, so not contiguous with the selected columns from lastStart!

				lastStart = -1;
			}
			else if(lastStart == -1)
				lastStart = c;


		removals.push_back(std::make_pair(lastStart, (c - lastStart)));
		std::reverse(removals.begin(), removals.end());
		_expandedModel->removeColumnGroups(removals);
	}

	_selectionModel->clear();
}


void DataSetView::rowInsertBefore(int row)
{
	requestEditMode();

	destroyEditItem(false);

	if(row == -1)
		row = selectionMin().y() != -1 ? selectionMin().y() : 0;

	_expandedModel->insertRows(row);
}

void DataSetView::rowInsertAfter(int row)
{
	if(row == -1)
		row = selectionMax().y() != -1 ? selectionMax().y() : _expandedModel->sourceModel()->rowCount() - 1;

	rowInsertBefore(row + 1);
}

void DataSetView::rowsDeleteSelected()
{
	rowsDelete(-1);
}

void DataSetView::rowsDelete(int row)
{
	requestEditMode();

	if(_expandedModel->sourceModel()->rowCount() <= 1 || (selectionMin().y() == -1 && row == -1))
		return;

	int rowA	= selectionMin().y(),
		rowB	= selectionMax().y();

	destroyEditItem();

	if(rowA > rowB)
		std::swap(rowA, rowB);

	if(row == -1)
		row = rowA;

	if(row == -1)
		row = _expandedModel->sourceModel()->rowCount() - 1;

	if(rowA == -1 || rowA > row || rowB < row || (rowA == row && rowB == row))
		_expandedModel->removeRows(row, 1);
	else
	{
		//Go through all rows and make separate removals for each contiguously selected set of rows
		std::vector<std::pair<int, int>> removals;
		int lastStart	= rowA,
			r			= rowA + 1;
		for(; r<=rowB; r++)
			if(!_selectionModel->rowIntersectsSelection(r))
			{
				if(lastStart != -1)
					removals.push_back(std::make_pair(lastStart, (r - lastStart))); //Dont do +1 because r is not contiguous with lastStart!
				lastStart = -1;
			}
			else if(lastStart == -1)
				lastStart = r;


		removals.push_back(std::make_pair(lastStart, (r - lastStart)));
		std::reverse(removals.begin(), removals.end());
		_expandedModel->removeRowGroups(removals);
	}

	_selectionModel->clear();
}

void DataSetView::cellsClear(QPoint where)
{
	requestEditMode();

	//An explicit point (the context-menu's clicked cell) survives the mode switch the action
	//itself requested: the switch refreshes the model, and a refresh wipes the selection - so a
	//selection-driven clear could never act on the right-clicked cell. Without a point, clear
	//the selection (the Delete key's path, where no switch intervenes).
	QPoint	selMin = where == QPoint(-1, -1) ? selectionMin() : where,
			selMax = where == QPoint(-1, -1) ? selectionMax() : where;

	if(selMin.x() == -1 || selMin.y() == -1)
		return;

	int cols = 1 + std::abs(selMax.x() - selMin.x()),
		rows = 1 + std::abs(selMax.y() - selMin.y()),
		col0 = selMin.x(),
		row0 = selMin.y();

	std::vector<std::vector<QString>> cells(cols, std::vector<QString>(rows, QString("")));

	_expandedModel->pasteSpreadsheet(row0, col0, cells, cells);
}

bool DataSetView::handlesKey(const QKeyEvent * event) const
{
	//The Label editor's table is a DataSetView too, but its cells are not data cells: moving through
	//them would choose another data column. Only select all and copy make sense there.
	return _mainData || ((event->modifiers() & Qt::ControlModifier) && (event->key() == Qt::Key_A || event->key() == Qt::Key_C));
}

void DataSetView::currentSelectedColumnHandler(const QModelIndex &current, const QModelIndex &previous)
{
	int selectedColumn = current.column();
	if (selectedColumn >= 0)
		emit DataSetPackage::pkg()->chooseColumn(selectedColumn);
}

void DataSetView::setColumnType(int columnIndex, int newColumnType)
{
	intset cols;
	columnIndexSelectedApply(columnIndex, [&](intset col) { cols = col; });

	if(cols.empty())
		return;

	//Storage design v2: a type change is a pure metadata flip - no values are rewritten and
	//everything is interpreted at read, so no conversion ever needs a confirmation (a type change
	//is undoable, exactly like scale <-> nominal always was).
	_expandedModel->setColumnType(cols, newColumnType);
}

bool DataSetView::_gatherFill(QPoint & topLeft, QPoint & bottomRight, int & valueRole, int & labelRole, bool fillByColumn)
{
	QPoint	selMin(selectionMin()),
			selMax(selectionMax());

	if(selMin.x() < 0 || selMin.y() < 0)
		return false;

	//Clip to the real (non-virtual) data so filling never silently grows the dataset. The selection
	//corner cases (a min corner past the end) all end up in one of the degenerate comparisons below.
	const int lastRow = _expandedModel->sourceModel()->rowCount()	- 1,
			  lastCol = _expandedModel->sourceModel()->columnCount()	- 1;

	topLeft		= QPoint(std::min(selMin.x(), lastCol), std::min(selMin.y(), lastRow));
	bottomRight	= QPoint(std::min(selMax.x(), lastCol), std::min(selMax.y(), lastRow));

	if(fillByColumn)
	{
		if(bottomRight.y() <= topLeft.y() || bottomRight.x() < topLeft.x() || topLeft.y() > lastRow)
			return false;
	}
	else
	{
		if(bottomRight.x() <= topLeft.x() || bottomRight.y() < topLeft.y() || topLeft.x() > lastCol)
			return false;
	}

	valueRole = getRole("value");
	labelRole = getRole("label");

	return true;
}

void DataSetView::fillDown()
{
	requestEditMode();

	QPoint	topLeft, bottomRight;
	int		valueRole = -1, labelRole = -1;

	if(!_gatherFill(topLeft, bottomRight, valueRole, labelRole, true))
		return;

	const int	nCols = bottomRight.x() - topLeft.x() + 1,
				nRows = bottomRight.y() - topLeft.y() + 1;

	std::vector<std::vector<QString>>	values(nCols, std::vector<QString>(nRows)),		//[col][row]
										labels(nCols, std::vector<QString>(nRows));
	std::vector<boolvec>				selected(nCols, boolvec(nRows, true));

	for(int c = topLeft.x(); c <= bottomRight.x(); c++)
	{
		const QString	topValue = _expandedModel->data(_expandedModel->index(topLeft.y(), c), valueRole).toString(),
						topLabel = _expandedModel->data(_expandedModel->index(topLeft.y(), c), labelRole).toString();

		for(int r = topLeft.y(); r <= bottomRight.y(); r++)
		{
			values	[c - topLeft.x()][r - topLeft.y()] = topValue;
			labels	[c - topLeft.x()][r - topLeft.y()] = topLabel;
		}
	}

	_expandedModel->pasteSpreadsheet(topLeft.y(), topLeft.x(), values, labels, {}, selected);
}

void DataSetView::fillRight()
{
	requestEditMode();

	QPoint	topLeft, bottomRight;
	int		valueRole = -1, labelRole = -1;

	if(!_gatherFill(topLeft, bottomRight, valueRole, labelRole, false))
		return;

	const int	nCols = bottomRight.x() - topLeft.x() + 1,
				nRows = bottomRight.y() - topLeft.y() + 1;

	std::vector<std::vector<QString>>	values(nCols, std::vector<QString>(nRows)),		//[col][row]
										labels(nCols, std::vector<QString>(nRows));
	std::vector<boolvec>				selected(nCols, boolvec(nRows, true));

	for(int r = topLeft.y(); r <= bottomRight.y(); r++)
	{
		const QString	leftValue = _expandedModel->data(_expandedModel->index(r, topLeft.x()), valueRole).toString(),
						leftLabel = _expandedModel->data(_expandedModel->index(r, topLeft.x()), labelRole).toString();

		for(int c = topLeft.x(); c <= bottomRight.x(); c++)
		{
			values	[c - topLeft.x()][r - topLeft.y()] = leftValue;
			labels	[c - topLeft.x()][r - topLeft.y()] = leftLabel;
		}
	}

	_expandedModel->pasteSpreadsheet(topLeft.y(), topLeft.x(), values, labels, {}, selected);
}

void DataSetView::resizeData(int rows, int columns)
{
	// Argument row and column of the resize method are indices
	_expandedModel->resize(rows - 1, columns - 1, false, tr("Resize data to %1 rows and %2 columns").arg(rows).arg(columns));
}

void DataSetView::persistColumnWidth(int column, int width)
{
	Column * col = _expandedModel->columnShownAt(column);
	if(col)
		col->setDisplayWidth(width);
}

void DataSetView::ensureVirtualAreaForCurrentCell()
{
	_expandedModel->ensureVirtualAreaAround(currentRow(), currentCol());
}

void DataSetView::ensureVirtualAreaForViewport()
{
	if(!expandDataSet() || _dataRowsMaxHeight <= 0 || _dataColsMaxWidth.empty() || _colXPositions.empty())
		return;

	//The last row/column the viewport reaches: growing the blank area here is what makes
	//scrolling past the end of the data feel endless.
	const int lastRow = int((_viewportY + _viewportH) / _dataRowsMaxHeight) - 1;

	int lastCol = 0;
	const double viewportRight = _viewportX + _viewportW;
	for(size_t col = 0; col < _dataColsMaxWidth.size(); col++)
		if(_colXPositions[col] <= viewportRight)
			lastCol = int(col);

	_expandedModel->ensureVirtualAreaAround(std::max(0, lastRow), lastCol);
}

