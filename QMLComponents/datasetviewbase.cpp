#include "datasetviewbase.h"

#include <QSGFlatColorMaterial>
#include <QSGGeometry>
#include <QSGNode>
#include "timers.h"
#include "log.h"
#include "preferencesmodelbase.h"
#include "jasptheme.h"
#include <QScreen>
#include <iostream>
#include <QGuiApplication>
#include <QClipboard>
#include "utils.h"
#include "emptyvalues.h"
#include <QAccessible>
#include "undostack.h"
#include "dataenums.h"
#include "datasettablemodel.h"
#include "sorteddata.h"
#include "qutils.h"
#include <QKeyEvent>
#include <QTimer>
#include <QQuickWindow>
#include <QLocale>
#include <algorithm>
#include <utility>


DataSetViewBase::DataSetViewBase(QQuickItem *parent)
	: QQuickItem (parent)
	, _selectionModel(new QItemSelectionModel(nullptr, this))
{
	setFlag(QQuickItem::ItemHasContents);
	//setFlag(QQuickItem::ItemIsFocusScope);
	//Focus: the data view QML gives this item `focus: true` (JASPDataView.qml) so it owns the keyboard
	//and all navigation/editing keys are handled here in C++. Other DataSetViewBase users (plot editor) stay unfocused.

	_material.setColor(Qt::gray);
	
	_delayViewportChangedTimer = new QTimer(this);
	_delayViewportChangedTimer->setInterval(0);
	_delayViewportChangedTimer->setSingleShot(true);
	
	_resetLessTimer = new QTimer(this);
	_resetLessTimer->setInterval(100);
	_resetLessTimer->setSingleShot(true);
	
	

	connect(this,						&DataSetViewBase::parentChanged,					this, &DataSetViewBase::myParentChanged);
	
	connect(this,						&DataSetViewBase::viewportXChanged,					this, &DataSetViewBase::viewportChangedDelayed);
	connect(this,						&DataSetViewBase::viewportYChanged,					this, &DataSetViewBase::viewportChangedDelayed);
	connect(this,						&DataSetViewBase::viewportWChanged,					this, &DataSetViewBase::viewportChangedDelayed);
	connect(this,						&DataSetViewBase::viewportHChanged,					this, &DataSetViewBase::viewportChangedDelayed);
	connect(_delayViewportChangedTimer, &QTimer::timeout,									this, &DataSetViewBase::viewportChanged);
	connect(_resetLessTimer,			&QTimer::timeout,									this, &DataSetViewBase::modelWasReset);

	connect(this,						&DataSetViewBase::itemDelegateChanged,				this, &DataSetViewBase::reloadTextItems);
	connect(this,						&DataSetViewBase::rowNumberDelegateChanged,			this, &DataSetViewBase::reloadRowNumbers);
	connect(this,						&DataSetViewBase::columnHeaderDelegateChanged,		this, &DataSetViewBase::reloadColumnHeaders);

	connect(this,						&DataSetViewBase::itemHorizontalPaddingChanged,		this, &DataSetViewBase::calculateCellSizes);
	connect(this,						&DataSetViewBase::itemVerticalPaddingChanged,		this, &DataSetViewBase::calculateCellSizes);
	connect(this,						&DataSetViewBase::extraColumnItemChanged,			this, &DataSetViewBase::calculateCellSizes);

	connect(this,						&DataSetViewBase::itemSizeChanged,					this, &DataSetViewBase::reloadTextItems);
	connect(this,						&DataSetViewBase::itemSizeChanged,					this, &DataSetViewBase::reloadRowNumbers);
	connect(this,						&DataSetViewBase::itemSizeChanged,					this, &DataSetViewBase::reloadColumnHeaders);
	
	connect(this,						&DataSetViewBase::selectionChanged,					this, &DataSetViewBase::selectionMinChanged);
	connect(this,						&DataSetViewBase::selectionChanged,					this, &DataSetViewBase::selectionMaxChanged);
	
	connect(PreferencesModelBase::preferences(), &PreferencesModelBase::uiScaleChanged,		this, &DataSetViewBase::resetItems,				Qt::QueuedConnection);
	connect(PreferencesModelBase::preferences(), &PreferencesModelBase::interfaceFontChanged,this, &DataSetViewBase::resetItems,			Qt::QueuedConnection);

	connect(_selectionModel,			&QItemSelectionModel::selectionChanged,				this, [this]()
	{
		updateSelectionCache();
		emit selectionChanged();
	});
	
	connect(this,						&QQuickItem::visibleChanged,						this, [this](){ if(isVisible()) modelWasReset(); }, Qt::QueuedConnection);

	setZ(10);
	
}

void DataSetViewBase::setModel(QAbstractItemModel * model)
{
	_model = model;

	if (model)
	{
		setRolenames();
		connect(model,				&QAbstractItemModel::modelReset,				this, &DataSetViewBase::modelWasReset				);
		connect(model,				&QAbstractItemModel::dataChanged,				this, &DataSetViewBase::modelDataChanged			);
		connect(model,				&QAbstractItemModel::headerDataChanged,			this, &DataSetViewBase::modelHeaderDataChanged		);
		connect(model,				&QAbstractItemModel::modelAboutToBeReset,		this, &DataSetViewBase::modelAboutToBeReset			);
		//A layout change (e.g. QSortFilterProxyModel::sort reordering the rows) shifts every cell, so the
		//cached items/lines are all stale: treat it like a reset and rebuild the viewport.
		connect(model,				&QAbstractItemModel::layoutAboutToBeChanged,	this, &DataSetViewBase::modelAboutToBeReset			);
		connect(model,				&QAbstractItemModel::layoutChanged,				this, [this](){ _resetLessTimer->start(); }			, Qt::QueuedConnection);

		//A direct modelReset means the source dataset itself changed (or was reloaded): column indexes
		//no longer refer to the columns the in-session width overrides were dragged on. Row/col inserts
		//go through the resetLessTimer instead and must keep them. NB: the selection is NOT cleared
		//here - a refresh() also resets (mode switch, filter switch), and a mode switch happens
		//INSIDE an action that is about to use the selection (dataModeRequested). The dataset swap
		//clears it instead - see DataSetView's shownDataSetChanged connection.
		connect(model,				&QAbstractItemModel::modelReset,				this, [this](){ _colWidthOverrides.clear(); }		);

		connect(model,				&QAbstractItemModel::columnsAboutToBeInserted,	this, &DataSetViewBase::columnsAboutToBeInserted	);
		connect(model,				&QAbstractItemModel::columnsAboutToBeRemoved,	this, &DataSetViewBase::columnsAboutToBeRemoved		);
		connect(model,				&QAbstractItemModel::rowsAboutToBeInserted,		this, &DataSetViewBase::rowsAboutToBeInserted		);
		connect(model,				&QAbstractItemModel::rowsAboutToBeRemoved,		this, &DataSetViewBase::rowsAboutToBeRemoved		);
		connect(model,				&QAbstractItemModel::columnsInserted,			this, &DataSetViewBase::columnsInserted,			Qt::QueuedConnection);
		connect(model,				&QAbstractItemModel::columnsRemoved,			this, &DataSetViewBase::columnsRemoved,				Qt::QueuedConnection);
		connect(model,				&QAbstractItemModel::rowsInserted,				this, &DataSetViewBase::rowsInserted,				Qt::QueuedConnection);
		connect(model,				&QAbstractItemModel::rowsRemoved,				this, &DataSetViewBase::rowsRemoved,				Qt::QueuedConnection);

		//The values of the selected cells can change without another selection
		connect(model,				&QAbstractItemModel::dataChanged,				this, &DataSetViewBase::queueSelectionStats			);
		connect(model,				&QAbstractItemModel::modelReset,				this, &DataSetViewBase::queueSelectionStats			);
		connect(model,				&QAbstractItemModel::layoutChanged,				this, &DataSetViewBase::queueSelectionStats			);
		connect(model,				&QAbstractItemModel::columnsRemoved,			this, &DataSetViewBase::queueSelectionStats			);
		connect(model,				&QAbstractItemModel::rowsRemoved,				this, &DataSetViewBase::queueSelectionStats			);
		
		
		_selectionModel->setModel(model);
		emit selectionModelChanged(); //Or maybe it hasn't?
		
		setRowNumberWidth(getRowHeaderSize().width());

		//recalculateCellSizes = true;
		calculateCellSizes();
		update();

		emit modelChanged();
	}
}

void DataSetViewBase::setRolenames()
{
	_roleNameToRole.clear();

	auto roleNames = _model->roleNames();

	for(const auto & rn : roleNames.keys())
		_roleNameToRole[roleNames[rn].toStdString()] = rn;
}

int DataSetViewBase::getRole(const std::string &roleName) const
{
	auto it = _roleNameToRole.find(roleName);
	if (it == _roleNameToRole.end())
		return -1;
	else
		return it->second;
}


QSizeF DataSetViewBase::getColumnSize(int col)
{
	JASPTIMER_SCOPE(DataSetViewBase::getColumnSize);
	
	//A user-dragged width wins, either the in-session one or the one persisted on the column.
	//Explicit overrides ignore the global maxColWidth cap on purpose.
	int		totalWidth = -1;
	auto	localOverride = _colWidthOverrides.find(col);
	
	if(localOverride != _colWidthOverrides.end())
		totalWidth = localOverride->second;
	else
	{
		QVariant overrideVar = _model->headerData(col, Qt::Orientation::Horizontal, getRole("columnWidthOverride"));
		
		if(!overrideVar.isNull() && overrideVar.toInt() > 0)
			totalWidth = overrideVar.toInt();
	}
	
	QSizeF colSize;
	
	if(totalWidth > 0)
		colSize = QSizeF(totalWidth - _itemHorizontalPadding * 2, getTextSize("??????").height());
	else
	{
		QVariant maxColStringVar = _model->headerData(col, Qt::Orientation::Horizontal, getRole("maxColString"));
		
		if(!maxColStringVar.isNull())
			colSize = getTextSize(maxColStringVar.toString());
		else
		{
			JASPTIMER_SCOPE(DataSetViewBase::getColumnSize fallback);
			
			QVariant columnWidthFallbackVar = _model->headerData(col, Qt::Orientation::Horizontal, getRole("columnWidthFallback"));

			colSize = getTextSize("??????");

			if(!columnWidthFallbackVar.isNull())
				colSize.setWidth(columnWidthFallbackVar.toFloat() - itemHorizontalPadding() * 2);
		}
	}
	
	return  QSizeF(_maxColWidth <= 0 || totalWidth > 0 ? colSize.width() : std::min(colSize.width(), double(_maxColWidth)), colSize.height());
}

QSizeF DataSetViewBase::getRowHeaderSize()
{
	JASPTIMER_SCOPE(DataSetViewBase::getRowHeaderSize);
	
	QString text = _model->headerData(0, Qt::Orientation::Vertical, getRole("maxRowHeaderString")).toString();

	return getTextSize(text);
}

void DataSetViewBase::clearCaches()
{
	JASPTIMER_SCOPE(DataSetViewBase::clearCaches);
	Log::log() << "DataSetViewBase::clearCaches\n" << std::flush;
	
	for(auto storage : {_textItemStorage, _rowNumberStorage, _columnHeaderStorage})
		while(storage.size() > 0)
		{
			const ItemContextualized * ic = storage.top();
			storage.pop();
			delete ic;
		}
	
	_textItemStorage		= {};
	_rowNumberStorage		= {};
	_columnHeaderStorage	= {};
}

void DataSetViewBase::modelDataChanged(const QModelIndex &topLeft, const QModelIndex &bottomRight, const QVector<int> &roles)
{
	if(!isVisible())
		return;
	
	const int	colMin = std::max(0,							topLeft.column()),
				rowMin = std::max(0,							topLeft.row()),
				rowMax = std::min(_model->rowCount() - 1,		bottomRight.row());	//bottomRight is inclusive

	int		colMax = std::min(_model->columnCount() - 1,	bottomRight.column());

	//A dataChanged can arrive for columns the view does not know yet: the model grew columns, but
	//the queued columnsInserted handling has not rebuilt the cell sizes yet (a new column's
	//setType -> columnRefreshed fires synchronously during the very operation that inserts it).
	//Cells in such columns are recreated with fresh data by that pending rebuild, so there is
	//nothing to update in place here - clamp to what the view has laid out so far.
	colMax = std::min(colMax, int(_cellSizes.size()) - 1);

	if(colMin > colMax)
		return;

	//A change that also changes the column's (auto-)size needs a full recalculation, and so does a
	//change in roles a cell cannot reflect in place (the per-cell grid lines, the column type, ...).
	//The text-ish roles the cell renderer consumes are updated in place: live items get exactly the
	//styling a recreated item would get, and the per-cell caches are dropped for the changed cells so
	//pooled items recreate from the model instead of from stale copies. This used to be an
	//unconditional full rebuild for the cached (data) view, which made every edit needlessly
	//expensive; with the proxy-stack fixed (it now forwards layout changes safely) incremental
	//updates are trustworthy again.
	QSizeF calcSize = getColumnSize(colMin);

	const bool	widthChanged	= int(_cellSizes[size_t(colMin)].width() * 10) != int(calcSize.width() * 10);
	const bool	updatesInPlace	= roles.empty() //an empty roles vector means all roles changed (Qt convention)
								|| roles.contains(Qt::DisplayRole)
								|| roles.contains(getRole("value"))
								|| roles.contains(getRole("label"))
								|| roles.contains(getRole("shadowDisplay"))
								|| roles.contains(getRole("noSepaDisplay"))
								|| roles.contains(getRole("selected"));

	if (widthChanged || !updatesInPlace)
	{
		//While a press/drag is in flight, storing (hiding + unparenting) the pooled items would
		//cancel the mouse grab mid-gesture: a press that commits an edit widening its column would
		//kill the very drag it started (the AGENTS.md hidden-grabber quirk; resizeColumnLive works
		//around it the same way). Defer the rebuild to the release instead.
		if(_pressActive)
			_rebuildQueuedForPress = true;
		else
			calculateCellSizes();
	}
	else
	{
		//Both the per-cell caches and the live items only ever cover the viewport, so iterate over
		//those instead of over the (possibly huge) changed range.
		for(auto & [row, lineFlagsPerCol] : _storedLineFlags)
			if(row >= size_t(rowMin) && row <= size_t(rowMax))
				lineFlagsPerCol.erase(lineFlagsPerCol.lower_bound(colMin), lineFlagsPerCol.upper_bound(colMax));

		for(auto & [row, displayTextPerCol] : _storedDisplayText)
			if(row >= size_t(rowMin) && row <= size_t(rowMax))
				displayTextPerCol.erase(displayTextPerCol.lower_bound(colMin), displayTextPerCol.upper_bound(colMax));

		for(auto & [col, textItemsPerRow] : _cellTextItems)
		{
			if(col < colMin || col > colMax)
				continue;

			for(auto & [row, itemCon] : textItemsPerRow)
				if(row >= rowMin && row <= rowMax && itemCon)
					//Restyle with the same function a pooled recreation goes through, so an in-place
					//update is indistinguishable from a recreate.
					setStyleDataItem(itemCon->context, isFiltered(row, col), size_t(col), size_t(row));
		}
	}

	//Undo/redo of the cell being edited delivers its new value through dataChanged while the editor is
	//still up: restyle the editor from the model so it shows the undone/redone value. The tail reacts
	//only to the edited cell itself - a dataChanged elsewhere (even another cell's undo) must never yank
	//the editor to a different cell.
	if (editing() && topLeft == bottomRight && topLeft.row() == _prevEditRow && topLeft.column() == _prevEditCol)
		positionEditItem(topLeft.row(), topLeft.column());
}

void DataSetViewBase::modelHeaderDataChanged(Qt::Orientation, int, int)
{
	if(isVisible())
		calculateCellSizes();
}

void DataSetViewBase::modelAboutToBeReset()
{
	_storedLineFlags.clear();
	_storedDisplayText.clear();

	//A reset rebuilds everything anyway, and it ends any press/drag gesture implicitly: drop the
	//deferred-rebuild bookkeeping with it.
	_pressActive			= false;
	_rebuildQueuedForPress	= false;

	//The indices are about to shift under everything that points at a cell: an open editor would
	//be re-anchored at the shifted coordinates by the rebuild (and a commit from it would then
	//write into another row). Commit & close it now, while the indices are still the ones it was
	//opened on. Also reached for layout changes (a re-sort).
	clearEdit();

	//Also reached for layout changes (a re-sort): the match's row/column index would point at another cell
	clearFindMatch();
}

void DataSetViewBase::modelWasReset()
{
	Log::log() << "DataSetViewBase::modelWasReset()" << std::endl;
	if(isVisible())
		calculateCellSizes();

	//Keep the current cell inside the (possibly shrunk) model
	if(_model && _currentRow >= 0 && _currentCol >= 0 && _model->rowCount() > 0 && _model->columnCount() > 0)
	{
		int newRow = std::min(std::max(_currentRow, 0), _model->rowCount()	- 1),
			newCol = std::min(std::max(_currentCol, 0), _model->columnCount()	- 1);

		if(newRow != _currentRow || newCol != _currentCol)
		{
			_currentRow	= newRow;
			_currentCol	= newCol;
			emit currentCellChanged();
		}
	}
	
	/*QModelIndex startIndex	= _model->index(_selectionStart.y(),	_selectionStart.x()),
				endIndex	= _model->index(_selectionEnd.y(),		_selectionEnd.x());
	
	if(!endIndex.isValid())
	{
		if(!startIndex.isValid())
			_selectionModel->clear();
		else
			_selectionModel->select(startIndex, QItemSelectionModel::ClearAndSelect);
	}
	else
		_selectionModel->select(QItemSelection(startIndex, endIndex), QItemSelectionModel::ClearAndSelect);*/
}

void DataSetViewBase::resetItems()
{
	calculateCellSizesAndClear(true); //We clear storage because otherwise the wrong font/scaling gets remembered by the item
}

void DataSetViewBase::calculateCellSizesAndClear(bool clearStorage)
{
	JASPTIMER_SCOPE(DataSetViewBase::calculateCellSizes);

	
	_cellSizes.clear();
	_dataColsMaxWidth.clear();
	_storedLineFlags.clear();
	_storedDisplayText.clear();

	storeAllItems();
	
	//if(clearStorage)
	//	clearCaches();

	if(_model == nullptr) return;

	_cellSizes.resize(_model->columnCount());
	_colXPositions.resize(_model->columnCount());
	_cellTextItems.clear();

	for(int col=0; col<_model->columnCount(); col++)
		_cellSizes[col] = getColumnSize(col);

	_dataColsMaxWidth.resize(_model->columnCount());

	for(int col=0; col<_model->columnCount(); col++)
		_dataColsMaxWidth[col] = _cellSizes[col].width() + _itemHorizontalPadding * 2;

	setHeaderHeight(_model->columnCount() == 0 ? 0 : _cellSizes[0].height() + _itemVerticalPadding * 2);
	setRowNumberWidth(getRowHeaderSize().width());

	
	float w = _rowNumberMaxWidth;
	for(int col=0; col<_model->columnCount(); col++)
		w += _dataColsMaxWidth[col];

	float x = _rowNumberMaxWidth;

	for(int col=0; col<_model->columnCount(); col++)
	{
		_colXPositions[col] = x;
		x += _dataColsMaxWidth[col];
	}

	_dataWidth = w;

	qreal	newWidth	= (_extraColumnItem != nullptr && !expandDataSet() ? _dataRowsMaxHeight + 1 : 0 ) + _dataWidth,
			newHeight	= _dataRowsMaxHeight * (_model->rowCount() + 1);

	//Log::log() << "Settings WxH: " << newWidth << "X" << newHeight << std::endl;

	setWidth(	newWidth);
	setHeight(	newHeight);
	_recalculateCellSizes = false;

	//emit itemSizeChanged(); //This calls reloadTextItems, reloadRowNumbers and reloadColumnHeaders and those all call viewPortChanged. Which recreates them all every time if necessary... Nobody else seems to emit this signal anywhere so I dont see the point. Ill replace it with viewPortChanged

	viewportChangedDelayed();
}

void DataSetViewBase::viewportChangedDelayed()
{
    //_delayViewportChangedTimer->start();
    viewportChanged();
}

void DataSetViewBase::viewportChanged()
{
	if(_model == nullptr || _viewportX != _viewportX || _viewportY != _viewportY || _viewportW != _viewportW || _viewportH != _viewportH ) //only possible if they are NaN
		return;

	if(_dataColsMaxWidth.size() != _model->columnCount())
		return;

	JASPTIMER_RESUME(DataSetViewBase::viewportChanged);

#ifdef DATASETVIEW_DEBUG_VIEWPORT
	Log::log() << "viewportChanged!\n" <<std::flush;
#endif

	determineCurrentViewPortIndices();
    storeOutOfViewItems();
	
	if(_viewportW >= 0 && _viewportH >= 0)
	{
		buildNewLinesAndCreateNewItems();
		update();
	}

	_previousViewportColMin = _currentViewportColMin;
	_previousViewportColMax = _currentViewportColMax;
	_previousViewportRowMin = _currentViewportRowMin;
	_previousViewportRowMax = _currentViewportRowMax;

	JASPTIMER_STOP(DataSetViewBase::viewportChanged);
}


void DataSetViewBase::determineCurrentViewPortIndices()
{
	JASPTIMER_RESUME(DataSetViewBase::determineCurrentViewPortIndices);
	QVector2D leftTop(_viewportX, _viewportY);
	QVector2D viewSize(_viewportW, _viewportH);
	QVector2D rightBottom(leftTop + viewSize);

	_currentViewportColMax = -1;
	_currentViewportColMin = -1;

	float cumulative = 0;
	for(int col=0; col<_model->columnCount() && _currentViewportColMax == -1; col++)
	{
		if(_currentViewportColMax == -1 && cumulative > rightBottom.x())						_currentViewportColMax = col;

		float prevCum = cumulative;
		cumulative += _dataColsMaxWidth[col];

		if(_currentViewportColMin == -1 && cumulative > leftTop.x() && prevCum < leftTop.x())	_currentViewportColMin = col;
	}

	if(_currentViewportColMax == -1)
		_currentViewportColMax = _model->columnCount();

    _currentViewportColMin = std::max(0, std::min(_model->columnCount(),	_currentViewportColMin							- _viewportMargin));
    _currentViewportColMax = std::max(0, std::min(_model->columnCount(),	_currentViewportColMax							+ _viewportMargin));

	_currentViewportRowMin = _dataRowsMaxHeight == 0 ? 0 : std::max(0, std::min(_model->rowCount(),		qRound(leftTop.y()		/ _dataRowsMaxHeight)	- (1 + _viewportMargin)));
	_currentViewportRowMax = _dataRowsMaxHeight == 0 ? 0 : std::max(0, std::min(_model->rowCount(),		qRound(rightBottom.y()	/ _dataRowsMaxHeight)	+ (1 + _viewportMargin)));

#ifdef DATASETVIEW_DEBUG_VIEWPORT
	Log::log() << "viewport X: " << _viewportX << " Y: " << _viewportY << " W: " << _viewportW << " H: " << _viewportH <<  std::endl;
	Log::log() << "_previousViewport\tColMin: " << _previousViewportColMin << "\tColMax: " << _previousViewportColMax << "\tRowMin: " << _previousViewportRowMin << "\tRowMax: " << _previousViewportRowMax << "\n";
	Log::log() << "_currentViewport\tColMin: "  << _currentViewportColMin  << "\tColMax: " << _currentViewportColMax  << "\tRowMin: " << _currentViewportRowMin  << "\tRowMax: " << _currentViewportRowMax  << "\n" << std::flush;
#endif
	JASPTIMER_STOP(DataSetViewBase::determineCurrentViewPortIndices);
}

void DataSetViewBase::storeOutOfViewItems(bool all)
{
	JASPTIMER_SCOPE(DataSetViewBase::storeOutOfViewItems);

    {
		ItemCxsByColRow cleanList;

        for(auto & subVec : _cellTextItems)
        {
            for(auto & intTextItem : subVec.second)
            {
                if(intTextItem.second)
                {
                    int col = subVec.first,
                        row = intTextItem.first;

                    if(all || col < _currentViewportColMin || col > _currentViewportColMax || row < _currentViewportRowMin || row > _currentViewportRowMax)
                    {
                        intTextItem.second->item->setVisible(false);
						intTextItem.second->item->setParentItem(nullptr);

                        if (_cacheItems)		_textItemStorage.push(intTextItem.second);
                        else					delete intTextItem.second;
                    }
                    else
                    {
                        cleanList[col][row] = intTextItem.second;
                    }
                }
            }
        }

       _cellTextItems = cleanList;
    }

    {
		ItemCxsByIndex cleanList;

        for(auto & intItem : _columnHeaderItems)
        {
            int col = intItem.first;

            if(all || col < _currentViewportColMin || col > _currentViewportColMax)
            {
                intItem.second->item->setVisible(false);
				intItem.second->item->setParentItem(nullptr);

                if (_cacheItems)		_columnHeaderStorage.push(intItem.second);
                else					delete intItem.second;
            }
            else
                cleanList[col]  = intItem.second;
        }

        _columnHeaderItems = cleanList;
    }


    {
		ItemCxsByIndex cleanList;

        for(auto & intItem : _rowNumberItems)
        {
            int row = intItem.first;

            if(all || row < _currentViewportRowMin || row > _currentViewportRowMax)
            {
                intItem.second->item->setVisible(false);
				intItem.second->item->setParentItem(nullptr);

                if (_cacheItems)		_rowNumberStorage.push(intItem.second);
                else					delete intItem.second;
            }
            else
                cleanList[row] = intItem.second;
        }

        _rowNumberItems = cleanList;
    }
}

void DataSetViewBase::addLine(float x0, float y0, float x1, float y1)
{
	if(_lines.size() < _linesActualSize + 4)
		_lines.resize(_lines.size() + 64);

	//_linesActualSize must always be a multiple of 4 because:
	_lines[_linesActualSize++] = x0;
	_lines[_linesActualSize++] = y0;
	_lines[_linesActualSize++] = x1;
	_lines[_linesActualSize++] = y1;
}

QSizeF DataSetViewBase::getTextSize(const QString & text) const
{
	return JaspTheme::fontMetrics().size(Qt::TextSingleLine, text);
}

void DataSetViewBase::buildNewLinesAndCreateNewItems()
{
	JASPTIMER_RESUME(DataSetViewBase::buildNewLinesAndCreateNewItems);

	if(_currentViewportColMax == -1 ||  _currentViewportColMin == -1 || _currentViewportRowMax == -1 || _currentViewportRowMin == -1)
		return;

#ifdef ADD_LINES_PLEASE
	_linesActualSize = 0;
	size_t expectedLinesSize = (_currentViewportColMax - _currentViewportColMin) * (_currentViewportRowMax - _currentViewportRowMin) * 4 * 2;
	if(_lines.size() < expectedLinesSize)
		_lines.resize(expectedLinesSize);
#endif

	//and now we should create some new ones!

	float	maxXForVerticalLine	= _viewportX + _viewportW - extraColumnWidth(), //To avoid seeing lines through add computed column button
			maxYForVerticalLine = _viewportY + _dataRowsMaxHeight;

	JASPTIMER_RESUME(DataSetViewBase::buildNewLinesAndCreateNewItems_GRID);

	for(int col=_currentViewportColMin; col<_currentViewportColMax; col++)
		for(int row=_currentViewportRowMin; row<_currentViewportRowMax; row++)
		{
			float	pos0x(				_colXPositions[col]		),
					pos0y((1 + row) *	_dataRowsMaxHeight		),
					pos1x(pos0x +		_dataColsMaxWidth[col]	),
					pos1y((2 + row) *	_dataRowsMaxHeight		);

			JASPTIMER_RESUME(DataSetViewBase::buildNewLinesAndCreateNewItems_GRID_DATA);
			if(_storedLineFlags.count(row) == 0 || _storedLineFlags[row].count(col) == 0)
				_storedLineFlags[row][col] = static_cast<unsigned char>(_model->data(_model->index(row, col), getRole("lines")).toInt());
			unsigned char lineFlags = _storedLineFlags[row][col];
			JASPTIMER_STOP(DataSetViewBase::buildNewLinesAndCreateNewItems_GRID_DATA);

			/*
			 *			---------- up ----------
			 *			|left|            |right|
			 *			--------- down ---------
			 */
			bool	left	= (lineFlags & 1) > 0	&& pos0x  > _rowNumberMaxWidth + _viewportX,
					right	= (lineFlags & 2) > 0	&& pos1x  > _rowNumberMaxWidth + _viewportX,
					up		= (lineFlags & 4) > 0	&& pos0y  > _dataRowsMaxHeight + _viewportY,
					down	= (lineFlags & 8) > 0	&& pos1y  > _dataRowsMaxHeight + _viewportY;

#ifdef SHOW_ITEMS_PLEASE
			if(!(editing() && row == _prevEditRow && col == _prevEditCol))
				createTextItem(row, col);
#endif


#ifdef ADD_LINES_PLEASE
			if(up)		addLine(pos1x, pos0y, pos0x, pos0y);
			if(down)	addLine(pos0x, pos1y, pos1x, pos1y);


			if(left)
			{
				if(pos0x > maxXForVerticalLine)	addLine(pos0x, std::max(pos1y, maxYForVerticalLine),	pos0x, std::max(pos0y, maxYForVerticalLine));
				else							addLine(pos0x, pos1y,									pos0x, pos0y);
			}

			if(right)
			{
				if(pos1x > maxXForVerticalLine) addLine(pos1x, std::max(pos0y, maxYForVerticalLine),	pos1x, std::max(pos1y, maxYForVerticalLine));
				else							addLine(pos1x, pos0y,									pos1x, pos1y);
			}
#endif
		}

	JASPTIMER_STOP(DataSetViewBase::buildNewLinesAndCreateNewItems_GRID);

#ifdef ADD_LINES_PLEASE
	addLine(_viewportX ,					_viewportY,							_viewportX ,					_viewportY + _viewportH);
	addLine(_viewportX + _rowNumberMaxWidth,	_viewportY,							_viewportX + _rowNumberMaxWidth,	_viewportY + _viewportH);

	addLine(_viewportX,							_viewportY ,					_viewportX + _viewportW,			_viewportY);
	addLine(_viewportX,							_viewportY + _dataRowsMaxHeight,	_viewportX + _viewportW,			_viewportY + _dataRowsMaxHeight);

	//if(_extraColumnItem != nullptr && !expandDataSet())
	//{
	//	addLine(_viewportX + _viewportW - extraColumnWidth(),	_viewportY,		_viewportX + _viewportW - extraColumnWidth(),	_viewportY + _dataRowsMaxHeight);
	//	addLine(_viewportX + _viewportW,						_viewportY,		_viewportX + _viewportW,						_viewportY + _dataRowsMaxHeight);
	//}z
#endif

	for(int row=_currentViewportRowMin; row<_currentViewportRowMax; row++)
	{
		if(createRowNumber(row))
		{

#ifdef ADD_LINES_PLEASE
			float	pos0x(_viewportX),
					pos0y((1 + row) * _dataRowsMaxHeight),
					pos1x(_viewportX + _rowNumberMaxWidth),
					pos1y((2 + row) * _dataRowsMaxHeight);

			if(pos0y > _dataRowsMaxHeight + _viewportY)
				addLine(pos0x, pos0y, pos1x, pos0y);


			if(row == _model->rowCount() - 1 && pos1y > _dataRowsMaxHeight + _viewportY)
				addLine(pos0x, pos1y, pos1x, pos1y);
#endif
		}
	}

	for(int col=_currentViewportColMin; col<_currentViewportColMax; col++)
	{

		createColumnHeader(col);

#ifdef ADD_LINES_PLEASE
		float	pos0x(_colXPositions[col]),
				pos0y(_viewportY),
				pos1x(pos0x + _dataColsMaxWidth[col]),
				pos1y(pos0y + _dataRowsMaxHeight);

		if(pos0x  > _rowNumberMaxWidth + _viewportX && pos0x <= maxXForVerticalLine)
			addLine(pos0x, pos0y, pos0x, pos1y);


		if(col == _model->columnCount() - 1 && pos1x  > _rowNumberMaxWidth + _viewportX && pos1x <= maxXForVerticalLine)
			addLine(pos1x, pos0y, pos1x, pos1y);
		
		if(pos0x  > _rowNumberMaxWidth + _viewportX && pos1x > pos0x && pos1x <= maxXForVerticalLine)
		{
			addLine(pos0x, pos0y, pos1x, pos0y);
			addLine(pos0x, pos1y, pos1x, pos1y);
		}
		
#endif
	}

#ifdef ADD_LINES_PLEASE
	_linesWasChanged = true;
#endif

	createleftTopCorner();
	updateExtraColumnItem();

	if(editing())
		positionEditItem(_prevEditRow, _prevEditCol);
	else
		destroyEditItem();

	JASPTIMER_STOP(DataSetViewBase::buildNewLinesAndCreateNewItems);
}

void DataSetViewBase::iAmParent(QQuickItem * item)
{
	if(item->thread() != QThread::currentThread())
		item->moveToThread(QThread::currentThread());
	item->setParent(this);
	item->setParentItem(this);
}

QQuickItem * DataSetViewBase::createTextItem(int row, int col)
{
	JASPTIMER_RESUME(DataSetViewBase::createTextItem);

#ifdef DATASETVIEW_DEBUG_CREATION
	Log::log() << "createTextItem(\t"<<row<<",\t"<<col<<") called!\titemStore contains #"<< _textItemStorage.size() << "\n" << std::flush;
#endif

	if((_cellTextItems.count(col) == 0 && _cellTextItems[col].count(row) == 0) || _cellTextItems[col][row] == nullptr)
	{

		if(_itemDelegate == nullptr)
		{
			_itemDelegate = new QQmlComponent(qmlEngine(this));
			_itemDelegate->setData("import QtQuick \nText { text: itemText; color: itemActive ? 'black' : 'grey'; verticalAlignment: Text.AlignVCenter; }", QUrl());

			emit itemDelegateChanged();
		}

		QQuickItem			* textItem	= nullptr;
		ItemContextualized	* itemCon	= nullptr;

		bool active = isFiltered(row, col);

		if(_textItemStorage.size() > 0)
		{
			JASPTIMER_RESUME(DataSetViewBase::createTextItem textItemStorage has something);
#ifdef DATASETVIEW_DEBUG_CREATION
			Log::log() << "createTextItem("<<row<<", "<<col<<") from storage!\n" << std::flush;
#endif
			itemCon = _textItemStorage.top();
			textItem = itemCon->item;
			iAmParent(textItem);
			
			_textItemStorage.pop();
			setStyleDataItem(itemCon->context, active, col, row);
			JASPTIMER_STOP(DataSetViewBase::createTextItem textItemStorage has something);
		}
		else
		{
			JASPTIMER_RESUME(DataSetViewBase::createTextItem textItemStorage has NOTHING);
#ifdef DATASETVIEW_DEBUG_CREATION
			Log::log() << "createTextItem("<<row<<", "<<col<<") ex nihilo!\n" << std::flush;
#endif
			QQmlIncubator localIncubator(QQmlIncubator::Synchronous);
			itemCon = new ItemContextualized(setStyleDataItem(nullptr, active, col, row));
			_itemDelegate->create(localIncubator, itemCon->context);

			if(localIncubator.isError())
				throw std::runtime_error("Something went wrong incubating an item delegate for tableview!");

			textItem = qobject_cast<QQuickItem*>(localIncubator.object());
			itemCon->item = textItem;
			iAmParent(textItem);
			

			JASPTIMER_STOP(DataSetViewBase::createTextItem textItemStorage has NOTHING);
		}

		JASPTIMER_RESUME(DataSetViewBase::createTextItem setValues);

		setTextItemInfo(row, col, textItem);

		_cellTextItems[col][row] = itemCon;
		

		JASPTIMER_STOP(DataSetViewBase::createTextItem setValues);
	}

	JASPTIMER_STOP(DataSetViewBase::createTextItem);

	return _cellTextItems[col][row]->item;
}

void DataSetViewBase::setTextItemInfo(int row, int col, QQuickItem * textItem)
{
	JASPTIMER_SCOPE(DataSetViewBase::setTextItemInfo);
	
	double	desiredX = _colXPositions.size()	> col ? _colXPositions[col]		: 0,
			desiredW = _dataColsMaxWidth.size() > col ? _dataColsMaxWidth[col]	: 0;

	textItem->setHeight(_dataRowsMaxHeight		- (2 * _itemVerticalPadding));
	textItem->setWidth(desiredW					- (2 * _itemHorizontalPadding));

	textItem->setX(desiredX							+ _itemHorizontalPadding);
	textItem->setY(((row + 1) * _dataRowsMaxHeight)	+ _itemVerticalPadding);

	textItem->setZ(-4.5);
	textItem->setVisible(true);
	iAmParent(textItem);
}

void DataSetViewBase::storeTextItem(int row, int col, bool cleanUp)
{
	if((_cellTextItems.count(col) == 0 && _cellTextItems[col].count(row) == 0) || _cellTextItems[col][row] == nullptr) return;

#ifdef DATASETVIEW_DEBUG_CREATION
	Log::log() << "storeTextItem("<<row<<", "<<col<<") in storage!\n" << std::flush;
#endif

	JASPTIMER_RESUME(DataSetViewBase::storeTextItem);

	ItemContextualized * textItem = _cellTextItems[col][row];
	_cellTextItems[col][row] = nullptr;

	if(cleanUp)
	{
		_cellTextItems[col].erase(row);

		if(_cellTextItems[col].size() == 0)
			_cellTextItems.erase(col);
	}

	textItem->item->setFocus(		false);
	textItem->item->setVisible(		false);
	textItem->item->setParentItem(	nullptr);

	if (_cacheItems)		_textItemStorage.push(textItem);
	else					delete textItem;

	JASPTIMER_STOP(DataSetViewBase::storeTextItem);
}



QQuickItem * DataSetViewBase::createRowNumber(int row)
{
	//Log::log() << "createRowNumber("<<row<<") called!\n" << std::flush;

	if(rowNumberWidth() == 0)
		return nullptr;

	if(_rowNumberDelegate == nullptr)
	{
		_rowNumberDelegate = new QQmlComponent(qmlEngine(this));
		_rowNumberDelegate->setData("import QtQuick \nItem {\n"
			"Rectangle	{ color: jaspTheme.uiBackground;	anchors.fill: parent }\n"
			"Text		{ text: rowNumber; anchors.centerIn: parent; color: jaspTheme.textEnabled; }\n"
		"}", QUrl());

		emit rowNumberDelegateChanged();
	}

	QQuickItem * rowNumber = nullptr;
	ItemContextualized * itemCon = nullptr;

	if(_rowNumberItems.count(row) == 0  || _rowNumberItems[row] == nullptr)
	{
		if(_rowNumberStorage.size() > 0)
		{
#ifdef DATASETVIEW_DEBUG_CREATION
			Log::log() << "createRowNumber("<<row<<") from storage!\n" << std::flush;
#endif
			 itemCon = _rowNumberStorage.top();
			_rowNumberStorage.pop();
			rowNumber = itemCon->item;
			iAmParent(rowNumber);

			setStyleDataRowNumber(itemCon->context,
								  _model->headerData(row, Qt::Orientation::Vertical).toString(),
								  row);
		}
		else
		{
#ifdef DATASETVIEW_DEBUG_CREATION
			Log::log() << "createRowNumber("<<row<<") ex nihilo!\n" << std::flush;
#endif
			QQmlIncubator localIncubator(QQmlIncubator::Synchronous);
			itemCon = new ItemContextualized(setStyleDataRowNumber(nullptr,
																   _model->headerData(row, Qt::Orientation::Vertical).toString(),
																   row));

			_rowNumberDelegate->create(localIncubator, itemCon->context);
			rowNumber = qobject_cast<QQuickItem*>(localIncubator.object());
			itemCon->item = rowNumber;
			iAmParent(rowNumber);
		}

		//rowNumber->setProperty("text", QString::fromStdString(std::to_string(row + 1))); //Nobody wants zero-based rows...

		rowNumber->setHeight(_dataRowsMaxHeight	- 2);
		rowNumber->setWidth(_rowNumberMaxWidth	- 2);

		rowNumber->setVisible(true);

		_rowNumberItems[row] = itemCon;
	}
	else
		rowNumber = _rowNumberItems[row]->item;

	rowNumber->setX(1 + _viewportX);
	rowNumber->setY(1 + _dataRowsMaxHeight * (1 + row));
	rowNumber->setZ(-4);
	
	

	return _rowNumberItems[row]->item;
}

void DataSetViewBase::storeRowNumber(int row)
{
	if(_rowNumberItems.count(row) == 0  || _rowNumberItems[row] == nullptr) return;

#ifdef DATASETVIEW_DEBUG_CREATION
	Log::log() << "storeRowNumber("<<row<<") in storage!\n" << std::flush;
#endif

	ItemContextualized * rowNumber = _rowNumberItems[row];
	_rowNumberItems[row] = nullptr;

	_rowNumberItems.erase(row);

	rowNumber->item->setVisible(false);
	rowNumber->item->setParentItem(nullptr);
	

	if (_cacheItems)		_rowNumberStorage.push(rowNumber);
	else					delete rowNumber;
}


QQuickItem * DataSetViewBase::createColumnHeader(int col)
{
	//Log::log() << "createColumnHeader("<<col<<") called!\n" << std::flush;

	if(_columnHeaderDelegate == nullptr)
	{
		_columnHeaderDelegate = new QQmlComponent(qmlEngine(this));
		_columnHeaderDelegate->setData("import QtQuick \nItem {\n"
			"Rectangle	{ color: jaspTheme.uiBackground;	anchors.fill: parent }\n"
			"Text		{ text: headerText; anchors.centerIn: parent; color: jaspTheme.textEnabled; }\n"
		"}", QUrl());

		emit columnHeaderDelegateChanged();
	}


	QQuickItem * columnHeader = nullptr;
	ItemContextualized * itemCon = nullptr;

	if(_columnHeaderItems.count(col) == 0  || _columnHeaderItems[col] == nullptr)
	{
		if(_columnHeaderStorage.size() > 0)
		{
#ifdef DATASETVIEW_DEBUG_CREATION
			Log::log() << "createColumnHeader("<<col<<") from storage!\n" << std::flush;
#endif
			itemCon = _columnHeaderStorage.top();
			_columnHeaderStorage.pop();
			columnHeader = itemCon->item;
			iAmParent(columnHeader);

			setStyleDataColumnHeader(itemCon->context,
									_model->headerData(col, Qt::Orientation::Horizontal).toString(),
									col,
									_model->headerData(col, Qt::Orientation::Horizontal, getRole("columnIsComputed")	).toBool(),
									_model->headerData(col, Qt::Orientation::Horizontal, getRole("computedColumnIsInvalidated")).toBool(),
									_model->headerData(col, Qt::Orientation::Horizontal, getRole("filter")				).toBool(),
									_model->headerData(col, Qt::Orientation::Horizontal, getRole("computedColumnError")	).toString(),
									_model->headerData(col, Qt::Orientation::Horizontal, getRole("columnType")			).toInt(),
									_model->headerData(col, Qt::Orientation::Horizontal, getRole("computedColumnType"	)	).toInt());
		}
		else
		{
#ifdef DATASETVIEW_DEBUG_CREATION
			Log::log() << "createColumnHeader("<<col<<") ex nihilo!\n" << std::flush;
#endif
			QQmlIncubator localIncubator(QQmlIncubator::Synchronous);
			itemCon = new ItemContextualized(setStyleDataColumnHeader(
												nullptr,
												_model->headerData(col, Qt::Orientation::Horizontal).toString(),
												col,
												_model->headerData(col, Qt::Orientation::Horizontal, getRole("columnIsComputed")	).toBool(),
												_model->headerData(col, Qt::Orientation::Horizontal, getRole("computedColumnIsInvalidated")).toBool(),
												_model->headerData(col, Qt::Orientation::Horizontal, getRole("filter")				).toBool(),
												_model->headerData(col, Qt::Orientation::Horizontal, getRole("computedColumnError")	).toString(),
												_model->headerData(col, Qt::Orientation::Horizontal, getRole("columnType")			).toInt(),
												_model->headerData(col, Qt::Orientation::Horizontal, getRole("computedColumnType")	).toInt()));

			_columnHeaderDelegate->create(localIncubator, itemCon->context);
			columnHeader = qobject_cast<QQuickItem*>(localIncubator.object());
			itemCon->item = columnHeader;
			iAmParent(columnHeader);
		}


		columnHeader->setHeight(_dataRowsMaxHeight		);
		columnHeader->setWidth(_dataColsMaxWidth[col]	);

		columnHeader->setVisible(true);

		_columnHeaderItems[col] = itemCon;
	}
	else
		columnHeader = _columnHeaderItems[col]->item;

	columnHeader->setX(_colXPositions[col]);
	columnHeader->setY(_viewportY);
	columnHeader->setZ(-4);

	return columnHeader;
}

void DataSetViewBase::storeColumnHeader(int col)
{
	if(_columnHeaderItems.count(col) == 0  || _columnHeaderItems[col] == nullptr) return;

#ifdef DATASETVIEW_DEBUG_CREATION
	Log::log() << "storeColumnHeader("<<col<<") in storage!\n" << std::flush;
#endif

	ItemContextualized * columnHeader = _columnHeaderItems[col];
	_columnHeaderItems[col] = nullptr;

	_columnHeaderItems.erase(col);

	columnHeader->item->setVisible(false);
	columnHeader->item->setParentItem(nullptr);

	if (_cacheItems)		_columnHeaderStorage.push(columnHeader);
	else					delete columnHeader;
}

QQuickItem * DataSetViewBase::createleftTopCorner()
{
	//Log::log() << "createleftTopCorner() called!\n" << std::flush;
	if(_leftTopItem == nullptr)
	{

		if(_leftTopCornerDelegate == nullptr)
		{
			_leftTopCornerDelegate = new QQmlComponent(qmlEngine(this));
			_leftTopCornerDelegate->setData("import QtQuick \nItem {}", QUrl());
		}

		QQmlIncubator localIncubator(QQmlIncubator::Synchronous);
		_leftTopCornerDelegate->create(localIncubator);
		_leftTopItem = qobject_cast<QQuickItem*>(localIncubator.object());

		iAmParent(_leftTopItem);


		_leftTopItem->setVisible(true);
	}

	_leftTopItem->setHeight(_dataRowsMaxHeight - 2);
	_leftTopItem->setWidth(_rowNumberMaxWidth  - 2);
	_leftTopItem->setX(_viewportX + 1);
	_leftTopItem->setY(_viewportY + 1);
	_leftTopItem->setZ(-3);

	return _leftTopItem;
}

void DataSetViewBase::updateExtraColumnItem()
{
	//Log::log() << "createleftTopCorner() called!\n" << std::flush;
	if(!_extraColumnItem)
		return;

	_extraColumnItem->setHeight(_dataRowsMaxHeight - 1);
	_extraColumnItem->setX(_viewportX + _viewportW - extraColumnWidth());
	_extraColumnItem->setY(1 + _viewportY);

	connect(_extraColumnItem, &QQuickItem::widthChanged, this, &DataSetViewBase::setExtraColumnX, Qt::UniqueConnection);
}

void DataSetViewBase::destroyEditItem(bool restoreItem)
{
	if(!_editItemContextual)
	{
		_prevEditRow = -1;
		_prevEditCol = -1;
		return;
	}

	Log::log() << "Destroying old edit item (row=" << _prevEditRow << ", col=" << _prevEditCol << ") and context" << std::endl;

	_editItemContextual->item		->setVisible(false);
	_editItemContextual->item		->deleteLater();
	_editItemContextual->item		= nullptr;

	_editItemContextual->context	->deleteLater();
	_editItemContextual->context	= nullptr;

	delete _editItemContextual;
	_editItemContextual				= nullptr;

	if(restoreItem && !(_prevEditRow == -1 || _prevEditCol == -1))
	{
		Log::log() << "Restoring text item for old edit item at " << _prevEditRow << ", " << _prevEditCol << std::endl;
		QQuickItem * item = createTextItem(_prevEditRow, _prevEditCol);

		size_t col=_prevEditCol, row=_prevEditRow;

		//A delay might help the focus problem? No it doesnt...
		//QTimer::singleShot(10, _cellTextItems[col][row]->item, [col, row, this](){ if (_cellTextItems.contains(col) && _cellTextItems[col].contains(row) && _cellTextItems[col][row]->item) _cellTextItems[col][row]->item->forceActiveFocus(); });

		//Log::log() << "Restored text item has _storedDisplayText[" << _prevEditRow << "][" << _prevEditCol << "]: '" << _storedDisplayText[_prevEditRow][_prevEditCol] << "'" << std::endl;
	}
	else
		Log::log() << "Not creating text item" << std::endl;


	_prevEditRow = -1;
	_prevEditCol = -1;
}

void DataSetViewBase::positionEditItem(int row, int col)
{
	if (row == -1 || col == -1)
		return;

	if(!_editDelegate)
	{
		_editDelegate = new QQmlComponent(qmlEngine(this));

		_editDelegate->setData(
"import QtQuick"																					"\n"
"TextInput { text: itemText; color: itemActive ? 'black' : 'grey'; verticalAlignment: Text.AlignVCenter; \n"
" onEditingFinished:					 dataview.commitEdit(rowIndex, columnIndex, text); "									"\n"
"}", QUrl());

		emit editDelegateChanged(_editDelegate);
	}

	bool			active		= isFiltered(row, col);

	if(_editItemContextual && !(_prevEditRow == row && _prevEditCol == col)) //remove previous edit item to avoid old values or broken bindings messing everything up. But only if it is in a different place than where we're at
		destroyEditItem();


	if(!_editItemContextual)
	{
		_cancellingEdit = false; //a new editor accepts commits again

		_editItemContextual = new ItemContextualized(setStyleDataItem(nullptr, active, col, row, false));
		//Log::log() << "Edit item has          _storedDisplayText[" << row << "][" << col << "]: '" << _storedDisplayText[row][col] << "'" << std::endl;

		//forceActiveFocus();

		Log::log() << "Destroying old text item (row=" << row << ", col=" << col << ") and creating edit item + context" << std::endl;
		storeTextItem(row, col, true);
		_prevEditRow = row; //Store info to recreate it later
		_prevEditCol = col;
		
		emit editCoordinatesChanged();

		QQmlIncubator localIncubator(QQmlIncubator::Synchronous);
		_editDelegate->create(localIncubator, _editItemContextual->context);

		if(localIncubator.isError())
			throw std::runtime_error("Something went wrong incubating an edit item delegate for tableview!");

		_editItemContextual->item = qobject_cast<QQuickItem*>(localIncubator.object());
		iAmParent(_editItemContextual->item);

		QMetaObject::invokeMethod(_editItemContextual->item, "focusEditor"); //no-op for delegates that do their own focus handling
	}
	else
	{
		//Log::log() << "repositioning current edit item (row=" << row << ", col=" << col << ")" << std::endl;
		setStyleDataItem(_editItemContextual->context, active, col, row, false);
		//Log::log() << "Edit item has          _storedDisplayText[" << row << "][" << col << "]: '" << _storedDisplayText[row][col] << "'" << std::endl;
	}

	setTextItemInfo(row, col, _editItemContextual->item); //Will set it visible

	QAccessibleEvent event(_editItemContextual->item, QAccessible::ObjectCreated);
	QAccessible::updateAccessibility(&event);
	//_editItemContextual->item->setFocus(true);

	if(col >= 0 && col < int(_dataColsMaxWidth.size()) && _dataRowsMaxHeight > 0)
		emit ensureRectVisible(_colXPositions[col], (row + 1) * _dataRowsMaxHeight, _dataColsMaxWidth[col], _dataRowsMaxHeight);
}

void DataSetViewBase::setExtraColumnX()
{
	_extraColumnItem->setX(_viewportX + _viewportW - extraColumnWidth());
}


bool DataSetViewBase::isSelected(int row, int col)
{
	return _selectionModel->isSelected(_model->index(row, col));
}


bool DataSetViewBase::relaxForSelectScroll()
{
	JASPTIMER_SCOPE(DataSetViewBase::relaxForSelectScroll);
	int64_t curMs = Utils::currentMillis();

	//Log::log() << "_selectScrollMs = " << _selectScrollMs << ", curMs = " << curMs << std::endl;

	if(curMs < _selectScrollMs)
		return false;

	_selectScrollMs = curMs + 100;
	return true;
}


void DataSetViewBase::pollSelectScroll(int row, int col)
{
	if(!relaxForSelectScroll())
		return;


	const int b = 3;

	//Log::log() << "DataSetViewBase::pollSelectScroll row=" << mouseIndex.row() << "col=" << mouseIndex.column() << std::endl;


	int		minMouseCol = col == -1 ? _currentViewportColMin :	col - b,
			maxMouseCol = col == -1 ? _currentViewportColMax :	col + b,
			minMouseRow = row == -1 ? _currentViewportRowMin :	row - b,
			maxMouseRow = row == -1 ? _currentViewportRowMax :	row + b;

	//A -1 dimension means "the mouse is not over that axis" (a row- or column-header drag): no
	//scrolling along it, the mouse position says nothing about where the user wants to go there.
	bool	maybeBudgeLeft	= col != -1 && minMouseCol <= 	_currentViewportColMin + _viewportMargin,
			maybeBudgeRight	= col != -1 && maxMouseCol >	_currentViewportColMax - _viewportMargin,
			maybeBudgeUp	= row != -1 && minMouseRow < 	_currentViewportRowMin + _viewportMargin,
			maybeBudgeDown	= row != -1 && maxMouseRow >=	_currentViewportRowMax - _viewportMargin;

			maybeBudgeLeft	= maybeBudgeLeft	&& (_currentViewportColMin > 0						|| 0						<	col);
			maybeBudgeUp	= maybeBudgeUp		&& (_currentViewportRowMin > 0						|| 0						<	row);
			maybeBudgeRight	= maybeBudgeRight	&& (_currentViewportColMax < _model->columnCount()	|| _model->columnCount()	>	col);
			maybeBudgeDown	= maybeBudgeDown	&& (_currentViewportRowMax < _model->rowCount()		|| _model->rowCount()		>	row);

	if(maybeBudgeLeft)	emit selectionBudgesLeft	();
	if(maybeBudgeUp)	emit selectionBudgesUp		();
	if(maybeBudgeRight) emit selectionBudgesRight	();
	if(maybeBudgeDown)	emit selectionBudgesDown	();
}






bool DataSetViewBase::clipBoardPasteIsCells() const
{
	QString clipboardStr = QGuiApplication::clipboard()->text();

	if (_lastJaspCopyIntoClipboard != clipboardStr)
		return clipboardStr.contains("\n");
	
	return !(_lastJaspCopyValues.size() == 1 && _lastJaspCopyValues[0].size() == 1);
}


void DataSetViewBase::selectAll()
{
	JASPTIMER_SCOPE(DataSetViewBase::selectAll);
	clearEdit();

	//Excel keeps the active cell as the anchor: Shift+Arrow after Ctrl+A extends from it, not from
	//the top-left corner (Ctrl+A does not move the current cell itself).
	_selectionAnchorRow	= std::max(_currentRow, 0);
	_selectionAnchorCol	= std::max(_currentCol, 0);

	_selectionModel->select(QItemSelection(_model->index(0, 0), _model->index(_model->rowCount()-1, _model->columnCount()-1)), QItemSelectionModel::Current | QItemSelectionModel::ClearAndSelect);
}

void DataSetViewBase::setCurrentCell(int row, int col, bool extend)
{
	if(!_model || _model->rowCount() == 0 || _model->columnCount() == 0)
		return;

	row = std::clamp(row, 0, _model->rowCount()		- 1);
	col = std::clamp(col, 0, _model->columnCount()	- 1);

	//Navigation commits & closes an open editor, exactly like select() does - except when the
	//navigation lands on the very cell being edited (a find wrapping back to it), which must not
	//kill the edit in progress under the user's hands. Without this, a find/go-to would leave the
	//editor open on a cell that is no longer the current one, and the grid would swallow every
	//key while _editing is true (keyPressEvent) - a wedged keyboard until a cell is clicked.
	if(row != _prevEditRow || col != _prevEditCol)
		clearEdit();

	bool moved = row != _currentRow || col != _currentCol;
	_currentRow	= row;
	_currentCol	= col;

	if(!extend || _selectionAnchorRow < 0 || _selectionAnchorCol < 0)
	{
		_selectionAnchorRow	= row;
		_selectionAnchorCol	= col;
		extend				= false;
	}

	QItemSelection selection;
	if(extend)
		selection = QItemSelection(	_model->index(std::min(_selectionAnchorRow, row), std::min(_selectionAnchorCol, col)),
									_model->index(std::max(_selectionAnchorRow, row), std::max(_selectionAnchorCol, col)));
	else
		selection = QItemSelection(_model->index(row, col), _model->index(row, col));

	_selectionModel->select(selection, QItemSelectionModel::ClearAndSelect);
	_selectionModel->setCurrentIndex(_model->index(row, col), QItemSelectionModel::Current);

	if(moved)
		emit currentCellChanged();

	ensureCurrentCellVisible();
}

void DataSetViewBase::moveCurrentCell(int dRow, int dCol, bool extend)
{
	if(!_model || _model->rowCount() == 0 || _model->columnCount() == 0)
		return;

	if(_currentRow < 0 || _currentCol < 0)
	{
		setCurrentCell(0, 0, false);
		return;
	}

	setCurrentCell(_currentRow + dRow, _currentCol + dCol, extend);
}

void DataSetViewBase::moveCurrentCellWrap(int direction)
{
	if(!_model || _model->rowCount() == 0 || _model->columnCount() == 0)
		return;

	if(_currentRow < 0 || _currentCol < 0)
	{
		setCurrentCell(0, 0, false);
		return;
	}

	int row	= _currentRow,
		col	= _currentCol + direction;

	if(col >= _model->columnCount())	{ col = 0;						row++;	}
	else if(col < 0)					{ col = _model->columnCount()-1; row--;	}

	row = std::clamp(row, 0, _model->rowCount() - 1);

	setCurrentCell(row, col, false);
}

void DataSetViewBase::jumpEdge(int dRow, int dCol, bool extend)
{
	if(!_model || _model->rowCount() == 0 || _model->columnCount() == 0)
		return;

	if(_currentRow < 0 || _currentCol < 0)
	{
		setCurrentCell(0, 0, false);
		return;
	}

	const int	maxR	= _model->rowCount()	- 1,
				maxC	= _model->columnCount()	- 1;

	int displayRole = getRole("noSepaDisplay");
	if(displayRole == -1)
		displayRole = Qt::DisplayRole;

	auto isEmpty = [&](int row, int col)
	{
		if(row < 0 || col < 0 || row > maxR || col > maxC)
			return true;

		QString cell = _model->data(_model->index(row, col), displayRole).toString();
		return cell.isEmpty() || cell == tq(EmptyValues::displayString());
	};

	int	nr	= _currentRow + dRow,
		nc	= _currentCol + dCol;

	if(!isEmpty(nr, nc)) //walk to the far end of the contiguous non-empty region
	{
		while(nr + dRow >= 0 && nr + dRow <= maxR && nc + dCol >= 0 && nc + dCol <= maxC && !isEmpty(nr + dRow, nc + dCol))
		{
			nr	+= dRow;
			nc	+= dCol;
		}
	}
	else //adjacent cell is empty: jump over the blank run to the next non-empty cell, if any
	{
		while(nr >= 0 && nr <= maxR && nc >= 0 && nc <= maxC && isEmpty(nr, nc))
		{
			nr	+= dRow;
			nc	+= dCol;
		}

		if(nr < 0 || nr > maxR || nc < 0 || nc > maxC || isEmpty(nr, nc))
			return; //nothing but blanks ahead, stay put
	}

	setCurrentCell(nr, nc, extend);
}

void DataSetViewBase::pageMoveCurrentCell(int direction, bool extend)
{
	if(_dataRowsMaxHeight <= 0)
		return;

	int rowsPerPage = std::max(1, int(_viewportH / _dataRowsMaxHeight) - 1);

	moveCurrentCell(direction * rowsPerPage, 0, extend);
}

void DataSetViewBase::startEditingCurrent()
{
	if(_currentRow < 0 || _currentCol < 0)
		return;

	edit(_currentRow, _currentCol);
}

void DataSetViewBase::typeIntoCurrentCell(const QString & text)
{
	if(_currentRow < 0 || _currentCol < 0 || !_model)
		return;

	//Fast typing: a second key can arrive before focus has moved to the editor, so append to it instead
	if(_editing && _editItemContextual && _editItemContextual->item)
	{
		QString currentText = _editItemContextual->item->property("text").toString();
		_editItemContextual->item->setProperty("text", currentText + text);
		return;
	}

	edit(_currentRow, _currentCol);

	if(_editItemContextual && _editItemContextual->item)
	{
		_editItemContextual->item->setProperty("keyPressed",	true);
		_editItemContextual->item->setProperty("isEditing",		true);
		_editItemContextual->item->setProperty("text",			text);
	}
}

void DataSetViewBase::handleEditKey(int key, int modifiers)
{
	if(!_editing || !_editItemContextual || !_editItemContextual->item)
		return;

	QQuickItem	*	editItem	= _editItemContextual->item;
	const bool		shift		= modifiers & Qt::ShiftModifier;

	auto commitAndMove = [&](int dRow, int dCol)
	{
		commitFromEditor();
		finishEdit(true);
		forceActiveFocus();
		moveCurrentCell(dRow, dCol, false);
	};

	auto commitAndWrap = [&](int direction)
	{
		commitFromEditor();
		finishEdit(true);
		forceActiveFocus();
		moveCurrentCellWrap(direction);
	};

	switch(key)
	{
	case Qt::Key_Escape:
		cancelEdit();
		break;

	case Qt::Key_Return:
	case Qt::Key_Enter:
		commitAndMove(shift ? -1 : 1, 0);
		break;

	case Qt::Key_Tab:
		commitAndWrap(1);
		break;

	case Qt::Key_Backtab:
		commitAndWrap(-1);
		break;

	case Qt::Key_Up:
		commitAndMove(-1, 0);
		break;

	case Qt::Key_Down:
		commitAndMove(1, 0);
		break;

	case Qt::Key_Left:
	{
		int cursorPosition = editItem->property("cursorPosition").toInt();
		if(cursorPosition <= 0)	commitAndMove(0, -1);
		else					editItem->setProperty("cursorPosition", cursorPosition - 1);
		break;
	}

	case Qt::Key_Right:
	{
		int	cursorPosition	= editItem->property("cursorPosition").toInt(),
			textLength		= editItem->property("text").toString().length();
		if(cursorPosition >= textLength)	commitAndMove(0, 1);
		else								editItem->setProperty("cursorPosition", cursorPosition + 1);
		break;
	}

	case Qt::Key_PageUp:
		commitFromEditor();
		finishEdit(true);
		forceActiveFocus();
		pageMoveCurrentCell(-1, false);
		break;

	case Qt::Key_PageDown:
		commitFromEditor();
		finishEdit(true);
		forceActiveFocus();
		pageMoveCurrentCell(1, false);
		break;

	default:
		break;
	}
}

void DataSetViewBase::cancelEdit()
{
	if(!_editing)
		return;

	_cancellingEdit = true; //the dying editor must not commit its text through editingFinished

	destroyEditItem(true);
	setEditing(false);

	//Excel: escape also collapses a multi-cell selection to the current cell
	if(_currentRow >= 0 && _currentCol >= 0 && selectionMin() != selectionMax())
		setCurrentCell(_currentRow, _currentCol, false);

	forceActiveFocus();
}

void DataSetViewBase::commitFromEditor()
{
	if(_editItemContextual && _editItemContextual->item)
		commitEdit(_prevEditRow, _prevEditCol, _editItemContextual->item->property("text"));
}

//From this many shown cells on, matchInfo stops counting and reports total = -1 (the find bar then
//degrades to found/not-found instead of stalling the UI on huge datasets).
static constexpr int64_t matchCountCellsTooMany = 5000000;

//Replace only the whole-word occurrences of searchText; partial ones (e.g. the "app" in
//"pineapple") stay untouched, like the find that found them. The word-border definition itself
//lives in qutils (isWholeWordOccurrence), shared with the data layer's Column::matchingRows.
static QString replaceWholeWordOccurrences(const QString & cell, const QString & searchText, const QString & replaceText, Qt::CaseSensitivity caseSensitivity)
{
	QString out;
	int from = 0;

	for(int pos = cell.indexOf(searchText, from, caseSensitivity); pos >= 0; )
	{
		const int end = pos + searchText.length();

		if(isWholeWordOccurrence(cell, pos, searchText.length()))
		{
			out += cell.mid(from, pos - from);
			out += replaceText;
			from = end;
			pos = cell.indexOf(searchText, from, caseSensitivity);
		}
		else
			pos = cell.indexOf(searchText, pos + 1, caseSensitivity);
	}

	out += cell.mid(from);
	return out;
}

bool DataSetViewBase::findNext(const QString & searchText, bool matchCase, bool wholeWords)
{
	bool found = _findInShownCells(searchText, matchCase ? Qt::CaseSensitive : Qt::CaseInsensitive, true, wholeWords);
	emit findStateChanged();
	return found;
}

bool DataSetViewBase::findPrev(const QString & searchText, bool matchCase, bool wholeWords)
{
	bool found = _findInShownCells(searchText, matchCase ? Qt::CaseSensitive : Qt::CaseInsensitive, false, wholeWords);
	emit findStateChanged();
	return found;
}

//The find lives on the model that chains on SortedData: walk UP the proxy chain from the view's
//model until the DataSetTableModel appears. The real data view wraps it in the expanded model;
//the headless find tests hand it over directly - both must work.
static DataSetTableModel * chainedTableModel(QAbstractItemModel * model)
{
	QAbstractItemModel * level = model;

	for(int hop = 0; hop < 8 && level; hop++)
	{
		if(auto * table = qobject_cast<DataSetTableModel*>(level))
			return table;

		const auto proxy = qobject_cast<QAbstractProxyModel*>(level);
		level = proxy ? proxy->sourceModel() : nullptr;
	}

	return nullptr;
}

//The find machinery asks the data layer for the matches: Column::matchingRows does the
//per-column matching (its data, its label maps - a labeled column tests each label display once
//and then answers per row by ints-id), SortedData::findMatches applies the row order the view
//shows, and DataSetTableModel::findMatches knows the shown columns and maps the rows up. This
//side only walks the resulting list in view order and moves the current cell. A model that is
//not the real dataset chain (the synthetic models other unit tests pin their own behaviour with)
//has no find: findNext answers false.
bool DataSetViewBase::_findInShownCells(const QString & searchText, Qt::CaseSensitivity caseSensitivity, bool forward, bool wholeWords)
{
	if(!_model || searchText.isEmpty())
		return false;

	const DataSetTableModel * tableModel = chainedTableModel(_model);

	if(!tableModel)
		return false;

	const std::vector<QPoint> matches = tableModel->findMatches(searchText, caseSensitivity, wholeWords);

	if(matches.empty())
		return false;

	//The first match strictly after (or before) the current cell in view order, wrapping at the
	//ends - the same visit order the old per-cell walk produced, minus its per-cell proxy hops.
	//With no current cell yet: the very first (or last) match.
	const QPoint	current(_currentCol, _currentRow);
	const auto	afterCurrent	= [&](const QPoint & match)
	{
		return match.y() != current.y() ? match.y() > current.y() : match.x() > current.x();
	};
	const auto	beforeCurrent	= [&](const QPoint & match)
	{
		return match.y() != current.y() ? match.y() < current.y() : match.x() < current.x();
	};

	const QPoint * found = nullptr;

	if(forward)
	{
		for(const QPoint & match : matches)
			if((_currentRow < 0 || _currentCol < 0 || afterCurrent(match)) && (!found || match.y() < found->y() || (match.y() == found->y() && match.x() < found->x())))
				found = &match;

		if(!found && _currentRow >= 0 && _currentCol >= 0)
			found = &matches.front();	//nothing after the current cell: wrapped around to the first
	}
	else
	{
		for(auto it = matches.rbegin(); it != matches.rend(); ++it)
		{
			const QPoint & match = *it;

			if((_currentRow < 0 || _currentCol < 0 || beforeCurrent(match)) && (!found || match.y() > found->y() || (match.y() == found->y() && match.x() > found->x())))
				found = &match;
		}

		if(!found && _currentRow >= 0 && _currentCol >= 0)
			found = &matches.back();	//nothing before the current cell: wrapped around to the last
	}

	if(!found)
		return false;

	setCurrentCell(found->y(), found->x()); //selects the match and scrolls it into view
	setFindMatch(found->y(), found->x());   //and colors it, as the selection is only drawn in the data (edit) mode
	return true;
}

bool DataSetViewBase::replaceCurrent(const QString & searchText, const QString & replaceText, bool matchCase, bool wholeWords)
{
	if(!_model || searchText.isEmpty() || _currentRow < 0 || _currentCol < 0)
		return false;

	if(isRowVirtual(_currentRow) || isColumnVirtual(_currentCol))
		return false;

	QModelIndex currentIndex = _model->index(_currentRow, _currentCol);

	//Computed columns (and a read-only view) are shown but must never be written
	if(!(_model->flags(currentIndex) & Qt::ItemIsEditable))
		return false;

	const Qt::CaseSensitivity	caseSensitivity	= matchCase ? Qt::CaseSensitive : Qt::CaseInsensitive;
	QString						cell			= _model->data(currentIndex, Qt::DisplayRole).toString();

	const bool matches = wholeWords ? containsWholeWordOccurrence(cell, searchText, caseSensitivity)
									: cell.contains(searchText, caseSensitivity);

	if(!matches)
		return false;

	//The exact write path the in-cell editor uses (setData with role 0), so undo/redo and the
	//manual-edit tracking all apply. A string into a scale column flips it, like any manual edit.
	//With whole words on, occurrences inside longer words in the same cell survive the replace.
	const QString replacement = wholeWords ? replaceWholeWordOccurrences(cell, searchText, replaceText, caseSensitivity)
											: cell.replace(searchText, replaceText, caseSensitivity);

	_model->setData(currentIndex, replacement, 0);

	findNext(searchText, matchCase, wholeWords);
	return true;
}

int DataSetViewBase::replaceAll(const QString & searchText, const QString & replaceText, bool matchCase, bool wholeWords)
{
	if(!_model || searchText.isEmpty())
		return 0;

	const Qt::CaseSensitivity			caseSensitivity	= matchCase ? Qt::CaseSensitive : Qt::CaseInsensitive;

	const DataSetTableModel * tableModel = chainedTableModel(_model);

	if(!tableModel)
		return 0;

	//The data layer finds the matches (view order, shown columns, real display strings); here the
	//selection scopes them. With a REAL selection (more than the single cell every click selects)
	//only the selected cells are replaced - the user deliberately narrowed the area down, and a
	//whole-region scan would clobber cells outside it. A single selected cell is just the current
	//cell: restricting to it would make Replace All near-useless (Excel does the same). Virtual
	//cells contain nothing and are never matched by the scan either way.
	QItemSelection	selection;
	bool			multiCellSelection	= false;

	if(_selectionModel && _selectionModel->hasSelection())
	{
		selection = _selectionModel->selection();

		int selectedCells = 0;
		for(const QItemSelectionRange & range : selection)
		{
			selectedCells += range.width() * range.height();
			if(selectedCells > 1)	break;
		}

		multiCellSelection = selectedCells > 1;
	}

	std::vector<std::pair<int, int>> matches;

	for(const QPoint & match : tableModel->findMatches(searchText, caseSensitivity, wholeWords))
		if(!multiCellSelection || selection.contains(_model->index(match.y(), match.x())))
			matches.push_back({match.y(), match.x()});

	if(matches.empty())
		return 0;

	//Every write goes through the model's setData, which pushes one command per cell. A macro
	//started with UndoStack::startMacro() would be closed again by the very first setData
	//(UndoStack::endMacro always ends the macro), so a native QUndoStack macro is used instead:
	//it folds all pushed commands into ONE undoable step and survives the per-edit endMacro().
	UndoStack * stack = UndoStack::singleton();

	if(stack)
		stack->beginMacro(tr("Replace all '%1'").arg(searchText));

	int replaced = 0;

	for(const auto & match : matches)
	{
		QModelIndex modelIndex = _model->index(match.first, match.second);

		//Computed columns (and a read-only view) are searchable but not writable
		if(!(_model->flags(modelIndex) & Qt::ItemIsEditable))
			continue;

		QString	cell		= _model->data(modelIndex, Qt::DisplayRole).toString();
		QString	replacement	= wholeWords ? replaceWholeWordOccurrences(cell, searchText, replaceText, caseSensitivity)
										 : QString(cell).replace(searchText, replaceText, caseSensitivity);

		if(replacement == cell)
			continue;

		_model->setData(modelIndex, replacement, 0); //the in-cell editor's write path
		replaced++;
	}

	if(stack)
		stack->QUndoStack::endMacro();

	emit findStateChanged();
	return replaced;
}

QVariantMap DataSetViewBase::matchInfo(const QString & searchText, bool matchCase, bool wholeWords)
{
	QVariantMap info;
	info.insert("total",	0);
	info.insert("current",	0);

	if(!_model || searchText.isEmpty())
		return info;

	const DataSetTableModel * tableModel = chainedTableModel(_model);

	if(!tableModel)
		return info;

	if(int64_t(tableModel->rowCount()) * tableModel->columnCount() > matchCountCellsTooMany)
	{
		info.insert("total", -1); //the find bar degrades to found/not-found
		return info;
	}

	const std::vector<QPoint> matches = tableModel->findMatches(searchText, matchCase ? Qt::CaseSensitive : Qt::CaseInsensitive, wholeWords);

	info.insert("total", int(matches.size()));

	//The current cell's 1-based position among the matches (0 = not on one)
	for(size_t i = 0; i < matches.size(); i++)
		if(matches[i].y() == _currentRow && matches[i].x() == _currentCol)
		{
			info.insert("current", int(i) + 1);
			break;
		}

	return info;
}

void DataSetViewBase::rememberSearch(const QString & searchText, bool matchCase, bool wholeWords)
{
	_findText			= searchText;
	_findMatchCase		= matchCase;
	_findWholeWords		= wholeWords;

	if(searchText.isEmpty())
		clearFindMatch();
}

void DataSetViewBase::setFindMatch(int row, int col)
{
	if(_findMatchRow == row && _findMatchCol == col)
		return;

	_findMatchRow = row;
	_findMatchCol = col;
	emit findMatchChanged();
}

void DataSetViewBase::clearFindMatch()
{
	setFindMatch(-1, -1);
}

bool DataSetViewBase::goTo(const QString & ref)
{
	//A bare integer (or "#<integer>") is a 1-based row number, anything else a column name/title
	const QString trimmed = ref.trimmed();

	if(trimmed.isEmpty())
		return false;

	QString rowText = trimmed.startsWith('#') ? trimmed.mid(1) : trimmed;

	bool allDigits = !rowText.isEmpty();
	for(const QChar & ch : rowText)
		if(!ch.isDigit())
		{
			allDigits = false;
			break;
		}

	if(allDigits)
		return goToRow(rowText.toInt());

	return goToColumnNamed(trimmed) >= 0;
}

bool DataSetViewBase::goToRow(int rowNumber)
{
	//Row numbers are 1-based, as shown in the row header
	if(!_model || rowNumber < 1 || rowNumber > _model->rowCount())
		return false;

	setCurrentCell(rowNumber - 1, _currentCol < 0 ? 0 : _currentCol, false);
	return true;
}

int DataSetViewBase::goToColumnNamed(const QString & ref)
{
	if(!_model || ref.isEmpty())
		return -1;

	int	nameRole	= getRole("name"),
		titleRole	= getRole("title");

	if(nameRole		== -1)	nameRole	= int(dataPkgRoles::name);
	if(titleRole	== -1)	titleRole	= int(dataPkgRoles::title);

	//Only shown columns can be jumped to, and names win over titles
	for(int pass = 0; pass < 2; pass++)
	{
		const int role = pass == 0 ? nameRole : titleRole;

		for(int col = 0; col < _model->columnCount(); col++)
		{
			if(_model->headerData(col, Qt::Horizontal, role).toString().compare(ref, Qt::CaseInsensitive) != 0)
				continue;

			//Keep the current row (row 0 when there is none yet)
			setCurrentCell(_currentRow < 0 ? 0 : _currentRow, col, false);
			return col;
		}
	}

	return -1;
}

void DataSetViewBase::beginDragSelect(int row, int col, bool ctrlCmdPressed)
{
	_dragSelecting = !ctrlCmdPressed; //ctrl-click toggles a cell, it does not start a drag range

	select(row, col, false, ctrlCmdPressed);
}

void DataSetViewBase::dragSelect(int row, int col)
{
	if(!_dragSelecting)
		return;

	select(row, col, true, false); //extend from the anchor, never re-anchor mid-drag
	pollSelectScroll(row, col);
}

void DataSetViewBase::endDragSelect()
{
	_dragSelecting = false;
}

void DataSetViewBase::pressCell(int row, int col, int modifiers)
{
	//A press that never saw its release (a grab that died some other way) leaves a queued rebuild
	//behind: run it before starting the new gesture, so it cannot land in the middle of this one.
	if(_rebuildQueuedForPress)
	{
		_rebuildQueuedForPress	= false;
		calculateCellSizes();
	}

	_pressActive = true;

	const bool ctrl		= modifiers & Qt::ControlModifier;
	const bool shift	= modifiers & Qt::ShiftModifier;

	forceActiveFocus();

	if(ctrl)
	{
		_dragSelecting = false;
		select(row, col, false, true);	//toggle the cell, never a drag
	}
	else if(shift)
	{
		_dragSelecting = true;			//shift+drag keeps extending from the anchor, like a spreadsheet
		select(row, col, true, false);	//extend from the anchor; select() does not re-anchor on shift
	}
	else
		beginDragSelect(row, col, false);
}

void DataSetViewBase::dragCell(int row, int col, int modifiers)
{
	if(!_dragSelecting || (modifiers & Qt::ControlModifier))
		return;

	dragSelect(row, col);
}

void DataSetViewBase::releaseCell()
{
	_pressActive = false;

	endDragSelect();

	//The gesture is over: a relayout that was deferred because it would have hidden the grabber
	//(a committed edit widening its column, typically) is safe to run now.
	if(_rebuildQueuedForPress)
	{
		_rebuildQueuedForPress	= false;
		calculateCellSizes();
	}
}

void DataSetViewBase::beginColumnResize(int column, double globalX)
{
	if(column < 0 || column >= int(_dataColsMaxWidth.size()))
		return;

	_resizingColumn		= column;
	_resizeStartGlobalX	= globalX;
	_resizeStartWidth	= _dataColsMaxWidth[size_t(column)];
}

void DataSetViewBase::updateColumnResize(double globalX)
{
	if(_resizingColumn < 0)
		return;

	//Scaled like every other size in this view: a 32px minimum is unreadable at 200% uiScale.
	const double minWidth = 32 * PreferencesModelBase::preferences()->uiScale();

	//Whole pixels only: the width is persisted as an int, and a fractional width (the auto-fit width a
	//drag starts from usually is one) would show a different width than the one that gets stored.
	const int newWidth = qRound(std::max(minWidth, _resizeStartWidth + (globalX - _resizeStartGlobalX)));

	if(_colWidthOverrides.count(_resizingColumn) && _colWidthOverrides[_resizingColumn] == newWidth)
		return;

	_colWidthOverrides[_resizingColumn] = newWidth;

	//This must NOT run the full calculateCellSizesAndClear: that stores (hides + unparents) every
	//pooled item, and hiding the header whose resize handle holds the mouse grab cancels that grab.
	//The drag then dies after the very first move event (and onReleased never fires, so the width
	//is never persisted either). The in-place update keeps every item alive, grab included.
	resizeColumnLive(_resizingColumn);
}

void DataSetViewBase::resizeColumnLive(int column)
{
	if(_model == nullptr || column < 0 || column >= int(_dataColsMaxWidth.size()))
		return;

	//Only the dragged column's size actually changes; columns to its right just shift.
	_cellSizes[size_t(column)]		= getColumnSize(column);
	_dataColsMaxWidth[size_t(column)] = _cellSizes[size_t(column)].width() + _itemHorizontalPadding * 2;

	double x = column == 0 ? _rowNumberMaxWidth : _colXPositions[size_t(column) - 1] + _dataColsMaxWidth[size_t(column) - 1];

	for(int col = column; col < int(_colXPositions.size()); col++)
	{
		_colXPositions[size_t(col)] = x;
		x							+= _dataColsMaxWidth[size_t(col)];
	}

	//Live cells right of (and including) the dragged column: exactly the geometry a recreated item
	//would get, applied in place. Items left of it do not move.
	for(auto & [col, textItemsPerRow] : _cellTextItems)
	{
		if(col < column)
			continue;

		for(auto & [row, itemCon] : textItemsPerRow)
			if(itemCon)
				setTextItemInfo(row, col, itemCon->item);
	}

	//Live headers likewise.
	for(auto & [col, itemCon] : _columnHeaderItems)
		if(itemCon)
		{
			itemCon->item->setWidth(_dataColsMaxWidth[col]);
			itemCon->item->setX   (_colXPositions[col]);
		}

	if(editing())
		positionEditItem(_prevEditRow, _prevEditCol);

	_dataWidth = _rowNumberMaxWidth;
	for(int col = 0; col < int(_dataColsMaxWidth.size()); col++)
		_dataWidth += _dataColsMaxWidth[col];

	setWidth((_extraColumnItem != nullptr && !expandDataSet() ? _dataRowsMaxHeight + 1 : 0) + _dataWidth);

	if(_extraColumnItem)
		_extraColumnItem->setX(_viewportX + _viewportW - extraColumnWidth());	//pinned like everywhere else, not at the content end the drag just grew
}

void DataSetViewBase::endColumnResize()
{
	if(_resizingColumn < 0)
		return;

	int column = _resizingColumn;
	_resizingColumn = -1;

	auto overrideWidth = _colWidthOverrides.find(column);
	if(overrideWidth != _colWidthOverrides.end())
	{
		persistColumnWidth(column, overrideWidth->second);

		//Reconcile the viewport after the drag: a fast drag can have moved the right edge past the
		//laid-out items and the in-drag updates deliberately do not maintain viewport membership.
		//(When the width did change, persisting already triggered a full recalculation through
		//headerDataChanged; this is the idempotent fallback for the "dragged back to the same width"
		//case, where Column::setDisplayWidth early-returns and emits nothing.)
		viewportChanged();
	}
}

void DataSetViewBase::autoFitColumn(int column)
{
	if(column < 0 || !_colWidthOverrides.count(column))
		return;

	_colWidthOverrides.erase(column);

	//Persist first: when the column actually had a stored width, this recalculates through
	//headerDataChanged. The explicit recalc below covers the case where it did not (stored width
	//already "auto", so setDisplayWidth early-returns silently) - the override is dropped either
	//way, so the sizes must be recomputed. The overlap is one idempotent recalc.
	persistColumnWidth(column, -1);
	calculateCellSizes();
}

void DataSetViewBase::finishEdit(bool restoreItem)
{
	destroyEditItem(restoreItem);
	setEditing(false);
}

void DataSetViewBase::ensureCurrentCellVisible()
{
	if(_currentRow < 0 || _currentCol < 0 || _dataRowsMaxHeight <= 0)
		return;

	if(_currentCol >= int(_colXPositions.size()) || _currentCol >= int(_dataColsMaxWidth.size()))
		return;

	emit ensureRectVisible(_colXPositions[_currentCol], (_currentRow + 1) * _dataRowsMaxHeight, _dataColsMaxWidth[_currentCol], _dataRowsMaxHeight);
}

int DataSetViewBase::lastDataRow()
{
	if(!_model)
		return -1;

	for(int row = _model->rowCount() - 1; row >= 0; row--)
		if(!isRowVirtual(row))
			return row;

	return 0;
}

int DataSetViewBase::lastDataColumn()
{
	if(!_model)
		return -1;

	for(int col = _model->columnCount() - 1; col >= 0; col--)
		if(!isColumnVirtual(col))
			return col;

	return 0;
}

void DataSetViewBase::keyPressEvent(QKeyEvent * event)
{
	if(_editing) //Focus is with the in-cell editor, which forwards through handleEditKey
	{
		//...unless it is a zombie: an editor whose item lost the active focus (a click on the find
		//bar commits it through editingFinished without closing it) forwards nothing, and
		//swallowing every key here would wedge the keyboard until a cell is clicked. Close it and
		//handle this key as a grid key.
		QQuickItem	* editItem		= _editItemContextual ? _editItemContextual->item : nullptr;
		QQuickItem	* focusItem		= window() ? window()->activeFocusItem() : nullptr;
		bool		 editorFocused	= false;

		for(QQuickItem * it = focusItem; it && !editorFocused; it = it->parentItem())
			editorFocused = it == editItem;

		if(editorFocused)
		{
			event->accept();
			return;
		}

		finishEdit(true);
	}

	const int						key		= event->key();
	const Qt::KeyboardModifiers		mods	= event->modifiers();
	const bool						ctrl	= mods & Qt::ControlModifier;
	const bool						shift	= mods & Qt::ShiftModifier;

	switch(key)
	{
	case Qt::Key_Up:
		if(ctrl)	jumpEdge(-1, 0, shift);
		else		moveCurrentCell(-1, 0, shift);
		break;

	case Qt::Key_Down:
		if(ctrl)	jumpEdge(1, 0, shift);
		else		moveCurrentCell(1, 0, shift);
		break;

	case Qt::Key_Left:
		if(ctrl)	jumpEdge(0, -1, shift);
		else		moveCurrentCell(0, -1, shift);
		break;

	case Qt::Key_Right:
		if(ctrl)	jumpEdge(0, 1, shift);
		else		moveCurrentCell(0, 1, shift);
		break;

	case Qt::Key_Home:
		if(ctrl)	setCurrentCell(0, 0, shift);
		else		setCurrentCell(_currentRow < 0 ? 0 : _currentRow, 0, shift);
		break;

	case Qt::Key_End:
		if(ctrl)	setCurrentCell(lastDataRow(), lastDataColumn(), shift);
		else		jumpEdge(0, 1, shift);
		break;

	case Qt::Key_PageUp:		pageMoveCurrentCell(-1, shift);	break;
	case Qt::Key_PageDown:		pageMoveCurrentCell( 1, shift);	break;

	case Qt::Key_Tab:			moveCurrentCellWrap( 1);		break;
	case Qt::Key_Backtab:		moveCurrentCellWrap(-1);		break;

	case Qt::Key_Return:
	case Qt::Key_Enter:
		moveCurrentCell(shift ? -1 : 1, 0, false);
		break;

	case Qt::Key_F2:
		startEditingCurrent();
		break;

	case Qt::Key_F3:
		//Repeat the find bar's last search (empty = nothing to repeat)
		if(shift)	findPrev(_findText, _findMatchCase, _findWholeWords);
		else		findNext(_findText, _findMatchCase, _findWholeWords);
		break;

	case Qt::Key_Escape:
		if(selectionMin().x() != -1 && selectionMin() != selectionMax())
			setCurrentCell(_currentRow, _currentCol, false);
		break;

	case Qt::Key_Delete:
	case Qt::Key_Backspace:
		clearSelectedCells();
		break;

	case Qt::Key_A:	if(ctrl)	selectAll();	break;
	case Qt::Key_C:	if(ctrl)	doCopy();		break;
	case Qt::Key_X:	if(ctrl)	doCut();		break;
	case Qt::Key_V:	if(ctrl)	doPaste();		break;
	case Qt::Key_Z:	if(ctrl)	(shift ? doRedo() : doUndo());	break;
	case Qt::Key_Y:	if(ctrl)	doRedo();		break;
	case Qt::Key_D:	if(ctrl)	fillDown();		break;

	default:
		if(!ctrl && !(mods & Qt::AltModifier) && !(mods & Qt::MetaModifier) && !event->text().isEmpty() && event->text().at(0).isPrint())
			typeIntoCurrentCell(event->text());
		else
			return; //Not ours, let it propagate
	}

	event->accept();
}

bool DataSetViewBase::event(QEvent * e)
{
	//Suppress application-wide shortcuts (Home -> file menu, Ctrl+Z, ...) for keys the data view handles itself,
	//so we get proper Excel-style behaviour while the grid has focus.
	if(e->type() == QEvent::ShortcutOverride)
	{
		QKeyEvent * keyEvent = static_cast<QKeyEvent *>(e);

		if(acceptsKey(keyEvent->key(), int(keyEvent->modifiers()), keyEvent->text()))
		{
			keyEvent->accept();
			return true;
		}
	}

	return QQuickItem::event(e);
}

bool DataSetViewBase::acceptsKey(int key, int modifiers, const QString & text) const
{
	//The grid-side half of the editor's Keys.onShortcutOverride list (DataTableViewEdit.qml): the same
	//keys are claimed while the grid has focus, so app-wide shortcuts stay out of the way here too.
	//Keep the two lists in sync when moving keys (F3 is claimed in both).
	const bool ctrl = modifiers & Qt::ControlModifier;

	switch(key)
	{
	case Qt::Key_Up:
	case Qt::Key_Down:
	case Qt::Key_Left:
	case Qt::Key_Right:
	case Qt::Key_Home:
	case Qt::Key_End:
	case Qt::Key_PageUp:
	case Qt::Key_PageDown:
	case Qt::Key_Tab:
	case Qt::Key_Backtab:
	case Qt::Key_Return:
	case Qt::Key_Enter:
	case Qt::Key_F2:
	case Qt::Key_F3:
	case Qt::Key_Escape:
	case Qt::Key_Delete:
	case Qt::Key_Backspace:
		return true;

	case Qt::Key_A:
	case Qt::Key_C:
	case Qt::Key_X:
	case Qt::Key_V:
	case Qt::Key_Z:
	case Qt::Key_Y:
	case Qt::Key_D:
		return ctrl;

	default:
		return false; //Printables have no app shortcuts, no suppression needed
	}
}

void DataSetViewBase::select(int row, int col, bool shiftPressed, bool ctrlCmdPressed)
{
	JASPTIMER_SCOPE(DataSetViewBase::select);
	
	bool	wholeRow	= col < 0,
			wholeCol	= row < 0;
	
	if(wholeRow && wholeCol)
	{
		selectAll();
		return;
	}
	
					row = std::max(0, row);
					col = std::max(0, col);

	//Keep the editor alive when plain-clicking the very cell that is being edited, otherwise commit & close it
	if(shiftPressed || ctrlCmdPressed || row != _prevEditRow || col != _prevEditCol)
		clearEdit();

	//A plain (or ctrl) click re-anchors the selection; shift extends from the existing anchor
	if(!shiftPressed)
	{
		_selectionAnchorRow	= row;
		_selectionAnchorCol	= col;
	}

	QModelIndex		tl	= _model->index(row,					col),
					br	= _model->index(row,					col);

	if(wholeRow)	br	= _model->index(row,						_model->columnCount()-1);
	if(wholeCol)	br	= _model->index(_model->rowCount()-1,	col);
	
	QItemSelection	selection(tl, br);
	
	QItemSelectionModel::SelectionFlags flags = QItemSelectionModel::Current | QItemSelectionModel::ClearAndSelect; //Current means we will update the stored selection, so we commit here
	
	if(ctrlCmdPressed)
	{
		QItemSelection old = _selectionModel->selection();
		if(!wholeRow && !wholeCol)	old.merge(selection, QItemSelectionModel::Toggle);
		else if(wholeRow) //If a whole row is "toggled" we first make it all selected if it isnt yet fully, otherwise we deselect
		{
			if(_selectionModel->isRowSelected(row))		old.merge(selection, QItemSelectionModel::Deselect);
			else										old.merge(selection, QItemSelectionModel::Select);
		}
		else if(wholeCol) //We do the same for the column
		{
			if(_selectionModel->isColumnSelected(col))		old.merge(selection, QItemSelectionModel::Deselect);
			else											old.merge(selection, QItemSelectionModel::Select);
		}
			
		selection = old;
	}
	else if(shiftPressed && _selectionAnchorRow >= 0 && _selectionAnchorCol >= 0)
	{
		int	r0	= std::min(_selectionAnchorRow, row),
			r1	= std::max(_selectionAnchorRow, row),
			c0	= std::min(_selectionAnchorCol, col),
			c1	= std::max(_selectionAnchorCol, col);

		if(wholeRow)	{ c0 = 0; c1 = _model->columnCount()	- 1; }
		if(wholeCol)	{ r0 = 0; r1 = _model->rowCount()		- 1; }

		selection = QItemSelection(_model->index(r0, c0), _model->index(r1, c1));
	}
	
	//Reset edit is done at the top of this function; plain clicks now only select (no auto-edit)

	
/* //Even if you reenable this we prob dont want this in release par accident
#ifdef JASP_DEBUG
	{	
		QStringList l;
		for(QModelIndex i : selection.indexes())
			l << QString("(r=%1, c=%2)").arg(i.row()).arg(i.column());
		
		Log::log()	<< "DataSetViewBase::select(row=" << row << ", col=" << col << ", shift=" << shiftPressed << ", control="<< ctrlCmdPressed << "):\n"
					<< QString("-\tModel size: r=%1, c=%2\n").arg(_model->columnCount(false)).arg(_model->rowCount(false))
					<< QString("-\ttl = (r=%1, c=%2)\n").arg(tl.row()).arg(tl.column()) 
					<< QString("-\tbr = (r=%1, c=%2)\n").arg(br.row()).arg(br.column()) 
					<< "-\tset = " << l.join(", ") << std::endl;
	}
#endif*/
	
	_selectionModel->select(selection, flags);
	_selectionModel->setCurrentIndex(_model->index(row, col), QItemSelectionModel::Current);

	if(_currentRow != row || _currentCol != col)
	{
		_currentRow	= row;
		_currentCol	= col;
		emit currentCellChanged();
	}

	ensureCurrentCellVisible();
}

void DataSetViewBase::selectionClear()
{
	JASPTIMER_SCOPE(DataSetViewBase::selectClear);
	_selectionModel->clear();

	//clear() on an empty selection emits no selectionChanged, so keep the cache honest here
	updateSelectionCache();
}

void DataSetViewBase::updateSelectionCache()
{
	_selectionMinCache = minQModelIndex(_selectionModel->selection());
	_selectionMaxCache = maxQModelIndex(_selectionModel->selection());

	queueSelectionStats();
}

void DataSetViewBase::queueSelectionStats()
{
	//Queued so a drag that crosses many cells coalesces into one recomputation per event-loop pass
	if(!_selectionStatsQueued)
	{
		_selectionStatsQueued = true;
		QTimer::singleShot(0, this, [this]()
		{
			_selectionStatsQueued = false;
			computeSelectionStats();
		});
	}
}

void DataSetViewBase::computeSelectionStats()
{
	_selectionStats = "";

	const QItemSelection & selection = _selectionModel->selection();

	int64_t totalCells = 0;
	for(const QItemSelectionRange & range : selection)
		totalCells += int64_t(range.width()) * int64_t(range.height());

	//A single cell needs no statistics, and beyond this many cells the data reads would dominate
	//the interaction: report the count only.
	if(totalCells <= 1 || totalCells > 100000)
	{
		if(totalCells > 1)
			_selectionStats = tr("%1 cells selected").arg(totalCells);

		emit selectionStatsChanged();
		return;
	}

	int64_t	nonEmpty = 0, missing = 0, numeric = 0;
	double	sum = 0;

	int valueRole = getRole("value");

	for(const QItemSelectionRange & range : selection)
		for(int row = range.top(); row <= range.bottom(); row++)
		{
			if(isRowVirtual(row))
				continue;

			for(int col = range.left(); col <= range.right(); col++)
			{
				if(isColumnVirtual(col))
					continue;

				QString value = _model->data(_model->index(row, col), valueRole).toString();

				if(value.isEmpty())
					missing++;
				else
				{
					nonEmpty++;

					double dbl;

					if(QColumnUtils::getDoubleValue(value, dbl)) //The value is written like the interface does, for example with a decimal comma
					{
						numeric++;
						sum += dbl;
					}
				}
			}
		}

	QStringList parts;
	parts << tr("N: %1").arg(nonEmpty);
	if(missing)	parts << tr("Missing: %1").arg(missing);
	if(numeric)
	{
		parts << tr("Sum: %1").arg(QLocale::system().toString(sum, 'g', 9));
		parts << tr("Mean: %1").arg(QLocale::system().toString(sum / numeric, 'g', 9));
	}

	_selectionStats = parts.join("   ");

	emit selectionStatsChanged();
}

QPoint DataSetViewBase::selectionMin() const
{
	return _selectionMinCache;
}

QPoint DataSetViewBase::selectionMax() const
{
	return _selectionMaxCache;
}

void DataSetViewBase::columnIndexSelectedApply(int columnIndex, std::function<void(intset columnIndexes)> applyThis)
{
	int		columnA			= selectionMin().x(),
			columnB			= selectionMax().x();
	bool	outSelection	= columnA == -1 || columnB == -1 || !(columnIndex >= columnA && columnIndex <= columnB);
	
	if(outSelection)
		columnA = columnB = columnIndex;
	
	intset ints;
	for	(columnIndex	= columnA; columnIndex <= columnB; columnIndex++)
		if(outSelection || _selectionModel->columnIntersectsSelection(columnIndex))
			ints.insert(columnIndex);
	
	applyThis(ints);
}

void DataSetViewBase::columnIndexSelectedApply(int columnIndex, std::function<void(int columnIndex)> applyThis)
{
	columnIndexSelectedApply(columnIndex, [&](intset ints)
	{
		for	(int anInt : ints)
			applyThis(anInt);
	});
}

void DataSetViewBase::columnsAboutToBeInserted(const QModelIndex & parent, int first, int last)
{
	//temp:
	modelAboutToBeReset();
}

void DataSetViewBase::columnsAboutToBeRemoved(const QModelIndex & parent, int first, int last)
{
	//temp:
	modelAboutToBeReset();
}

void DataSetViewBase::rowsAboutToBeInserted(const QModelIndex & parent, int first, int last)
{
	//temp:
	modelAboutToBeReset();
}

void DataSetViewBase::rowsAboutToBeRemoved(const QModelIndex & parent, int first, int last)
{
	//temp:
	modelAboutToBeReset();
}

void DataSetViewBase::columnsInserted(const QModelIndex & parent, int first, int last)
{
	_resetLessTimer->start();
}

void DataSetViewBase::columnsRemoved(const QModelIndex & parent, int first, int last)
{
	_resetLessTimer->start();
}

void DataSetViewBase::rowsInserted(const QModelIndex & parent, int first, int last)
{
	_resetLessTimer->start();
}

void DataSetViewBase::rowsRemoved(const QModelIndex & parent, int first, int last)
{
	_resetLessTimer->start();
}

void DataSetViewBase::setEditDelegate(QQmlComponent *editDelegate)
{
	if (_editDelegate == editDelegate)
		return;

	_editDelegate = editDelegate;
	emit editDelegateChanged(_editDelegate);
}



void DataSetViewBase::setEditing(bool editing)
{
	if (_editing == editing)
		return;

	_editing = editing;

	//Log::log() << "DataSetViewBase::setShiftSelectActive( " << (shiftSelectActive? "active!" : "inactive!") << " )" << std::endl;

	emit editingChanged(_editing);
}

void DataSetViewBase::clearEdit()
{
	if(editing())
	{
		commitLastEdit();
		destroyEditItem();
		setEditing(false);
	}
}


void DataSetViewBase::edit(int row, int col)
{
	if (row == -1 || col == -1 || !_model)
		return;

	if(!(_model->flags(_model->index(row, col)) & Qt::ItemIsEditable))
		return;

	_selectionModel->setCurrentIndex(_model->index(row, col), QItemSelectionModel::Current);

	if(_currentRow != row || _currentCol != col)
	{
		_currentRow	= row;
		_currentCol	= col;
		emit currentCellChanged();
	}

	clearEdit();
	
	setEditing(true);
	positionEditItem(row, col);
}

void DataSetViewBase::commitEdit(int row, int col, QVariant editedValue)
{
	if(_cancellingEdit) //The editor is being reverted by Escape, its dying editingFinished must not write anything
		return;

	if(!editing())
	{
		Log::log() << "commitEdit called while not editing..." << std::endl;
	}
	else
	{
		QModelIndex modelIndex = _model->index(row, col);
		//The editor was prefilled with the no-separator representation (noSepaDisplay), while the
		//DisplayRole formats numbers with thousand separators: comparing against the DisplayRole
		//made committing an unchanged value of 1000+ create a do-nothing undo entry. The missing-
		//value marker maps to "" in the editor exactly like setStyleDataItem does, so committing
		//an untouched missing cell is a no-op too.
		QVariant oldValue = _model->data(modelIndex, getRole("noSepaDisplay"));

		if(oldValue.toString() == tq(EmptyValues::displayString()))
			oldValue = "";

		Log::log() << "editing finished! old value: '" << oldValue.toString() << "'  and new value: '" << editedValue.toString() << "' (row=" << row << ", col=" << col << ")" << std::endl;

		if(oldValue.toString() != editedValue.toString())
			_model->setData(modelIndex, editedValue, 0);
	}
}

void DataSetViewBase::onDataModeChanged(bool dataMode)
{
	if(!dataMode && editing())
	{
		destroyEditItem();
		setEditing(false);
	}
}

void DataSetViewBase::commitLastEdit()
{
	Log::log() << "Commit last edit" << std::endl;
	if(_prevEditRow != -1 && _prevEditCol != -1 && _editItemContextual && _editItemContextual->item && _editItemContextual->item->property("text").isValid())
		commitEdit(_prevEditRow, _prevEditCol, _editItemContextual->item->property("text"));
}

QString DataSetViewBase::shownText(int row, int col) const
{
	if(!_model || row < 0 || col < 0 || row >= _model->rowCount() || col >= _model->columnCount())
		return QString();

	//An open editor on this cell shows the user's in-progress text, not (yet) the model's
	if(_editItemContextual && _editItemContextual->item && _prevEditRow == row && _prevEditCol == col)
	{
		const QVariant editorText = _editItemContextual->item->property("text");
		if(editorText.isValid())
			return editorText.toString();
	}

	//A live pooled item is what is actually on screen: read the text back from its context, so a
	//stale view (an edit that failed to announce itself) shows up here as the stale text.
	auto colIt = _cellTextItems.find(col);
	if(colIt != _cellTextItems.end())
	{
		auto rowIt = colIt->second.find(row);
		if(rowIt != colIt->second.end() && rowIt->second && rowIt->second->context)
		{
			const QVariant itemText = rowIt->second->context->contextProperty("itemText");
			if(itemText.isValid())
				return itemText.toString();
		}
	}

	//Outside the viewport (or pooled away): exactly what styling a recreation would set, i.e. the
	//same text setStyleDataItem would put in the item's context.
	const QModelIndex modelIndex = _model->index(row, col);
	const bool isEditable = _model->flags(modelIndex) & Qt::ItemIsEditable;

	auto storedIt = _storedDisplayText.find(size_t(row));
	if(isEditable || storedIt == _storedDisplayText.end() || storedIt->second.find(size_t(col)) == storedIt->second.end())
		return _model->data(modelIndex, Qt::DisplayRole).toString();

	return storedIt->second.at(size_t(col));
}

QQmlContext * DataSetViewBase::setStyleDataItem(QQmlContext * previousContext, bool active, size_t col, size_t row, bool emptyValLabel)
{
	JASPTIMER_SCOPE(DataSetViewBase::setStyleDataItem);

	QModelIndex modelIndex = _model->index(row, col);

	auto	flagsModel	= _model->flags(modelIndex);
	bool	isEditable	( flagsModel & Qt::ItemIsEditable),
			isEnabled	( flagsModel & Qt::ItemIsEnabled);

	if(isEditable || _storedDisplayText.count(row) == 0 || _storedDisplayText[row].count(col) == 0)
		_storedDisplayText[row][col] = _model->data(modelIndex, Qt::DisplayRole).toString();

	QString text		= _storedDisplayText[row][col],
			textEdit	= _model->data(modelIndex, getRole("noSepaDisplay")).toString();

	if(isEditable && !emptyValLabel)
	{
		if(text == tq(EmptyValues::displayString()))
			text = "";

		if(textEdit == tq(EmptyValues::displayString()))
			textEdit = "";
	}
		

	if(previousContext == nullptr)
		previousContext = new QQmlContext(qmlContext(this), this);
	

	//The in-place update path (DataSetViewBase::modelDataChanged) restyles live items by calling this
	//very function, so whatever is added or changed here automatically applies to updates in place
	//as well: an in-place update stays indistinguishable from a pooled recreation.
	previousContext->setContextProperty("itemText",			text);
	previousContext->setContextProperty("itemData",			_model->data(modelIndex));
	previousContext->setContextProperty("itemEnabled",		isEnabled);
	previousContext->setContextProperty("itemTextEdit",		textEdit);
	previousContext->setContextProperty("itemShadowText",	_model->data(modelIndex, getRole("shadowDisplay")));
	previousContext->setContextProperty("itemLabel",		_model->data(modelIndex, getRole("label")));
	previousContext->setContextProperty("itemValue",		_model->data(modelIndex, getRole("value")));
	previousContext->setContextProperty("itemActive",		active);
	previousContext->setContextProperty("itemEditable",		isEditable);
	previousContext->setContextProperty("itemSelected",		_model->data(modelIndex, getRole("selected")));
	previousContext->setContextProperty("itemFiltered",		_model->data(modelIndex, getRole("filter")));
	previousContext->setContextProperty("itemInputType",	_model->data(modelIndex, getRole("itemInputValue")));
	previousContext->setContextProperty("columnIndex",		static_cast<int>(col));
	previousContext->setContextProperty("rowIndex",			static_cast<int>(row));

	QString colName = _model->headerData(col, Qt::Horizontal, Qt::DisplayRole).toString();
	QString colDesc = _model->headerData(col, Qt::Horizontal, getRole("description")).toString();
	previousContext->setContextProperty("columnName",			colName);
	previousContext->setContextProperty("columnDescription",	colDesc);

	//previousContext->setContextProperty("index",			idx);
	previousContext->setContextProperty("isDynamic",		true);
	previousContext->setContextProperty("tableView",		_tableViewItem);
	previousContext->setContextProperty("dataviewer",		this);

	return previousContext;
}

QQmlContext * DataSetViewBase::setStyleDataRowNumber(QQmlContext * previousContext, QString text, int row)
{
	if(previousContext == nullptr)
		previousContext = new QQmlContext(qmlContext(this), this);

	previousContext->setContextProperty("rowIndex",			row);
	previousContext->setContextProperty("rowNumber",		_model->headerData(row, Qt::Vertical, Qt::DisplayRole)); //gives original row, could be different from rowIndex if filtered-out-values arent visible
	previousContext->setContextProperty("virtual",			isRowVirtual(row));
	previousContext->setContextProperty("headerText",		text);

	return previousContext;
}

QQmlContext * DataSetViewBase::setStyleDataColumnHeader(QQmlContext * previousContext, QString text, int column, bool isComputed, bool isInvalidated, bool isFiltered, QString computedError, int columnType, int computedColumnType)
{
	if(previousContext == nullptr)
		previousContext = new QQmlContext(qmlContext(this), this);

	previousContext->setContextProperty("headerText",			text);
	previousContext->setContextProperty("columnIndex",			column);
	previousContext->setContextProperty("columnTitle",			_model->headerData(column, Qt::Horizontal, getRole("title")));
	previousContext->setContextProperty("columnDescription",	_model->headerData(column, Qt::Horizontal, getRole("description")));
	previousContext->setContextProperty("columnIsComputed",		isComputed);
	previousContext->setContextProperty("columnIsInvalidated",	isInvalidated);
	previousContext->setContextProperty("computedColumnType",	computedColumnType);
	previousContext->setContextProperty("columnIsFiltered",		isFiltered);
	previousContext->setContextProperty("columnError",			computedError);
	previousContext->setContextProperty("columnType",			columnType);
	previousContext->setContextProperty("columnCurrencySymbol",	_model->headerData(column, Qt::Horizontal, getRole("columnCurrencySymbol")));
	previousContext->setContextProperty("virtual",				isColumnVirtual(column));

	return previousContext;
}

void DataSetViewBase::setItemDelegate(QQmlComponent * newDelegate)
{
	if(newDelegate != _itemDelegate)
	{
		if(_itemDelegate != nullptr)
			delete _itemDelegate;
		_itemDelegate = newDelegate;
		emit itemDelegateChanged();
	}
}

void DataSetViewBase::setRowNumberDelegate(QQmlComponent * newDelegate)
{
	if(newDelegate != _rowNumberDelegate)
	{
		if(_rowNumberDelegate != nullptr)
			delete _rowNumberDelegate;
		_rowNumberDelegate = newDelegate;
		emit rowNumberDelegateChanged();
	}
}


void DataSetViewBase::setColumnHeaderDelegate(QQmlComponent * newDelegate)
{
	if(newDelegate != _columnHeaderDelegate)
	{
		if(_columnHeaderDelegate != nullptr)
			delete _columnHeaderDelegate;
		_columnHeaderDelegate = newDelegate;
		emit columnHeaderDelegateChanged();
	}
}


void DataSetViewBase::setLeftTopCornerItem(QQuickItem * newItem)
{
	if(newItem != _leftTopItem)
	{
		if(_leftTopItem != nullptr)
			delete _leftTopItem;
		_leftTopItem = newItem;

		if(_leftTopItem != nullptr)
		{
			iAmParent(_leftTopItem);

			_leftTopItem->setProperty("text", "?");

			_leftTopItem->setZ(-1);

			_leftTopItem->setVisible(true);

			_leftTopItem->setHeight(_dataRowsMaxHeight);
			_leftTopItem->setWidth(_rowNumberMaxWidth);
			_leftTopItem->setX(_viewportX);
			_leftTopItem->setY(_viewportY);

		}

		emit leftTopCornerItemChanged();
	}
}

void DataSetViewBase::setExtraColumnItem(QQuickItem * newItem)
{
	if (expandDataSet())
		newItem = nullptr;

	if(newItem != _extraColumnItem)
	{
		if(_extraColumnItem != nullptr)
			delete _extraColumnItem;
		_extraColumnItem = newItem;

		if(_extraColumnItem != nullptr)
		{
			iAmParent(_extraColumnItem);

			_extraColumnItem->setZ(-1);

			_extraColumnItem->setVisible(true);

			_extraColumnItem->setHeight(_dataRowsMaxHeight);
			_extraColumnItem->setX(_dataWidth);
			_extraColumnItem->setY(_viewportY);

		}

		emit extraColumnItemChanged();
	}
}

void DataSetViewBase::setCacheItems(bool cacheItems)
{
	if(cacheItems == _cacheItems)
		return;

	_cacheItems = cacheItems;
		
	emit cacheItemsChanged();

	calculateCellSizesAndClear(!_cacheItems);
}

void DataSetViewBase::reloadTextItems()
{
	//Store all current items
	for(int col=_previousViewportColMin; col< _previousViewportColMax; col++)
		for(int row=_previousViewportRowMin; row<_previousViewportRowMax; row++)
			storeTextItem(row, col);

	viewportChangedDelayed(); //rerun to get new items
}

void DataSetViewBase::reloadRowNumbers()
{
	//Store all current items
	for(int row=_previousViewportRowMin; row<_previousViewportRowMax; row++)
		storeRowNumber(row);

	viewportChangedDelayed(); //rerun to get new items
}

void DataSetViewBase::reloadColumnHeaders()
{
	//Store all current items
	for(int col=_previousViewportColMin; col< _previousViewportColMax; col++)
		storeColumnHeader(col);

	viewportChangedDelayed(); //rerun to get new items
}


void DataSetViewBase::myParentChanged(QQuickItem * newParentItem)
{

	/*if(newParentItem->property("viewport").isValid())
	{
		QQuickItem * viewport = newParentItem->property("viewport").
		connect
	}
	void xChanged();
	void yChanged();
	void widthChanged();
	void heightChanged();
*/
}

#ifdef ADD_LINES_PLEASE
QSGNode * DataSetViewBase::updatePaintNode(QSGNode *oldNode, UpdatePaintNodeData *)
{
	//JASPTIMER_RESUME(DataSetViewBase::updatePaintNode);
	if (width() <= 0 || height() <= 0) {
		delete oldNode;
		return 0;
	}

	//if(recalculateCellSizes) calculateCellContentSizes();
	//const QRectF rect = boundingRect();


	const int linesPerNode = 2048;

	if(oldNode)
	{
		delete oldNode;
		oldNode = nullptr;
	}

	if(!oldNode)				oldNode = new QSGNode();
	else if(!_linesWasChanged)	return oldNode;


	QSGGeometryNode * currentNode = static_cast<QSGGeometryNode*>(oldNode->firstChild());

	oldNode->markDirty(QSGNode::DirtyGeometry);


	for(int lineIndex=0; lineIndex < _linesActualSize;)
	{
		bool justAdded = false;

		if(currentNode == nullptr)
		{
			currentNode = new QSGGeometryNode;

			currentNode->setFlag(QSGNode::OwnsMaterial, false);
			currentNode->setFlag(QSGNode::OwnsGeometry, true);
			currentNode->setMaterial(&_material);
			currentNode->setRenderOrder(100);

			justAdded = true;

			oldNode->markDirty(QSGNode::DirtyNodeAdded);
		}

		int geomSize = std::min(linesPerNode, (int)(_linesActualSize - lineIndex) / 4); //_lines is floats x, y, x, y so each set of 4 is a single line.
		geomSize *= 2;

		QSGGeometry *geometry = new QSGGeometry(QSGGeometry::defaultAttributes_Point2D(), geomSize);
		geometry->setLineWidth(1); //ignored anyway
		geometry->setDrawingMode(QSGGeometry::DrawLines);

		assert(sizeof(float) * 2 == geometry->sizeOfVertex());

		float * vertexData = static_cast<float*>(geometry->vertexData());

		memcpy(vertexData, _lines.data() + lineIndex, geomSize * 2 * sizeof(float));
		lineIndex += 2 * geomSize;

		currentNode->setGeometry(geometry);

		if(justAdded)
			oldNode->appendChildNode(currentNode);

		currentNode = static_cast<QSGGeometryNode*>(currentNode->nextSibling());
	}

/*
	std::queue<QSGGeometryNode*> killThem;

	while(currentNode != nullptr) //superfluous children! Lets kill em
	{
		killThem.push(currentNode);
		currentNode = static_cast<QSGGeometryNode*>(currentNode->nextSibling());
	}

	while(killThem.size() > 0)
	{
		QSGGeometryNode * childToDie = killThem.front();
		killThem.pop();

		//oldNode->removeChildNode(childToDie);
		//oldNode->markDirty(QSGNode::DirtyNodeRemoved);

		std::cout << "DELETING STUFF" << std::endl;

		delete childToDie;
	}*/

	_linesWasChanged = false;

	//JASPTIMER_STOP(DataSetViewBase::updatePaintNode);

	return oldNode;
}
#endif

QPoint DataSetViewBase::editCoordinates() const
{
	return QPoint(_prevEditCol, _prevEditRow);
}

int DataSetViewBase::maxColWidth() const
{
	return _maxColWidth;
}

void DataSetViewBase::setMaxColWidth(int newMaxColWidth)
{
	if (_maxColWidth == newMaxColWidth)
		return;
	_maxColWidth = newMaxColWidth;
	emit maxColWidthChanged();
}
