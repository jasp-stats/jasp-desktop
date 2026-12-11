#ifndef DATASETVIEWBASE_H
#define DATASETVIEWBASE_H

#include <QObject>
#include <QQuickItem>
#include <QAbstractItemModel>
#include <vector>
#include <stack>
#include <QSGFlatColorMaterial>

#include <map>
#include <QtQml>
#include "qutils.h"

#include <QItemSelectionModel>
#include <QItemSelection>

//#define DATASETVIEWBASE_DEBUG_VIEWPORT
//#define DATASETVIEWBASE_DEBUG_CREATION

#define SHOW_ITEMS_PLEASE
#define ADD_LINES_PLEASE

struct ItemContextualized
{
	ItemContextualized(QQmlContext * context = nullptr, QQuickItem * item = nullptr)
	: item(item), context(context) 
	{}
	
	~ItemContextualized()
	{
		if(item)	item	-> deleteLater();
		if(context)	context	-> deleteLater();
		
		context =  nullptr;
		item	=  nullptr;
	}
	
	QQuickItem	* item		= nullptr;
	QQmlContext * context	= nullptr;
};

typedef std::map<int, std::map<int, ItemContextualized *>>  ItemCxsByColRow;
typedef std::map<int, ItemContextualized *>                 ItemCxsByIndex;

/// Custom QQuickItem to render data tables witch caching and only displaying the necessary cells and lines
/// Supports scaling the data into millions of columns and rows without any noticable slowdowns (the model could slow it down though)
/// Contains custom rendering code for the lines to make sure they are always a single pixel wide.
/// Caching is a bit flawed at the moment though so when changing data in the model it is best to turn that off.
/// It also uses pools of header-, rowheader- and general-items when they go out of view to avoid the overhead of recreating them all the time.
class DataSetViewBase : public QQuickItem
{
	Q_OBJECT
	QML_ELEMENT

	Q_PROPERTY( QAbstractItemModel	*	model					READ model					WRITE setModel					NOTIFY modelChanged					)
	Q_PROPERTY( int						itemHorizontalPadding	READ itemHorizontalPadding	WRITE setItemHorizontalPadding	NOTIFY itemHorizontalPaddingChanged )
	Q_PROPERTY( int						itemVerticalPadding		READ itemVerticalPadding	WRITE setItemVerticalPadding	NOTIFY itemVerticalPaddingChanged	)
	Q_PROPERTY( double					viewportX				READ viewportX				WRITE setViewportX				NOTIFY viewportXChanged				)
	Q_PROPERTY( double					viewportY				READ viewportY				WRITE setViewportY				NOTIFY viewportYChanged				)
	Q_PROPERTY( double					viewportW				READ viewportW				WRITE setViewportW				NOTIFY viewportWChanged				)
	Q_PROPERTY( double					viewportH				READ viewportH				WRITE setViewportH				NOTIFY viewportHChanged				)
	Q_PROPERTY( QQmlComponent		*	itemDelegate			READ itemDelegate			WRITE setItemDelegate			NOTIFY itemDelegateChanged			)
	Q_PROPERTY( QQmlComponent		*	rowNumberDelegate		READ rowNumberDelegate		WRITE setRowNumberDelegate		NOTIFY rowNumberDelegateChanged		)
	Q_PROPERTY( QQmlComponent		*	columnHeaderDelegate	READ columnHeaderDelegate	WRITE setColumnHeaderDelegate	NOTIFY columnHeaderDelegateChanged	)
	Q_PROPERTY( QQuickItem			*	leftTopCornerItem		READ leftTopCornerItem		WRITE setLeftTopCornerItem		NOTIFY leftTopCornerItemChanged		)
	Q_PROPERTY( QQuickItem			*	extraColumnItem			READ extraColumnItem		WRITE setExtraColumnItem		NOTIFY extraColumnItemChanged		)
	Q_PROPERTY( QQmlComponent		*	editDelegate			READ editDelegate			WRITE setEditDelegate			NOTIFY editDelegateChanged			)
	Q_PROPERTY( double					headerHeight			READ headerHeight											NOTIFY headerHeightChanged			)
	Q_PROPERTY( double					rowNumberWidth			READ rowNumberWidth			WRITE setRowNumberWidth			NOTIFY rowNumberWidthChanged		)
	Q_PROPERTY( bool					cacheItems				READ cacheItems				WRITE setCacheItems				NOTIFY cacheItemsChanged			)
	Q_PROPERTY( QQuickItem			*	tableViewItem			READ tableViewItem			WRITE setTableViewItem												)
	Q_PROPERTY( QItemSelectionModel *	selection				READ selectionModel											NOTIFY selectionModelChanged		)
	Q_PROPERTY(	QPoint					selectionMin			READ selectionMin											NOTIFY selectionMinChanged			)
	Q_PROPERTY(	QPoint					selectionMax			READ selectionMax											NOTIFY selectionMaxChanged			)
	Q_PROPERTY(	QPoint					editCoordinates			READ editCoordinates										NOTIFY editCoordinatesChanged		)
	Q_PROPERTY(	bool					editing					READ editing				WRITE setEditing				NOTIFY editingChanged				)
	Q_PROPERTY( int						maxColWidth				READ maxColWidth			WRITE setMaxColWidth			NOTIFY maxColWidthChanged			)
	Q_PROPERTY( int						currentRow				READ currentRow												NOTIFY currentCellChanged			)
	Q_PROPERTY( int						currentCol				READ currentCol												NOTIFY currentCellChanged			)
	Q_PROPERTY( QString					selectionStats			READ selectionStats											NOTIFY selectionStatsChanged		)
	Q_PROPERTY( int						findMatchRow			READ findMatchRow											NOTIFY findMatchChanged				) ///< The cell the find bar found last (-1 = none): colored in every mode, also outside the data (edit) mode where the selection is not drawn
	Q_PROPERTY( int						findMatchCol			READ findMatchCol											NOTIFY findMatchChanged				)

public:

							DataSetViewBase(QQuickItem *parent = nullptr);

	virtual void			setModel(QAbstractItemModel * model);
	
	virtual QAbstractItemModel	*	model()						const	{ return _model;					}
	QItemSelectionModel	*	selectionModel()					const	{ return _selectionModel;			}

	int						itemHorizontalPadding()				const	{ return _itemHorizontalPadding;	}
	int						itemVerticalPadding()				const	{ return _itemVerticalPadding;		}
	int						headerHeight()						const	{ return _dataRowsMaxHeight;		}
	int						rowNumberWidth()					const	{ return _rowNumberMaxWidth;		}

	int						currentRow()						const	{ return _currentRow;				}
	int						currentCol()						const	{ return _currentCol;				}
	QString					selectionStats()					const	{ return _selectionStats;			}
	int						findMatchRow()						const	{ return _findMatchRow;				}
	int						findMatchCol()						const	{ return _findMatchCol;				}

	double					viewportX()							const	{ return _viewportX;				}
	double					viewportY()							const	{ return _viewportY;				}
	double					viewportW()							const	{ return _viewportW;				}
	double					viewportH()							const	{ return _viewportH;				}

	QQmlComponent		*	itemDelegate()						const	{ return _itemDelegate;				}
	QQmlComponent		*	rowNumberDelegate()					const	{ return _rowNumberDelegate;		}
	QQmlComponent		*	columnHeaderDelegate()				const	{ return _columnHeaderDelegate;		}
	QQuickItem			*	leftTopCornerItem()					const	{ return _leftTopItem;				}
	QQuickItem			*	extraColumnItem()					const	{ return _extraColumnItem;			}
	QQuickItem			*	tableViewItem()						const	{ return _tableViewItem;			}
	QQmlComponent		*	editDelegate()						const	{ return _editDelegate;				}

	bool					cacheItems()						const	{ return _cacheItems;				}
	QPoint					selectionMin()						const;
	QPoint					selectionMax()						const;
	bool					editing()							const	{ return _editing;					}

	Q_INVOKABLE QQuickItem*	getColumnHeader(int col)					{ return _columnHeaderItems.count(col) 	> 0	? _columnHeaderItems[col]->item : nullptr;	}
	Q_INVOKABLE QQuickItem*	getRowHeader(	int row)					{ return _rowNumberItems.count(row) 	> 0 ? _rowNumberItems[row]->item	: nullptr;	}

	Q_INVOKABLE	bool		clipBoardPasteIsCells()				const;

	///What this view shows (or would show, if the cell were scrolled into the viewport) at (row, col):
	///the text of an open editor there, else the text a live pooled item shows (read from its context,
	///so it is the on-screen ground truth even when stale), else exactly what styling a recreation
	///would set. This is the arbiter for "did my edit become visible in the view".
	Q_INVOKABLE QString		shownText(			int row, int col)	const;
	
	GENERIC_SET_FUNCTION(ViewportX,		_viewportX,		viewportXChanged,	double	)
	GENERIC_SET_FUNCTION(ViewportY,		_viewportY,		viewportYChanged,	double	)
	GENERIC_SET_FUNCTION(ViewportW,		_viewportW,		viewportWChanged,	double	)
	GENERIC_SET_FUNCTION(ViewportH,		_viewportH,		viewportHChanged,	double	)

	void setItemHorizontalPadding(	int newHorizontalPadding)	{ if(newHorizontalPadding	!= _itemHorizontalPadding)	{ _itemHorizontalPadding	= newHorizontalPadding;		emit itemHorizontalPaddingChanged();	update(); } }
	void setItemVerticalPadding(	int newVerticalPadding)		{ if(newVerticalPadding		!= _itemVerticalPadding)	{ _itemVerticalPadding		= newVerticalPadding;		emit itemVerticalPaddingChanged();		update(); } }

	void setRowNumberDelegate(		QQmlComponent	* newDelegate);
	void setColumnHeaderDelegate(	QQmlComponent	* newDelegate);
	void setItemDelegate(			QQmlComponent	* newDelegate);
	void setLeftTopCornerItem(		QQuickItem		* newItem);
	void setExtraColumnItem(		QQuickItem		* newItem);
	void setEditDelegate(			QQmlComponent	* editDelegate);
	void setTableViewItem(			QQuickItem		* tableViewItem) { _tableViewItem = tableViewItem; }
	void setCacheItems(				bool			  cacheItems);

	void resetItems();

	GENERIC_SET_FUNCTION(HeaderHeight,		_dataRowsMaxHeight, headerHeightChanged,		double)
	GENERIC_SET_FUNCTION(RowNumberWidth,	_rowNumberMaxWidth, rowNumberWidthChanged,		double)
	 
		
	QPoint editCoordinates() const;
	
	int maxColWidth() const;
	void setMaxColWidth(int newMaxColWidth);

	virtual	bool expandDataSet() const { return false; }
	
signals:
	void		modelChanged();
	void		selectionModelChanged();
	void		itemHorizontalPaddingChanged();
	void		itemVerticalPaddingChanged();

	void		viewportXChanged();
	void		viewportYChanged();
	void		viewportWChanged();
	void		viewportHChanged();

	void		rowNumberDelegateChanged();
	void		columnHeaderDelegateChanged();
	void		itemDelegateChanged();
	void		leftTopCornerItemChanged();
	void		extraColumnItemChanged();
	void		editDelegateChanged(QQmlComponent * editDelegate);

	void		itemSizeChanged();
	void		selectionChanged();

	void		headerHeightChanged();
	void		rowNumberWidthChanged();

	void		cacheItemsChanged();
	
	void		selectionMinChanged();
	void		selectionMaxChanged();
	
	void		editingChanged(bool shiftSelectActive);

	void		selectionBudgesUp();
	void		selectionBudgesDown();
	void		selectionBudgesLeft();
	void		selectionBudgesRight();	
	void		editCoordinatesChanged();

	void		currentCellChanged();
	///Emitted after a find/replace moved the current cell (also via F3/Shift+F3), so the find bar
	///can refresh its match counter.
	void		findStateChanged();
	void		findMatchChanged();
	///The user invoked a data-editing action while not in the data (editing) mode (a context-menu
	///entry chosen in the analyses mode, a fill shortcut, ...): ask for the mode switch. QMLComponents
	///cannot know who owns that mode (the ribbon) - nothing here may depend on Desktop - so the
	///owner hooks this up when the view is created (MainWindow connects it for the main data
	///viewer, next to its other ribbon<->view connections). Per action, not per menu-open: a
	///context menu closes when an entry is chosen anyway, so the switch is invisible to the user.
	void		dataModeRequested();
	///Emitted (in content coordinates) whenever a cell should be scrolled into view, e.g. after keyboard navigation.
	///The Flickable-wrapper in QML listens to this and adjusts contentX/contentY.
	void		ensureRectVisible(qreal x, qreal y, qreal w, qreal h);

	void		selectionStatsChanged();

	void		maxColWidthChanged();
	
public slots:
	void		calculateCellSizes()	{ calculateCellSizesAndClear(false); }
	void		aContentSizeChanged()	{ _recalculateCellSizes = true; }
	void		viewportChanged();
	void		viewportChangedDelayed();
	void		myParentChanged(QQuickItem *);

	void		reloadTextItems();
	void		reloadRowNumbers();
	void		reloadColumnHeaders();

	void		modelDataChanged(const QModelIndex &, const QModelIndex &, const QVector<int> &);
	void		modelHeaderDataChanged(Qt::Orientation, int, int);
	void		modelAboutToBeReset();
	void		modelWasReset();
	void		setExtraColumnX();
	
	bool		isSelected(			int row, int col);
	void		pollSelectScroll(	int row, int column);
	void		setEditing(bool shiftSelectActive);
	bool		relaxForSelectScroll();

	virtual bool isVirtual			(const QPoint& point)	{ return false; }
	virtual bool isRowVirtual		(int row)				{ return false;	}
	virtual bool isColumnVirtual	(int column)			{ return false;	}
	virtual bool isFiltered			(int row, int col)		{ return true;	}
	bool		isColumnHeader		(const QPoint& p)		{ return p.x() >= 0	&& p.y() == -1; }
	bool		isRowHeader			(const QPoint& p)		{ return p.x() == -1	&& p.y() >= 0;	}
	bool		isCell				(const QPoint& p)		{ return p.x() >= 0	&& p.y() >= 0;	}

	    Q_INVOKABLE void        select(						int row, int column,	bool shiftPressed,			bool ctrlCmdPressed);
	void		selectionClear();

	void		columnsAboutToBeInserted(	const QModelIndex &parent, int first, int last);
	void		columnsAboutToBeRemoved(	const QModelIndex &parent, int first, int last);
	void		rowsAboutToBeInserted(		const QModelIndex &parent, int first, int last);
	void		rowsAboutToBeRemoved(		const QModelIndex &parent, int first, int last);
	void		columnsInserted(			const QModelIndex &parent, int first, int last);
	void		columnsRemoved(				const QModelIndex &parent, int first, int last);
	void		rowsInserted(				const QModelIndex &parent, int first, int last);
	void		rowsRemoved(				const QModelIndex &parent, int first, int last);

	int			rowCount()								{ return _model->rowCount();	}
	int			columnCount()							{ return _model->columnCount(); }

	void		selectAll();
	void		clearEdit();
	void		edit(int row, int column);
	void		destroyEditItem(bool restoreItem=true);
	void		commitEdit(				int row, int column, QVariant editedValue);
	void		onDataModeChanged(bool dataMode);
	void		commitLastEdit();

	///Excel-style current-cell navigation. The current cell is the anchor of all keyboard interaction,
	///separate from the (range) selection and from the edit item.
	void		setCurrentCell(			int row, int col,	bool extend = false);
	void		moveCurrentCell(		int dRow, int dCol,	bool extend = false);
	void		moveCurrentCellWrap(	int direction); ///<Tab/Backtab: move with wrap-around at the row edges
	void		jumpEdge(				int dRow, int dCol,	bool extend = false); ///<Ctrl+arrows: jump to the edge of the current data region
	void		pageMoveCurrentCell(	int direction,		bool extend = false);
	void		startEditingCurrent(); ///<F2 / double-click
	void		typeIntoCurrentCell(	const QString & text); ///<typing on the current cell starts editing seeded with this text
	///Key handler for keys arriving from the in-cell editor (focus is with the editor's TextInput, not this item).
	///Handles commit-and-move (arrows/Enter/Tab), cancel (Escape) and page moves.
	void		handleEditKey(int key, int modifiers);
	void		cancelEdit(); ///<Escape: revert the edit (no commit!) and collapse the selection to the current cell
	void		commitFromEditor(); ///<commit the value currently in the edit item (if any)

	///Find & replace over the shown cells (the filtered rows x shown columns the user sees), walked
	///in view order. Matching is on the display text (Qt::DisplayRole, so label displays and the
	///empty-values marker included), case-insensitive unless matchCase. Virtual (blank) rows/columns
	///are never touched and computed columns are searched but never written.
	bool		findNext(const QString & searchText, bool matchCase = false, bool wholeWords = false);	///<scan from the cell after the current one, wrapping at the end; moves the current cell to the match
	bool		findPrev(const QString & searchText, bool matchCase = false, bool wholeWords = false);	///<same, backwards from the cell before the current one
	bool		replaceCurrent(const QString & searchText, const QString & replaceText, bool matchCase = false, bool wholeWords = false);	///<write the replacement through the model's setData (the in-cell editor path) and find the next match
	int			replaceAll(const QString & searchText, const QString & replaceText, bool matchCase = false, bool wholeWords = false);		///<replace every writable match in the selection when there is one, else the whole shown region, as ONE undo step; returns the number of cells replaced
	///Match counter for the find bar: "total" = number of matching cells (-1 when the shown region is
	///too large to count), "current" = 1-based position of the current cell among the matches (0 = not on one).
	QVariantMap	matchInfo(const QString & searchText, bool matchCase = false, bool wholeWords = false);
	///The find bar keeps its text/match-case/whole-words here so F3/Shift+F3 can repeat the search from keyPressEvent.
	void		rememberSearch(const QString & searchText, bool matchCase, bool wholeWords = false);
	void		clearFindMatch();	///< Drop the find-match color, e.g. when the find bar closes

	///Go-to: a bare integer (or "#<integer>") jumps to that 1-based row number (as shown in the row
	///header) in the current column, any other text is a column reference resolved case-insensitively
	///by name first and by title second. Unknown input changes nothing and returns false.
	bool		goTo(const QString & ref);
	bool		goToRow(int rowNumber);	///<1-based row number as shown in the row header; keeps the current column
	int			goToColumnNamed(const QString & ref);	///<jumps (keeping the current row) and returns the view column, -1 when not found

	///Mouse drag range selection: press starts it (anchor set, edit committed), dragging extends
	///from the anchor, release ends it. Ctrl-click toggles instead of dragging.
	void		beginDragSelect(		int row, int col,	bool ctrlCmdPressed);
	void		dragSelect(				int row, int col);
	void		endDragSelect();

	///The cell delegates forward raw mouse input; all press/drag semantics (plain press = select
	///+ anchor + draggable, shift = extend from the anchor and keep dragging, ctrl = toggle, no
	///drag) live here so the QML cannot re-anchor a selection by accident.
	void		pressCell(				int row, int col,	int modifiers);
	void		dragCell(				int row, int col,	int modifiers);
	void		releaseCell();

	///Column resize: the header delegates a drag on their edge handle; the width is only persisted
	///(through persistColumnWidth) when the drag ends. autoFitColumn drops the override again.
	void		beginColumnResize(		int column,			double globalX);
	void		updateColumnResize(		double globalX);
	void		endColumnResize();
	void		autoFitColumn(			int column);

protected:
	void		keyPressEvent(QKeyEvent * event)			override;
	bool		event(QEvent * event)						override;
	bool		acceptsKey(int key, int modifiers, const QString & text)	const;
	void		updateSelectionCache();
	void		computeSelectionStats();

	///Actions triggered by keyboard shortcuts; DataSetView implements the data-editing ones.
	virtual void	doCopy()				{}
	virtual void	doCut()					{}
	virtual void	doPaste()				{}
	virtual void	doUndo()				{}
	virtual void	doRedo()				{}
	virtual void	clearSelectedCells()	{}
	virtual void	fillDown()				{}
	virtual void	fillRight()				{}

	void		finishEdit(bool restoreItem = true);
	void		ensureCurrentCellVisible();
	int			lastDataRow()	;
	int			lastDataColumn()	;

	///Scan the shown cells in view order (row-major) from the cell after (or before) the current
	///one, wrapping at the ends, and make the first match the current cell.
	bool		_findInShownCells(const QString & searchText, Qt::CaseSensitivity caseSensitivity, bool forward, bool wholeWords = false);
	bool		_cellContains(	int row, int col, const QString & searchText, Qt::CaseSensitivity caseSensitivity, bool wholeWords = false) const;

	///Persist a user-dragged column width; DataSetView routes it to the Column (<= 0 = auto again).
	virtual void	persistColumnWidth(int column, int width) {}
	///Width-only layout update while a resize drag is in progress (see updateColumnResize): restyles
	///the live viewport items in place, because the full rebuild would cancel the drag's mouse grab.
	void			resizeColumnLive(int column);
	void		calculateCellSizesAndClear(bool clearStorage);
	void		determineCurrentViewPortIndices();
	void		storeAllItems() { storeOutOfViewItems(true); }
	void		iAmParent(QQuickItem *item);
    void		storeOutOfViewItems(bool all = false);
	void		buildNewLinesAndCreateNewItems();
	void		columnIndexSelectedApply(int columnIndex, std::function<void (int)> applyThis);
	void		columnIndexSelectedApply(int columnIndex, std::function<void (intset)> applyThis);

#ifdef ADD_LINES_PLEASE
	QSGNode *updatePaintNode(QSGNode *oldNode, UpdatePaintNodeData *data) override;
#endif
	float extraColumnWidth() { return !_extraColumnItem || expandDataSet() ? 0 : _extraColumnItem->width(); }

	QQuickItem *	createTextItem(int row, int col);
	void			storeTextItem(int row, int col, bool cleanUp = true);
	void			setTextItemInfo(int row, int col, QQuickItem * textItem);

	QQuickItem	*	createRowNumber(	int row);
	void			storeRowNumber(		int row);

	QQuickItem	*	createColumnHeader(	int col);
	void			storeColumnHeader(	int col);

	QQuickItem	*	createleftTopCorner();
	
	void			updateExtraColumnItem();
	void			positionEditItem(	int row, int col);

	QQmlContext *	setStyleDataItem(			QQmlContext * previousContext, bool active, size_t col, size_t row, bool emptyValLabel = true);
	QQmlContext *	setStyleDataRowNumber(		QQmlContext * previousContext, QString text, int row);
	QQmlContext *	setStyleDataColumnHeader(	QQmlContext * previousContext, QString text, int column, bool isComputed, bool isInvalidated, bool isFiltered,  QString computedError, int columnType, int computedColumnType);


	void			addLine(float x0, float y0, float x1, float y1);

	QSizeF			getTextSize(const QString& text)	const;
	QSizeF			getColumnSize(int col);
	QSizeF			getRowHeaderSize();
	void			clearCaches();
	virtual void	setRolenames();
	int				getRole(const std::string& roleName)														const;



protected:
	QAbstractItemModel									*	_model					= nullptr;
	QItemSelectionModel									*	_selectionModel			= nullptr;
	std::vector<QSizeF>										_cellSizes;							//[col]
	std::vector<double>										_colXPositions,						//[col][row]
															_dataColsMaxWidth;
	std::stack<ItemContextualized*>							_textItemStorage,
															_rowNumberStorage,
															_columnHeaderStorage;
	ItemCxsByIndex                  						_rowNumberItems,
															_columnHeaderItems;
	ItemCxsByColRow                                 		_cellTextItems;						//[col][row]
	std::vector<float>										_lines;
	QQuickItem											*	_leftTopItem			= nullptr,
														*	_extraColumnItem		= nullptr,
														*	_tableViewItem			= nullptr;
	QQmlComponent										*	_itemDelegate			= nullptr,
														*	_rowNumberDelegate		= nullptr,
														*	_columnHeaderDelegate	= nullptr,
														*	_leftTopCornerDelegate	= nullptr,
														*	_styleDataCreator		= nullptr,
														*	_editDelegate			= nullptr;
	ItemContextualized									*	_editItemContextual		= nullptr;
	QSGFlatColorMaterial									_material;
	std::map<size_t, std::map<size_t, unsigned char>>		_storedLineFlags;
	std::map<size_t, std::map<size_t, QString>>				_storedDisplayText;
	bool													_cacheItems				= false,
															_recalculateCellSizes	= false,
															_ignoreViewpoint		= true,
															_linesWasChanged		= false,
															_editing				= false;
	double													_dataRowsMaxHeight,
															_dataWidth				= -1,
															_rowNumberMaxWidth		= 0,
															_viewportX				= 0,
															_viewportY				= 0, 
															_viewportW				= 1, 
															_viewportH				= 1;
	int														_itemHorizontalPadding	= 8,
															_itemVerticalPadding	= 8,
															_previousViewportColMin = -1,
															_previousViewportColMax = -1,
															_previousViewportRowMin = -1,
															_previousViewportRowMax = -1,
															_viewportMargin			=  1,
															_currentViewportColMin	= -1,
															_currentViewportColMax	= -1,
															_currentViewportRowMin	= -1,
															_currentViewportRowMax	= -1,
															_prevEditRow			= -1,
															_prevEditCol			= -1,
															_maxColWidth			= -1,
															_currentRow				= -1,
															_currentCol				= -1,
															_selectionAnchorRow		= -1,
															_selectionAnchorCol		= -1;
	bool													_cancellingEdit			= false;
	QPoint													_selectionMinCache		= { -1, -1 },
															_selectionMaxCache		= { -1, -1 };
	QString													_selectionStats;
	bool													_selectionStatsQueued	= false;
	std::map<int, double>									_colWidthOverrides;					//[col] in-session width overrides, shadowing the persisted ones
	int														_resizingColumn			= -1;
	double													_resizeStartGlobalX		= 0,
															_resizeStartWidth		= 0;
	bool													_dragSelecting			= false;
	//A press/drag gesture is in flight (pressCell..releaseCell): while it is, a width-triggered
	//full relayout must be deferred to the release, because storing (hiding + unparenting) the
	//pooled items cancels the mouse grab mid-gesture - the press that commits an edit widening its
	//column would otherwise kill the very drag it started (see resizeColumnLive for the same quirk).
	bool													_pressActive			= false,
															_rebuildQueuedForPress	= false;
	size_t													_linesActualSize		= 0;
	int64_t													_selectScrollMs			= 0;
	std::vector<Json::Value>								_copiedColumns;
	QString													_lastJaspCopyIntoClipboard;
	std::vector<qstringvec>									_lastJaspCopyValues,
															_lastJaspCopyLabels;
	std::vector<boolvec>									_lastJaspCopySelect;
	QTimer												*	_delayViewportChangedTimer	= nullptr,
														*	_resetLessTimer				= nullptr;
	strintmap												_roleNameToRole;

	//The find bar's last search, kept so F3/Shift+F3 can repeat it from keyPressEvent while the
	//grid has the focus.
	QString													_findText;
	bool													_findMatchCase		= false;
	bool													_findWholeWords		= false;
	int														_findMatchRow		= -1,
															_findMatchCol		= -1;
	void													setFindMatch(int row, int col);

	
};



#endif // DATASETVIEWBASE_H
