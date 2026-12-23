#ifndef SCRIPTCONSTRUCTORVIEW_H
#define SCRIPTCONSTRUCTORVIEW_H

#include <QQuickItem>
#include <QPointer>
#include <QUndoStack>
#include <QSizeF>
#include <QHash>
#include <map>
#include "scriptconstructormodel.h"

class ScriptNodeItem;
class ScriptDropSpot;
class ScriptPalette;
class QAbstractItemModel;
class QKeyEvent;
class ColumnsModel;
class QQuickTextField;

///
/// C++ replacement for the old QML FilterConstructor / ComputedColumnsConstructor.
///
/// Owns a ScriptConstructorModel (the single source of truth for the formula tree, JSON and R
/// code) and renders it as a tree of QQuickItems. All formula logic lives in the model; this
/// class only renders, lays out, and forwards user gestures (drag/drop, inline editing, column
/// type changes) to the model.
class ScriptConstructorView : public QQuickItem, public ScriptColumnTypeProvider
{
	Q_OBJECT

	Q_PROPERTY( ScriptConstructorMode	mode					READ mode			WRITE setMode			NOTIFY modeChanged				)
	Q_PROPERTY( QString				constructorJson			READ constructorJson	WRITE setConstructorJson	NOTIFY constructorJsonChanged	)
	Q_PROPERTY( QString				rCode					READ rCode											NOTIFY rCodeChanged				)
	Q_PROPERTY( bool				somethingChanged		READ somethingChanged	WRITE setSomethingChanged	NOTIFY somethingChangedChanged	)
	Q_PROPERTY( bool				lastCheckPassed			READ lastCheckPassed								NOTIFY lastCheckPassedChanged	)
	Q_PROPERTY( bool				isColumnConstructor		READ isColumnConstructor							NOTIFY modeChanged				)
	Q_PROPERTY( bool				showGeneratedRCode		READ showGeneratedRCode	WRITE setShowGeneratedRCode	NOTIFY showGeneratedRCodeChanged)
	Q_PROPERTY( QAbstractItemModel* columnsModel			READ columnsModel		WRITE setColumnsModel		NOTIFY columnsModelChanged		)
	Q_PROPERTY( QString				filterErrorMsg			READ filterErrorMsg		WRITE setFilterErrorMsg		NOTIFY filterErrorMsgChanged	)
	Q_PROPERTY( qreal				desiredMinimumHeight	READ desiredMinimumHeight	NOTIFY desiredMinimumHeightChanged	)
	Q_PROPERTY( bool				canUndo					READ canUndo				NOTIFY canUndoChanged				)
	Q_PROPERTY( bool				canRedo					READ canRedo				NOTIFY canRedoChanged				)
	Q_PROPERTY( bool				deferUntilVisible		READ deferUntilVisible		WRITE setDeferUntilVisible	NOTIFY deferUntilVisibleChanged	)
	///< the bare-name fallback namespace of the editor hosting this
	///  constructor - the edited filter (FilterWindow), the selected compute filter
	///  (ComputeColumnWindow). The column palette is the dataset accordion over
	///  Workspace::paletteCatalog(): the CONTEXT filter's namespace renders
	///  BARE (its dataset's columns as plain prototypes), every other filter's columns render
	///  stamped with their source slice. -1 = no context: nothing is bare.
	Q_PROPERTY( int					contextFilterId			READ contextFilterId		WRITE setContextFilterId	NOTIFY contextFilterIdChanged	)
	///< Superseded by the accordion: the context filter's namespace is the bare one there
	///  (both editor kinds render their columns through it), so the palette build no longer
	///  branches on this. Retained for QML compatibility (the constructors still bind it).
	Q_PROPERTY( bool				bareColumnsFromContext	READ bareColumnsFromContext	WRITE setBareColumnsFromContext	NOTIFY bareColumnsFromContextChanged )

public:
	explicit ScriptConstructorView(QQuickItem * parent = nullptr);

	ScriptConstructorModel	*	model() { return &_model; }

	ScriptConstructorMode	mode() const { return _model.mode(); }
	void					setMode(ScriptConstructorMode mode);

	QString				constructorJson() const;
	void				setConstructorJson(const QString & json);

	QString				rCode() const;

	bool				somethingChanged() const { return _somethingChanged; }
	void				setSomethingChanged(bool v);

	bool				lastCheckPassed() const { return _lastCheckPassed; }
	bool				isColumnConstructor() const { return _model.mode() != ScriptConstructorMode::Filter; }

	bool				showGeneratedRCode() const { return _showGeneratedRCode; }
	void				setShowGeneratedRCode(bool v);

	QAbstractItemModel*	columnsModel() const { return _columnsModel; }
	void				setColumnsModel(QAbstractItemModel * m);

	QString				filterErrorMsg() const { return _filterErrorMsg; }
	void				setFilterErrorMsg(const QString & msg);

	qreal				desiredMinimumHeight() const;

	void				setColumnTypeProvider(const ScriptColumnTypeProvider * p) { _model.setColumnTypeProvider(p); }
	void				setUndoStack(QUndoStack * s) { _model.setUndoStack(s); }

	// ScriptColumnTypeProvider: resolve a column's actual type from the columns model.
	int					columnType(const std::string & columnName) const override;

	///< The dataset this constructor is linked with by default: the CONTEXT filter's dataset
	///  (the edited filter's for FilterWindow, the compute filter's for ComputeColumnWindow,
	///  the input filter's for the dataset constructor); without a context the shown dataset.
	///  NOT the same as shownDataSet in general. The palette renders PLAIN names for
	///  everything from here - the D<dsId>.F<filterId> / D<dsId>."title" shorthand is only
	///  for dropped nodes whose source dataset differs.
	int					contextDataSetId() const;

	// Cached (O(1)) column info used by ScriptNodeItem while building tooltips.
	QString				columnDescription(const QString & name) const;
	QString				columnTransformedPreview(const QString & name, int transformedTo) const;

	// --- QML-callable API mirroring the old constructors ---
	Q_INVOKABLE bool	checkAndApply();
	Q_INVOKABLE void	initializeFromJSON(const QString & json = QString());
	Q_INVOKABLE bool	jsonChanged() const;
	Q_INVOKABLE QString returnFilterJSON() const;
	Q_INVOKABLE void	undo();
	Q_INVOKABLE void	redo();

	bool				canUndo() const { return _localUndoStack.canUndo(); }
	bool				canRedo() const { return _localUndoStack.canRedo(); }

	bool				deferUntilVisible() const { return _deferUntilVisible; }
	void				setDeferUntilVisible(bool v);

	int					contextFilterId() const { return _contextFilterId; }
	void				setContextFilterId(int id);

	bool				bareColumnsFromContext() const { return _bareColumnsFromContext; }
	void				setBareColumnsFromContext(bool v);

	// Builds the chrome (idempotent). Called at completion when visible or deferred
	// until the view first becomes visible (deferUntilVisible).
	void				ensureChromeBuilt();
	Q_INVOKABLE void	requestBuild() { if(_componentComplete) ensureChromeBuilt(); }

	// --- used by ScriptNodeItem / ScriptDropSpot ---
	qreal				blockDim() const;
	qreal				fontPixelSize() const;
	qreal				spacing() const;

	///< The constructor's text font: the theme's interface font at this view's own (rounded)
	///  pixel size. The one font factory for the chrome and, through ScriptNodeItem's
	///  viewFont(), for every node item leaf - so a rescale cannot produce two conventions.
	QFont				constructorFont(bool bold = false) const;

	QQuickItem		*	scriptArea() const { return _scriptArea; }

	void				nodeEdited();
	void				refresh() { rebuildFormulaItems(); }

	///< Re-stacks the column palette's flat entry list from the children's current heights
	///  (the hover-grow affordance changes one entry's height, the ones below must move).
	///  Pure geometry: no item is created or destroyed, so it is safe under the cursor (a
	///  rebuild here would kill the hovered item - the palette-rebuild landmine).
	///  Called by the palette's hover-aware items (dataset headers, filter entries).
	void				relayoutPaletteEntries();
	ScriptNodeItem	*	makeNodeItem(ScriptNode * node, QQuickItem * parent);

	/// Non-droppable prototype item for the palette / operator bar (positions and max-width
	/// bookkeeping are done by the caller). `maxTextWidth` (0 = uncapped) elides text that does
	/// not fit, so that one very long entry cannot widen the whole palette.
	ScriptNodeItem	*	addPrototypeItem(ScriptNode * proto, QQuickItem * content, qreal maxTextWidth = 0);

	// --- drag & drop orchestration (called by ScriptNodeItem / palette items) ---
	void				startDragExisting(ScriptNodeItem * item, const QPointF & scenePos);
	void				startDragNew(ScriptNode * newNode, const QPointF & scenePos);
	void				spawnFromPrototype(ScriptNode * proto, const QPointF & scenePos);
	void				dragMove(const QPointF & scenePos);
	void				endDrag(const QPointF & scenePos);
	ScriptDropSpot	*	dropSpotAt(const QPointF & scenePos, ScriptNodeItem * dragged = nullptr) const;

	/// Resolves the "best" drop spot for a node at a scene position: a precise hit on an
	/// accepting spot wins (the per-row ROOT spots included - they are the only way to
	/// place a node as its own row); otherwise the leftmost accepting empty slot of the
	/// formula under the cursor; otherwise the topmost-then-leftmost accepting empty slot
	/// of the whole constructor; otherwise nullptr (caller falls back to root insertion /
	/// gobble-left). The root spots never take part in those fallbacks: a drop that misses
	/// them keeps the absorb-into-formula behavior.
	ScriptDropSpot	*	bestDropSpotFor(ScriptNode * node, const QPointF & scenePos, ScriptNodeItem * dragged) const;

	void				collectDropSpots(QList<ScriptDropSpot*> & out) const;

	signals:
	void				modeChanged();
	void				constructorJsonChanged();
	void				rCodeChanged(QString rScript);
	void				somethingChangedChanged();
	void				lastCheckPassedChanged();
	void				showGeneratedRCodeChanged();
	void				columnsModelChanged();
	void				filterErrorMsgChanged();
	void				desiredMinimumHeightChanged();
	void				canUndoChanged();
	void				canRedoChanged();
	void				deferUntilVisibleChanged();
	void				contextFilterIdChanged();
	void				bareColumnsFromContextChanged();

	/// Emitted when the user applies a valid formula. The surrounding window persists it
	/// (FilterModel::applyConstructorJson or Column::setConstructorJson/setRCode).
	void				applyRequested(QString json, QString rCode);

protected:
	void				componentComplete() override;
	void				geometryChange(const QRectF & newGeometry, const QRectF & oldGeometry) override;
	void				itemChange(ItemChange change, const ItemChangeData & value) override;
	void				keyPressEvent(QKeyEvent * event) override;

private:
	void				buildChrome();
	void				buildOperatorBar();
	void				buildColumnPalette();
	void				buildFunctionPalette();
	void				rebuildFormulaItems();
	void				clearFormulaItems();
	void				_clearPaletteChildren(QQuickItem * palette);
	void				layoutAll();
	void				layoutScriptArea();
	void				refreshHint();
	void				setHintText(const QString & text);
	QString				defaultHintText() const;

	///< Live rescaling: the metrics all derive from JaspTheme::uiScale(), which follows the
	///  preferences' zoom. scheduleUiScaleRefresh() is the queued slot the preferences'
	///  uiScaleChanged lands on (the DataSetViewBase::resetItems pattern: queued, so the
	///  theme handlers that refresh uiScale() run first); refreshUiScaleMetrics() then
	///  rebuilds everything that baked the old metrics - guarded on a real change, so an
	///  unchanged scale never relayouts.
	void				scheduleUiScaleRefresh();
	void				refreshUiScaleMetrics();
	void				applyChromeMetrics();
	qreal				currentUiScale() const;

	/// Accordion fold toggles (called from the palette items' click callbacks): view-local
	/// state only - folding never touches Workspace::setShownDataSet. Both defer the rebuild
	/// through schedulePaletteRebuild (no palette destruction under a live mouse press).
	void				togglePaletteDataSet(int dataSetId);
	void				togglePaletteFilter(int dataSetId, int filterId);

	/// Seeds the ComputedDataSet constructor's default slate (one empty data.frame row) when
	/// the model serializes to zero formulas, and marks the seeded state as the clean
	/// baseline (_lastAppliedJson tracks it: jsonChanged() stays false, Apply not lit).
	/// Returns whether it actually seeded (its reset() then re-renders the items through the
	/// reset connection, so the caller need not rebuild).
	bool				seedComputedDataSetIfEmpty();

	void				clearHover();

	/// Aborts an in-flight drag and cleans up its item (+ an unowned freshly-spawned node).
	/// Called when a model reset or palette rebuild invalidates the drag context.
	void				cancelDrag();

	/// Restores the dirty flag after an undo/redo: the constructor is only dirty when the
	/// tree differs from what was last applied (fromJson always emits changed()).
	void				syncDirtyFlag();

	void				updateBackgroundDecoration();

	// One-pass column cache (name -> type/index/description); keeps columnType() and the
	// palette/tooltip builds O(1) per column instead of O(N) scans per column.
	void				rebuildColumnCache();
	void				schedulePaletteRebuild();

	ScriptConstructorModel					_model;

	// Local undo for in-progress constructor editing (separate from the dataset's UndoStack).
	QUndoStack								_localUndoStack;

	QPointer<QQuickItem>					_background,
											_backgroundDecoration,
											_operatorBar,
											_operatorBarContent,
											_scriptArea,
											_scriptColumn,
											_trash,
											_trashIcon,
											_hint,
											_rCodeDisplay,
											_columnSearchBox,
											_functionSearchBox;
	// The TextFields inside the two search boxes (forward-declared: only the .cpp touches them).
	QPointer<QQuickTextField>				_columnSearchInput,
											_functionSearchInput;
	QPointer<ScriptPalette>					_columnPalette,
											_functionPalette;
	std::map<ScriptNode*, ScriptNodeItem*>	_nodeItems;
	QList<ScriptNodeItem*>					_rootItems;
	///< The per-row "own row" drop spots (view-owned, no model node): one below each
	///  formula row ("insert after this row"), a single default one when there are no
	///  formulas. They only ever match a PRECISE drop hit - never the bestDropSpotFor
	///  fallbacks - so a drop that misses them keeps the absorb-into-formula behavior.
	QList<ScriptDropSpot*>					_rootDropSpots;
	qreal									_columnPaletteContentWidth	= 0,
											_functionPaletteContentWidth = 0;
	QString									_columnSearchQuery,
											_functionSearchQuery;

	// Accordion fold state of the column palette (id-based, so a rebuild that re-resolves the
	// catalog from fresh workspace data preserves it). -1 = nothing open. UNTIL the user folds
	// something themselves the fold state re-seeds on every rebuild (it follows the constructor's
	// context); the first user fold latches it (_userFoldedAccordion), and switching the
	// constructor's context (setContextFilterId) releases the latch again so the new context
	// lands in view.
	int										_openDataSetId	= -1,
											_openFilterId	= -1;
	bool									_userFoldedAccordion	= false;

	// Column lookup caches, rebuilt in a single pass (see rebuildColumnCache()).
	QHash<QString,int>						_columnTypesByName,
											_columnIndexByName;
	QHash<QString,QString>					_columnDescriptionsByName;
	int										_nameRole	= -1,
											_typeRole	= -1;
	bool									_paletteRebuildScheduled = false,
											_hintRelayoutScheduled	 = false,
											_uiScaleRefreshScheduled = false;

	// The ui scale the current layout was built with; refreshUiScaleMetrics() only rebuilds
	// on a real change (no relayout storm). -1 = the chrome was never built.
	qreal									_appliedUiScale = -1;

	QAbstractItemModel				*		_columnsModel = nullptr;

	// Natural size of the background watermark image, cached on load (the Image's
	// sourceSize = 2x binding makes implicitWidth follow width afterwards).
	QSizeF									_backgroundImageSize;

	// Last emitted desiredMinimumHeight(); layoutAll() emits desiredMinimumHeightChanged()
	// only when the value actually changes (the property itself is READ-only).
	qreal									_lastDesiredMinimumHeight = -1;

	// drag state
	QPointer<ScriptNodeItem>				_draggedItem;
	QPointF									_dragOffset;
	QPointer<ScriptDropSpot>				_hoveredSpot;
	bool									_dragIsNew = false;

	bool									_somethingChanged	= false,
											_lastCheckPassed		= true,
											_showGeneratedRCode	= false,
											_chromeBuilt			= false,
											_deferUntilVisible		= false,
											_bareColumnsFromContext	= false,
											_componentComplete		= false;
	int										_contextFilterId		= -1;
	QString									_lastAppliedJson;
	QString									_filterErrorMsg;
	QString									_hintText;
};

#endif // SCRIPTCONSTRUCTORVIEW_H
