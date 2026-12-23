#ifndef SCRIPTNODEITEM_H
#define SCRIPTNODEITEM_H

#include <QQuickItem>
#include <QPointer>
#include <QtQuick/private/qquickimage_p.h>
#include <functional>
#include "scriptconstructormodel.h"

class ScriptConstructorView;
class ScriptNodeItem;
class QQuickTextInput;
class QQuickText;

///Marks a C++-built QQuickItem as an accessibility-tree entry: QtQuick's tree traversal keys
///on QQuickItemPrivate's isAccessible flag (an interface alone is never enumerated), so every
///palette entry and search field that should be reachable gets this. Announces ObjectCreated.
void markItemAccessible(QQuickItem * item);

///
/// QQuickImage with the settings the constructor used in its inline-QML Image component:
/// asynchronous loading (decode off the GUI thread) and PreserveAspectFit, plus a
/// sourceSize of 2x the item size so watermarks/icons stay crisp (replicates the old
/// `sourceSize.width: width * 2` binding; for fixed-size icon leaves the 2x sourceSize is
/// harmless as before).
///
class ScriptImage : public QQuickImage
{
	Q_OBJECT

public:
	explicit ScriptImage(QQuickItem * parent = nullptr);

protected:
	void			geometryChange(const QRectF & newGeometry, const QRectF & oldGeometry) override;
};

///
/// A single drop slot in the constructor. Visually a rounded placeholder that can hold one
/// ScriptNodeItem. All drop-validation logic lives in the model; this class only renders state.
class ScriptDropSpot : public QQuickItem
{
	Q_OBJECT

public:
	explicit ScriptDropSpot(ScriptConstructorView * view, QQuickItem * parent = nullptr);

	void				setTarget(const DropTarget & target);
	const DropTarget &	target() const { return _target; }

	///< Overrides the empty spot's default size (blockDim*3 x blockDim). Used by the view's
	///  root drop spots, whose item spans the whole inter-row gap so the hit area is
	///  contiguous with the rows around it (a vertical drag sweep never falls in a dead
	///  band between two rows).
	void				setDefaultSize(const QSizeF & size);

	void				setFilledItem(ScriptNodeItem * item);
	ScriptNodeItem	*	filledItem() const { return _filled; }
	void				clearFilled();

	/// Drag-hover highlight (green marker); the red error state is marked via setError.
	void				setHoverState(bool hovered);
	void				setError(bool error);
	void				setAcceptsDrops(bool accepts);
	void				setDefaultText(const QString & text);

	void				layout();

protected:
	void				mousePressEvent(QMouseEvent * event) override;
	bool				eventFilter(QObject * obj, QEvent * event) override;

private slots:
	void				onInputEditingFinished();

private:
	QQuickItem	*	ensurePlaceholder();
	QQuickItem	*	ensureMarker();
	QQuickItem	*	ensureInput();
	void			parseAndCreateLiteral();
	QSizeF			defaultSpotSize() const;

	ScriptConstructorView	*	_view		= nullptr;
	DropTarget					_target;
	QPointer<ScriptNodeItem>	_filled;
	QPointer<QQuickItem>		_placeholder;
	QPointer<QQuickItem>		_marker;
	QPointer<QQuickItem>		_input;
	QString						_defaultText	= "...";
	QSizeF						_defaultSize;				///< invalid = the blockDim-based default
	bool						_acceptsDrops	= true;
	bool						_error			= false;
	bool						_cancelEdit		= false;
};

///
/// The trash zone at the bottom-right of the script area: a transparent hit-zone with the
/// trashcan icon on top. Hovering shows a tooltip; double-clicking erases the entire slate
/// and applies the emptied filter (mirrors the old DropTrash.qml).
class ScriptTrashItem : public QQuickItem
{
	Q_OBJECT

public:
	explicit ScriptTrashItem(ScriptConstructorView * view, QQuickItem * parent = nullptr);

	void			setToolTipText(const QString & text) { _toolTipText = text; }

#ifdef JASP_TESTHOOKS
	// Test/debug counters: incremented on delivery of the corresponding event, so tests (and
	// the "visible but unclickable" diagnostics) can verify delivery deterministically.
	// Compiled in only when JASP_TESTHOOKS is defined (BUILD_TESTS builds); the class layout
	// differs with and without the define, so the flag is set PUBLIC on JASPDesktopLib (see
	// Desktop/CMakeLists.txt) to keep library and consumers consistent.
	int				debugPressCount		= 0;
	int				debugDoubleClickCount	= 0;
#endif

protected:
	void			mousePressEvent(QMouseEvent * event) override;
	void			mouseDoubleClickEvent(QMouseEvent * event) override;
	void			hoverEnterEvent(QHoverEvent * event) override;
	void			hoverLeaveEvent(QHoverEvent * event) override;

private:
	ScriptConstructorView	*	_view = nullptr;
	QString						_toolTipText;
};

///
/// The dataset header of the accordion column palette: the dataset title with the spreadsheet
/// glyph. NOT draggable - a plain click (press + release without a real drag) folds/unfolds via
/// the callback the view installs; there is no expander icon, the fold affordance is the
/// hover-grow on CLOSED headers (the entries below re-stack); the tooltip carries the full
/// title so an elided one stays reachable.
class ScriptPaletteDatasetHeader : public QQuickItem
{
	Q_OBJECT

public:
	explicit ScriptPaletteDatasetHeader(ScriptConstructorView * view, QQuickItem * parent = nullptr);

	void			setTitle(const QString & title);
	void			setOpen(bool open);
	///< Caps the title's text width like the palette items' maxTextWidth: longer titles are
	///  elided and carried by the tooltip instead (one long dataset name must not widen the
	///  whole palette).
	void			setMaxTextWidth(qreal maxTextWidth) { _maxTextWidth = maxTextWidth; relayout(); }
	void			setOnClick(std::function<void()> onClick) { _onClick = std::move(onClick); }

	void			layout();
	qreal			preferredWidth() const { return _preferredWidth; }
	qreal			preferredHeight() const { return _preferredHeight; }

	///< The display title (what AT reads as the button's name); empty until setTitle.
	QString			title() const { return _title; }
	///< The click action, exposed for accessibility's press action (a plain invocation of the
	///  fold toggle, no mouse state involved).
	void			activate() { if(_onClick) _onClick(); }

protected:
	void			mousePressEvent(QMouseEvent * event) override;
	void			mouseMoveEvent(QMouseEvent * event) override;
	void			mouseReleaseEvent(QMouseEvent * event) override;
	void			hoverEnterEvent(QHoverEvent * event) override;
	void			hoverLeaveEvent(QHoverEvent * event) override;

private:
	void			ensureLeaves();
	void			relayout();

	ScriptConstructorView	*	_view = nullptr;
	QPointer<QQuickText>		_text;
	QPointer<ScriptImage>		_dsIcon;		///< the dataset glyph in front of the title
	std::function<void()>		_onClick;
	QString						_title;
	QPointF						_pressScenePos;
	qreal						_preferredWidth	= 0,
								_preferredHeight = 0,
								_maxTextWidth	= 0;
	bool						_open		= false,
								_moved		= false,
								_hovered	= false;	///< the hover-grow affordance (the fold hint)
};

///
/// Visual representation of a single ScriptNode. Creates native QtQuick leaf items
/// (QQuickText, ScriptImage, QQuickTextInput, QQuickCheckBox) for its content plus
/// ScriptDropSpot children for its slots, and lays them out. Contains no formula logic:
/// it only renders and forwards gestures to the view.
class ScriptNodeItem : public QQuickItem
{
	Q_OBJECT

	Q_PROPERTY(QString toolTip READ toolTip WRITE setToolTip NOTIFY toolTipChanged)

public:
	explicit ScriptNodeItem(ScriptConstructorView * view, ScriptNode * node, QQuickItem * parent = nullptr);
	~ScriptNodeItem() override;

	ScriptNode	*	node() const { return _node; }

	void			rebuild();
	void			layout();

	qreal			preferredWidth() const { return _preferredWidth; }
	qreal			preferredHeight() const { return _preferredHeight; }

	bool			shouldDrag(qreal x) const;
	QList<ScriptDropSpot*> dropSpots() const { return _dropSpots; }

	void			setAcceptsDrops(bool accepts);
	bool			acceptsDrops() const { return _acceptsDrops; }

	void			setNested(bool nested);

	/// Caps the width of this item's text leaves: text that does not fit is elided and the
	/// full text moves into the tooltip. 0 (the default) means no cap. Used for the column
	/// palette, where one very long column name would otherwise widen the whole palette.
	void			setMaxTextWidth(qreal maxTextWidth) { _maxTextWidth = maxTextWidth; }

	///< Opt-in click-before-drag mode for palette prototypes that must answer a plain click
	///  (the accordion's filter entries fold/unfold) while still spawning the normal drag when
	///  the press MOVES: the press only grabs and records, the spawn happens on the first move
	///  beyond blockDim()/2, and a release without one runs the callback instead.
	void			setClickBeforeDrag(std::function<void()> onClick) { _onClick = std::move(onClick); }

	///< Opt-OUT of the drag half of click-before-drag: the item stays clickable (folds) but a
	///  moving press never spawns a drag. For the accordion's filter entries whose drop could
	///  never run anyway - the context filter is the run's own slice, so dropping it is the
	///  circular self-reference the engine rejects loudly. Clickable, like the dataset headers.
	void			setDragEnabled(bool draggable) { _draggable = draggable; }

	///< Opt-in hover-grow affordance for the palette's foldable prototypes (the accordion's
	///  filter entries, like the dataset headers): hovering slightly increases the item's
	///  height and re-stacks the entries below - the fold hint the expander icon used to give.
	void			setHoverGrow(bool grow) { _hoverGrow = grow; }

	QString			toolTip() const { return _toolTip; }
	void			setToolTip(const QString & toolTip);

	///< What assistive technology reads as the item's name: the label text leaf (a palette
	///  prototype has exactly one), falling back to the tooltip for input-based nodes.
	QString			accessibleName() const;
	///< True when the item carries a click action (the foldable filter entries) - drives the
	///  accessibility role and press action.
	bool			hasClickAction() const { return static_cast<bool>(_onClick); }
	///< The click action, exposed for accessibility's press action (a plain invocation of the
	///  fold toggle, no mouse state involved).
	void			activate() { if(_onClick) _onClick(); }

signals:
	void			toolTipChanged();

protected:
	void				mousePressEvent(QMouseEvent * event) override;
	void				mouseMoveEvent(QMouseEvent * event) override;
	void				mouseReleaseEvent(QMouseEvent * event) override;
	void				mouseDoubleClickEvent(QMouseEvent * event) override;
	void				hoverEnterEvent(QHoverEvent * event) override;
	void				hoverMoveEvent(QHoverEvent * event) override;
	void				hoverLeaveEvent(QHoverEvent * event) override;
	bool				eventFilter(QObject * obj, QEvent * event) override;

private slots:
	void			onLiteralEditFinished();
	void			onBooleanToggled();
	void			onLabelEditFinished();

private:
	QQuickItem	*	makeText(const QString & text, bool bold = false);
	QQuickItem	*	makeImage(const QString & iconFile);
	QQuickItem	*	makeParenText(const QString & text);
	QQuickItem	*	makeComma();
	QQuickText	*	makeArgLabel(const QString & label);
	ScriptDropSpot* makeDropSpot(const DropTarget & target, const QString & placeholder);
	void			clearLeaves();
	void			addLeaf(QQuickItem * leaf);

	///< Builds and opens the column's type menu (all used types, the current one checked, the
	///  types this context cannot serve disabled) at `pos`, in THIS item's coordinates.
	void			openTypeMenu(const QPointF & pos);

	///< The column's stored type: an outward node looks it up in the REFERENCED dataset (the
	///  type provider only knows the own dataset's columns), the own dataset's columns come
	///  from the provider.
	int				columnActualType(ScriptNodeColumn * col) const;
	///< Whether the type menu may offer `t` on this column: the slot's specs, plus the
	///  numeric-delivery limit (a string-based column cannot serve date/datetime/currency).
	bool			typeIconAllowed(int t, int actualType, const intset & slotAllowed) const;

	///< The slot whose argument-name leaf contains `localPos` (a position in THIS item's
	///  coordinates), or -1. Only datasetOnly row functions render label leaves.
	int				labelSlotAt(const QPointF & localPos) const;
	///< Opens the inline argument-name editor over slot's label leaf (Escape cancels,
	///  focus loss commits - like the literal editors).
	void			openLabelEditor(int slot);
	QQuickTextInput	*	ensureLabelInput();

	qreal			textWidth(QQuickItem * textItem) const;

	/// (Re)builds the hover tooltip from the node; also called from layout() when the elision
	/// of a text leaf changes, since an elided item carries its full text in the tooltip.
	void			refreshToolTip();

	ScriptConstructorView		*	_view = nullptr;
	QPointer<ScriptNode>			_node;
	QList<QQuickItem*>			_leaves;
	QList<QQuickItem*>			_argumentCommas;
	QList<QQuickItem*>			_argumentLabels;	///< per-slot name leaves (datasetOnly row functions)
	QList<ScriptDropSpot*>		_dropSpots;
	QPointer<QQuickTextInput>	_labelInput;
	int							_labelSlot		= -1;
	bool						_cancelLabelEdit	= false;
	bool						_typeMenuClick		= false;	///< the press was on the type icon: the release opens the type menu
	QPointer<QQuickItem>		_openParen,
								_closeParen,
								_overline,
								_fractionBar;
	qreal						_preferredWidth		= 0,
								_preferredHeight	= 0,
								_maxTextWidth		= 0;
	bool						_acceptsDrops		= true,
								_nested				= false,
								_showParens			= false,
								_textElided			= false,
								_hoverGrow			= false,
								_hovered			= false;
	QString						_toolTip;

	// click-before-drag state (only used when _onClick is set)
	std::function<void()>		_onClick;
	QPointF						_pressScenePos;
	bool						_clickSpawned	= false,
								_draggable		= true;
};

///
/// Scrollable container for palette items (columns/functions/operators).
/// Supports mouse-wheel scrolling and drag-to-scroll on empty background areas.
class ScriptPalette : public QQuickItem
{
	Q_OBJECT

public:
	explicit ScriptPalette(QQuickItem * parent = nullptr);

	QQuickItem	*	content() const { return _content; }
	void			setContentHeight(qreal height);

protected:
	void			wheelEvent(QWheelEvent * event) override;
	void			mousePressEvent(QMouseEvent * event) override;
	void			mouseMoveEvent(QMouseEvent * event) override;
	void			mouseReleaseEvent(QMouseEvent * event) override;
	void			geometryChange(const QRectF & newGeometry, const QRectF & oldGeometry) override;

private:
	void			clampScroll();

	QQuickItem	*	_content = nullptr;
	qreal			_scrollY = 0;
	bool			_dragScrolling = false;
	qreal			_dragStartY = 0,
					_dragStartScroll = 0;
};

#endif // SCRIPTNODEITEM_H
