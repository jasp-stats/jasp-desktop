#include "scriptnodeitem.h"
#include "scriptconstructorview.h"
#include "jasptheme.h"
#include "qutils.h"
#include "data/columnsmodel.h"
#include "workspace.h"
#include "filter.h"
#include "timers.h"

// Leaf items are constructed natively (these classes live in the QtQuick/QtQuickTemplates2
// private headers; both libraries are linked by JASPDesktopLib).
#include <QtQuick/private/qquicktext_p.h>
#include <QtQuick/private/qquickrectangle_p.h>
#include <QtQuick/private/qquicktextinput_p.h>
#include <QtQuickTemplates2/private/qquickcheckbox_p.h>
#include <QtQuick/private/qquickrectangle_p.h>
#include <QtQuick/private/qquicktextinput_p.h>
#include <QtQuickTemplates2/private/qquickcheckbox_p.h>
#include <QtQuickTemplates2/private/qquicktextfield_p.h>
#include <QtQuick/private/qquickitem_p.h>
#if QT_VERSION >= QT_VERSION_CHECK(6, 11, 0)
#include <QtQuick/private/qaccessiblequicktextinput_p.h> //split out (and exported) only since Qt 6.11
#endif
#include <QtQuick/private/qquickmousearea_p.h>
#include <QtQuickEffects/private/qquickrectangularshadow_p.h>
#include <QtQml/qqmlcontext.h>
#include <QtQml/QQmlEngine>

#include <QAccessible>
#include <QAccessibleObject>
#include <QCoreApplication>
#include <QFontMetricsF>
#include <QEvent>
#include <QKeyEvent>
#include <QMouseEvent>
#include <QWheelEvent>
#include <QHoverEvent>
#include <QToolTip>
#include <algorithm>

// JaspTheme::currentTheme() is null until a theme exists (and again after the last one is
// destroyed), so every access must be guarded.
static QFont viewFont(ScriptConstructorView * view, bool bold = false)
{
	// The view owns the font metric (theme family + the constructor's qRound'ed pixel size,
	// see ScriptConstructorView::constructorFont) so a rescale cannot produce two font
	// conventions. The view-less fallback is only reachable from degenerate callers.
	if(!view)
	{
		QFont f;
		f.setPixelSize(qRound(16.0));
		return f;
	}
	return view->constructorFont(bold);
}

static QString themeIconPath()
{
	if(JaspTheme * t = JaspTheme::currentTheme())
		return t->iconPath();
	return QString();
}

// =====================================================================================
// ScriptPalette
// =====================================================================================

ScriptPalette::ScriptPalette(QQuickItem * parent)
	: QQuickItem(parent)
{
	setClip(true);
	setAcceptedMouseButtons(Qt::LeftButton);
	_content = new QQuickItem(this);
	_content->setParentItem(this);
	_content->setX(0);
	_content->setY(0);
}

void ScriptPalette::setContentHeight(qreal height)
{
	if(_content)
		_content->setHeight(height);
	clampScroll();
}

void ScriptPalette::clampScroll()
{
	if(!_content) return;

	qreal maxScroll = std::max(qreal(0), _content->height() - height());
	if(_scrollY < 0) _scrollY = 0;
	if(_scrollY > maxScroll) _scrollY = maxScroll;
	_content->setY(-_scrollY);
}

void ScriptPalette::wheelEvent(QWheelEvent * event)
{
	qreal step = event->angleDelta().y() / 120.0;
	_scrollY -= step * 3.0 * 20.0; // a few lines per notch
	clampScroll();
	event->accept();
}

void ScriptPalette::mousePressEvent(QMouseEvent * event)
{
	// Only reached when the press lands on empty palette background (child
	// prototype items accept their own presses to start drags).
	if(event->button() == Qt::LeftButton)
	{
		_dragScrolling = true;
		_dragStartY = event->scenePosition().y();
		_dragStartScroll = _scrollY;
		grabMouse();
		event->accept();
	}
	else
		event->ignore();
}

void ScriptPalette::mouseMoveEvent(QMouseEvent * event)
{
	if(_dragScrolling)
	{
		_scrollY = _dragStartScroll - (event->scenePosition().y() - _dragStartY);
		clampScroll();
		event->accept();
	}
	else
		event->ignore();
}

void ScriptPalette::mouseReleaseEvent(QMouseEvent * event)
{
	if(_dragScrolling)
	{
		_dragScrolling = false;
		ungrabMouse();
		event->accept();
	}
	else
		event->ignore();
}

void ScriptPalette::geometryChange(const QRectF & newGeometry, const QRectF & oldGeometry)
{
	QQuickItem::geometryChange(newGeometry, oldGeometry);
	if(newGeometry.size() != oldGeometry.size())
	{
		if(_content)
			_content->setWidth(newGeometry.width());
		clampScroll();
	}
}

// =====================================================================================
// ScriptImage
// =====================================================================================

ScriptImage::ScriptImage(QQuickItem * parent)
	: QQuickImage(parent)
{
	// NB: the old inline-QML Image component also wrote smooth: true; that property was
	// removed from Qt 6 Images (the write was a no-op warning), so there is nothing to set.
	setAsynchronous(true);
	setFillMode(QQuickImage::PreserveAspectFit);

	// Items constructed in C++ have no QQmlContext, which leaves qmlEngine(this) null; the
	// QQuickPixmap loader then completes with an *empty* pixmap (status Ready, painted 0x0).
	// Attach the visual parent's context so image loading behaves exactly like QML-created
	// Images (same pattern as datasetviewbase.cpp / rowcontrols.cpp).
	if(parent)
		if(QQmlContext * context = qmlContext(parent))
			QQmlEngine::setContextForObject(this, context);
}

void ScriptImage::geometryChange(const QRectF & newGeometry, const QRectF & oldGeometry)
{
	QQuickImage::geometryChange(newGeometry, oldGeometry);

	// Keep sourceSize = 2x size (the old `sourceSize.width: width * 2` binding) so the
	// watermark stays crisp; for fixed-size icons the 2x sourceSize is harmless as before.
	if(newGeometry.size() != oldGeometry.size())
		setSourceSize(QSize(qRound(newGeometry.width() * 2), qRound(newGeometry.height() * 2)));
}

// =====================================================================================
// ScriptDropSpot
// =====================================================================================

QSizeF ScriptDropSpot::defaultSpotSize() const
{
	if(_defaultSize.isValid())
		return _defaultSize;

	return QSizeF(_view ? _view->blockDim() * 3 : 60, _view ? _view->blockDim() : 20);
}

void ScriptDropSpot::setDefaultSize(const QSizeF & size)
{
	_defaultSize = size;
}

ScriptDropSpot::ScriptDropSpot(ScriptConstructorView * view, QQuickItem * parent)
	: QQuickItem(parent)
	, _view(view)
{
	const QSizeF def = defaultSpotSize();
	setImplicitWidth(def.width());
	setImplicitHeight(def.height());
	setAcceptedMouseButtons(Qt::LeftButton);

	// See ScriptNodeItem ctor: keep the view's context through the C++-built tree.
	if(view)
		if(QQmlContext * context = qmlContext(view))
			QQmlEngine::setContextForObject(this, context);
}

void ScriptDropSpot::setTarget(const DropTarget & target)
{
	_target = target;
}

QQuickItem * ScriptDropSpot::ensurePlaceholder()
{
	if(_placeholder)
		return _placeholder;

	QQuickText * text = new QQuickText();
	text->setParentItem(this);
	text->setVAlign(QQuickText::AlignVCenter);
	text->setHAlign(QQuickText::AlignHCenter);
	JaspTheme * theme = JaspTheme::currentTheme();
	text->setFont(viewFont(_view));
	text->setColor(theme ? theme->textDisabled() : QColor("gray"));
	text->setText(_defaultText);
	text->setX(0);
	text->setY(0);

	_placeholder = text;
	return _placeholder;
}

QQuickItem * ScriptDropSpot::ensureMarker()
{
	if(_marker)
		return _marker;

	QQuickRectangle * marker = new QQuickRectangle();
	marker->setParentItem(this);
	marker->setZ(-3);
	marker->setColor(QColor("transparent"));
	marker->setRadius(4.0);
	marker->border()->setWidth(2.0);
	if(JaspTheme * theme = JaspTheme::currentTheme())
		marker->border()->setColor(theme->blue());
	marker->setVisible(false);

	_marker = marker;
	return _marker;
}

void ScriptDropSpot::setDefaultText(const QString & text)
{
	_defaultText = text;
	if(_acceptsDrops)
		ensurePlaceholder();
	if(_placeholder)
		_placeholder->setProperty("text", _defaultText);
}

void ScriptDropSpot::setAcceptsDrops(bool accepts)
{
	_acceptsDrops = accepts;
}

void ScriptDropSpot::setFilledItem(ScriptNodeItem * item)
{
	_filled = item;
	if(item)
	{
		item->setParentItem(this);
		item->setX(0);
		item->setY(0);
		if(_placeholder) _placeholder->setVisible(false);
		if(_input) _input->setVisible(false);
		setImplicitWidth(item->preferredWidth());
		setImplicitHeight(item->preferredHeight());
		setWidth(item->preferredWidth());
		setHeight(item->preferredHeight());
	}
}

void ScriptDropSpot::clearFilled()
{
	_filled = nullptr;
	if(_placeholder) _placeholder->setVisible(_acceptsDrops);
	const QSizeF def = defaultSpotSize();
	setImplicitWidth(def.width());
	setImplicitHeight(def.height());
	setWidth(def.width());
	setHeight(def.height());
}

void ScriptDropSpot::setHoverState(bool hovered)
{
	QQuickRectangle * m = qobject_cast<QQuickRectangle*>(ensureMarker());
	if(!m) return;

	if(hovered)
	{
		JaspTheme * theme = JaspTheme::currentTheme();
		m->border()->setColor(theme ? theme->green() : QColor("green"));
		m->setWidth(width());
		m->setHeight(height());
	}

	// A previously flagged error must stay visible even when hover ends.
	m->setVisible(hovered || _error);
}

void ScriptDropSpot::setError(bool error)
{
	_error = error;
	QQuickRectangle * m = qobject_cast<QQuickRectangle*>(ensureMarker());
	if(!m) return;

	if(error)
	{
		m->setVisible(true);
		m->border()->setColor(QColor("#BB0000"));
		m->setWidth(width());
		m->setHeight(height());
	}
	else if(!_filled)
		m->setVisible(false);
}

void ScriptDropSpot::layout()
{
	qreal w, h;

	if(_filled)
	{
		_filled->layout();
		w = _filled->preferredWidth();
		h = _filled->preferredHeight();
	}
	else
	{
		if(_placeholder)
			_placeholder->setProperty("text", _defaultText);
		qreal pw = _placeholder ? _placeholder->property("implicitWidth").toReal() : 0;
		qreal minW = _acceptsDrops ? defaultSpotSize().width() : 0;
		w = std::max(pw, minW);
		h = defaultSpotSize().height();
	}

	setImplicitWidth(w);
	setImplicitHeight(h);
	setWidth(w);
	setHeight(h);

	if(_marker)
	{
		_marker->setWidth(w);
		_marker->setHeight(h);
	}
	if(_placeholder)
	{
		_placeholder->setWidth(w);
		_placeholder->setHeight(h);
	}
	if(_input)
	{
		_input->setWidth(w);
		_input->setHeight(h);
	}
}

QQuickItem * ScriptDropSpot::ensureInput()
{
	if(_input)
		return _input;

	QQuickTextInput * input = new QQuickTextInput();
	input->setParentItem(this);
	input->setSelectByMouse(true);
	input->setText(_defaultText);
	JaspTheme * theme = JaspTheme::currentTheme();
	input->setFont(viewFont(_view));
	input->setColor(theme ? theme->textEnabled() : QColor("black"));
	input->setX(0);
	input->setY(0);
	input->setVisible(false);
	input->installEventFilter(this); // Escape must cancel, not commit, the edit
	connect(input, SIGNAL(editingFinished()), this, SLOT(onInputEditingFinished()));

	_input = input;
	return _input;
}

void ScriptDropSpot::mousePressEvent(QMouseEvent * event)
{
	// Clicking an empty drop spot lets the user type a literal value directly.
	if(event->button() == Qt::LeftButton && _acceptsDrops && !_filled)
	{
		QQuickItem * input = ensureInput();
		if(input)
		{
			_cancelEdit = false;
			input->setProperty("text", "");
			if(_placeholder) _placeholder->setVisible(false);
			input->setVisible(true);
			input->forceActiveFocus();
			event->accept();
			return;
		}
	}
	event->ignore();
}

bool ScriptDropSpot::eventFilter(QObject * obj, QEvent * event)
{
	// Escape cancels the literal edit (focus loss commits it, like the old DropSpot).
	if(event->type() == QEvent::KeyPress && obj == _input)
	{
		if(static_cast<QKeyEvent*>(event)->key() == Qt::Key_Escape)
		{
			_cancelEdit = true;
			if(_input)
			{
				_input->setVisible(false);
				_input->setFocus(false);
			}
			if(_placeholder && !_filled) _placeholder->setVisible(true);
			return true;
		}
	}

	return QQuickItem::eventFilter(obj, event);
}

void ScriptDropSpot::onInputEditingFinished()
{
	const bool cancelled = _cancelEdit;
	_cancelEdit = false;

	if(!cancelled)
		parseAndCreateLiteral();

	if(_input)
	{
		_input->setVisible(false);
		_input->setFocus(false);
	}
	if(_placeholder && !_filled) _placeholder->setVisible(true);
}

void ScriptDropSpot::parseAndCreateLiteral()
{
	QString text = _input ? _input->property("text").toString().trimmed() : QString();

	bool isNum = false;
	double numVal = text.toDouble(&isNum);

	const stringvec & keys = _target.dropKeys;
	auto has = [&keys](const char * k) { return std::find(keys.begin(), keys.end(), std::string(k)) != keys.end(); };

	ScriptNodeLiteral * lit = nullptr;

	// match the old DropSpot.tryConvertToObject order: number, then string, then boolean
	if(isNum && has("number"))
	{
		lit = new ScriptNodeLiteral(ScriptNode::Type::Number);
		lit->setNumberValue(numVal);
	}
	else if(has("string") && !text.isEmpty())
	{
		lit = new ScriptNodeLiteral(ScriptNode::Type::String);
		lit->setStringValue(fq(text));
	}
	else if(has("boolean"))
	{
		if(isNum)
		{
			lit = new ScriptNodeLiteral(ScriptNode::Type::Boolean);
			lit->setBoolValue(numVal != 0);
		}
		else if(text.compare("true", Qt::CaseInsensitive) == 0)
		{
			lit = new ScriptNodeLiteral(ScriptNode::Type::Boolean);
			lit->setBoolValue(true);
		}
		else if(text.compare("false", Qt::CaseInsensitive) == 0)
		{
			lit = new ScriptNodeLiteral(ScriptNode::Type::Boolean);
			lit->setBoolValue(false);
		}
	}

	if(lit)
	{
		_view->model()->insertNode(lit, _target);
		_view->nodeEdited();
		_view->refresh();
	}
	else if(_input)
		_input->setProperty("text", _defaultText);
}

// =====================================================================================
// ScriptTrashItem
// =====================================================================================

ScriptTrashItem::ScriptTrashItem(ScriptConstructorView * view, QQuickItem * parent)
	: QQuickItem(parent)
	, _view(view)
{
	setAcceptedMouseButtons(Qt::LeftButton);
	setAcceptHoverEvents(true);
	setCursor(Qt::PointingHandCursor); // mirrors the old MouseArea cursorShape
}

void ScriptTrashItem::mousePressEvent(QMouseEvent * event)
{
	// Accept the press so the window treats this item as the press target (and can
	// synthesize the double click on the second press).
#ifdef JASP_TESTHOOKS
	debugPressCount++;
#endif
	event->accept();
}

void ScriptTrashItem::mouseDoubleClickEvent(QMouseEvent * event)
{
#ifdef JASP_TESTHOOKS
	debugDoubleClickCount++;
#endif
	// Mirrors the old DropTrash: erase the slate AND apply the (now empty) filter, otherwise
	// the surrounding FilterModel keeps the old constructorJson and pushes the erased formula
	// tree straight back into the view on the next filter sync.
	if(event->button() == Qt::LeftButton && _view)
	{
		_view->model()->clear();
		_view->checkAndApply();
	}
	event->accept();
}

void ScriptTrashItem::hoverEnterEvent(QHoverEvent * event)
{
	if(!_toolTipText.isEmpty())
		QToolTip::showText(event->globalPosition().toPoint(), _toolTipText, nullptr, QRect(), 15000);

	event->accept();
}

void ScriptTrashItem::hoverLeaveEvent(QHoverEvent * event)
{
	QToolTip::hideText();
	event->accept();
}

// =====================================================================================
// Minimal accessibility for the palette's interactive items
// =====================================================================================
// The palette (and the dropped-node tree) is built in C++, so there is no QML `Accessible`
// attached property to lean on. Two things are needed for assistive technology to see an
// entry, because QtQuick's accessibility-tree traversal keys on QQuickItemPrivate's
// `isAccessible` flag - a factory-installed interface alone is NEVER enumerated (the window
// tree and childAt skip non-accessible items wholesale, qaccessiblequickitem.cpp's
// unignoredChildren): (1) the flag, set via markItemAccessible below, and (2) an interface,
// provided by the factory further down (names, roles, and the press action on the foldable
// ones). The search fields are QQuickTextFields: Qt's own factory answers only the
// "QQuickTextInput" classname, so the factory adds a "QQuickTextField" branch handing out
// QAccessibleQuickTextInput (the native text-input interface, placeholder text included).

void markItemAccessible(QQuickItem * item)
{
	QQuickItemPrivate::get(item)->setAccessible();

	QAccessibleEvent created(item, QAccessible::ObjectCreated);
	QAccessible::updateAccessibility(&created);
}

class ScriptItemAccessibleBase : public QAccessibleObject, public QAccessibleActionInterface
{
public:
	explicit ScriptItemAccessibleBase(QQuickItem * item) : QAccessibleObject(item), _item(item) {}

	QAccessibleInterface	*	childAt(int, int) const override					{ return nullptr; }
	QAccessibleInterface	*	child(int) const override							{ return nullptr; }
	int							childCount() const override							{ return 0; }
	int							indexOfChild(const QAccessibleInterface *) const override	{ return -1; }

	QAccessibleInterface	*	parent() const override
	{
		//The item tree above the entry is plain QQuickItems (palette content, palette, view):
		//none of those exposes an interface, so the window's interface is the parent.
		QQuickItem * item = _item.data();
		if(!item)
			return nullptr;
		if(QAccessibleInterface * up = QAccessible::queryAccessibleInterface(item->parentItem()))
			return up;
		return item->window() ? QAccessible::queryAccessibleInterface(item->window()) : nullptr;
	}

	QRect rect() const override
	{
		QQuickItem * item = _item.data();
		if(!item || !item->window())
			return QRect();

		const QPoint scene = item->mapToScene(QPointF(0, 0)).toPoint();
		return QRect(item->window()->mapToGlobal(scene), QSize(int(item->width()), int(item->height())));
	}

	QAccessible::State state() const override
	{
		QAccessible::State out;
		out.disabled = _item && !_item->isEnabled();
		return out;
	}

	void	*	interface_cast(QAccessible::InterfaceType type) override
	{
		if(type == QAccessible::ActionInterface)
			return static_cast<QAccessibleActionInterface *>(this);
		return nullptr;
	}

	QStringList	keyBindingsForAction(const QString &) const override	{ return {}; }

protected:
	QPointer<QQuickItem> _item;
};

/// The dataset header: role Button, name = title, press = the fold toggle.
class ScriptPaletteHeaderAccessible : public ScriptItemAccessibleBase
{
public:
	explicit ScriptPaletteHeaderAccessible(ScriptPaletteDatasetHeader * header) : ScriptItemAccessibleBase(header) {}

	QString					text(QAccessible::Text t) const override
	{
		auto * header = static_cast<ScriptPaletteDatasetHeader *>(object());
		return t == QAccessible::Name && header ? header->title() : QString();
	}

	QAccessible::Role		role() const override		{ return QAccessible::Button; }

	QStringList				actionNames() const override
	{
		return { QAccessibleActionInterface::pressAction() };
	}

	void					doAction(const QString & actionName) override
	{
		if(auto * header = static_cast<ScriptPaletteDatasetHeader *>(object()); actionName == pressAction() && header)
			header->activate();
	}
};

/// A palette prototype entry: role Button for the foldable filter entries (press = fold),
/// ListItem for the drag sources (columns/functions/operators - drag has no AT equivalent,
/// so they are named and classified but not actionable). Only the palette prototypes get
/// an interface: a dropped node's label text is natively readable and its interactions
/// (drag, type cycling) are mouse-shaped anyway.
class ScriptNodeItemAccessible : public ScriptItemAccessibleBase
{
public:
	explicit ScriptNodeItemAccessible(ScriptNodeItem * item) : ScriptItemAccessibleBase(item) {}

	QString					text(QAccessible::Text t) const override
	{
		auto * item = static_cast<ScriptNodeItem *>(object());
		if(!item)
			return QString();
		if(t == QAccessible::Name)
			return item->accessibleName();
		if(t == QAccessible::Description)
			return item->toolTip();
		return QString();
	}

	QAccessible::Role		role() const override
	{
		auto * item = static_cast<ScriptNodeItem *>(object());
		return item && item->hasClickAction() ? QAccessible::Button : QAccessible::ListItem;
	}

	QStringList				actionNames() const override
	{
		auto * item = static_cast<ScriptNodeItem *>(object());
		return item && item->hasClickAction() ? QStringList{ QAccessibleActionInterface::pressAction() } : QStringList{};
	}

	void					doAction(const QString & actionName) override
	{
		if(auto * item = static_cast<ScriptNodeItem *>(object()); actionName == pressAction() && item)
			item->activate();
	}
};

static QAccessibleInterface * scriptConstructorAccessibleFactory(const QString & classname, QObject * object)
{
	if(classname == QStringLiteral("ScriptPaletteDatasetHeader"))
		return new ScriptPaletteHeaderAccessible(qobject_cast<ScriptPaletteDatasetHeader *>(object));

	if(classname == QStringLiteral("ScriptNodeItem"))
		if(ScriptNodeItem * item = qobject_cast<ScriptNodeItem *>(object); item && !item->acceptsDrops())
			return new ScriptNodeItemAccessible(item);

	//Qt's own factory answers only "QQuickTextInput"; the templates subclass the search boxes
	//use would otherwise get NO interface even on a direct query.
#if QT_VERSION >= QT_VERSION_CHECK(6, 11, 0)
	if(classname == QStringLiteral("QQuickTextField"))
		return new QAccessibleQuickTextInput(qobject_cast<QQuickTextField *>(object));
#endif

	return nullptr;
}

static void installScriptItemAccessibleFactory()
{
	QAccessible::installFactory(&scriptConstructorAccessibleFactory);
}
Q_COREAPP_STARTUP_FUNCTION(installScriptItemAccessibleFactory)

// =====================================================================================
// ScriptPaletteDatasetHeader
// =====================================================================================

ScriptPaletteDatasetHeader::ScriptPaletteDatasetHeader(ScriptConstructorView * view, QQuickItem * parent)
	: QQuickItem(parent)
	, _view(view)
{
	setAcceptedMouseButtons(Qt::LeftButton);
	setAcceptHoverEvents(true);
	setCursor(Qt::PointingHandCursor);

	// Same QQmlContext propagation as ScriptNodeItem's ctor: without it the disclosure
	// ScriptImage's loader completes with an empty pixmap (see ScriptImage ctor).
	if(view)
		if(QQmlContext * context = qmlContext(view))
			QQmlEngine::setContextForObject(this, context);

	//The header is an accessibility entry (the fold button of its dataset): the flag makes
	//QtQuick's tree traversal enumerate it, the factory interface gives it name/role/press.
	markItemAccessible(this);
}

void ScriptPaletteDatasetHeader::ensureLeaves()
{
	if(_text)
		return;

	// Same font/metrics approach as ScriptNodeItem::makeText: a QQuickText with viewFont.
	_text = new QQuickText();
	_text->setParentItem(this);
	_text->setText(_title);
	_text->setVAlign(QQuickText::AlignVCenter);
	_text->setFont(viewFont(_view));
	if(JaspTheme * theme = JaspTheme::currentTheme())
		_text->setColor(theme->textEnabled());

	// The dataset glyph in front of the title: the header is a dataset, say so visually.
	// No expander icon: the filter entries have none either (consistent), and the fold
	// affordance is the hover-grow (see hoverEnterEvent) instead of an arrow.
	_dsIcon = new ScriptImage(this);
	_dsIcon->setParentItem(this);
	_dsIcon->setSource(QUrl(themeIconPath() + "/spreadsheet.svg"));

	const qreal dim = _view ? _view->blockDim() : 20;
	_dsIcon->setWidth(dim);
	_dsIcon->setHeight(dim);
	_dsIcon->setImplicitWidth(dim);
	_dsIcon->setImplicitHeight(dim);
}

void ScriptPaletteDatasetHeader::setTitle(const QString & title)
{
	if(_title == title) return;
	_title = title;
	if(_text)
		_text->setText(_title);
	relayout();
}

void ScriptPaletteDatasetHeader::setOpen(bool open)
{
	// State only: what is open is decided by what the view renders below the header; the
	// header itself stays visually constant (the hover-grow is the fold affordance).
	_open = open;
}

void ScriptPaletteDatasetHeader::relayout()
{
	ensureLeaves();
	if(!_text || !_dsIcon) return;

	const qreal block		= _view ? _view->blockDim() : 20;
	const qreal spacing		= _view ? _view->spacing() : 2;
	qreal		x			= 0;
	qreal		maxH		= block;

	// Dataset glyph, title (same vertical centring as ScriptNodeItem::layout).
	_dsIcon->setX(x);
	_dsIcon->setY(0);
	x += block + spacing;

	qreal tw = _text->property("implicitWidth").toReal();
	if(_maxTextWidth > 0 && tw > _maxTextWidth)
	{
		// Same elision bookkeeping as ScriptNodeItem::layout: cap the text and let the
		// tooltip (always the full title here) carry the rest.
		_text->setElideMode(QQuickText::ElideRight);
		_text->setWidth(_maxTextWidth);
		tw = _maxTextWidth;
	}
	_text->setX(x);
	_text->setY(std::max(qreal(0), (maxH - _text->property("implicitHeight").toReal()) / 2));
	x += tw;

	_preferredWidth = x;
	_preferredHeight = maxH;
	setImplicitWidth(_preferredWidth);
	setImplicitHeight(_preferredHeight);
	setWidth(_preferredWidth);
	// The hover-grow affordance: a hovered CLOSED header grows by a quarter block (the view
	// re-stacks the entries below through relayoutPaletteEntries, so nothing overlaps). An
	// open header is already expanded - growing it would mean nothing.
	setHeight(_preferredHeight + (_hovered && !_open ? block / 4 : 0));
}

void ScriptPaletteDatasetHeader::layout()
{
	relayout();
}

void ScriptPaletteDatasetHeader::mousePressEvent(QMouseEvent * event)
{
	if(event->button() == Qt::LeftButton)
	{
		// Press only records; the click fires on a release that did not move (a real drag
		// would be meaningless here - the header is not draggable - but must not count as a
		// click either).
		_pressScenePos = event->scenePosition();
		_moved = false;
		grabMouse();
		event->accept();
	}
	else
		event->ignore();
}

void ScriptPaletteDatasetHeader::mouseMoveEvent(QMouseEvent * event)
{
	const qreal moveThreshold = _view ? _view->blockDim() / 2 : 10;
	if((event->scenePosition() - _pressScenePos).manhattanLength() > moveThreshold)
		_moved = true;
	event->accept();
}

void ScriptPaletteDatasetHeader::mouseReleaseEvent(QMouseEvent * event)
{
	// Ungrab BEFORE the callback: it triggers a (deferred) palette rebuild that deletes this
	// item, and a grabber must not outlive the release that ends it.
	ungrabMouse();
	if(!_moved && _onClick)
		_onClick();
	event->accept();
}

void ScriptPaletteDatasetHeader::hoverEnterEvent(QHoverEvent * event)
{
	// Like ScriptNodeItem::hoverEnterEvent: native tooltip, not a per-item QML ToolTip.
	// Plus the fold affordance: a CLOSED header grows by a quarter block, the view re-stacks
	// below. An open header is already expanded - no growth.
	if(_view && !_hovered && !_open)
	{
		_hovered = true;
		relayout();
		_view->relayoutPaletteEntries();
	}
	if(!_title.isEmpty())
		QToolTip::showText(event->globalPosition().toPoint(), _title, nullptr, QRect(), 15000);
	event->accept();
}

void ScriptPaletteDatasetHeader::hoverLeaveEvent(QHoverEvent * event)
{
	if(_view && _hovered)
	{
		_hovered = false;
		relayout();
		_view->relayoutPaletteEntries();
	}
	QToolTip::hideText();
	event->accept();
}

// =====================================================================================
// ScriptNodeItem
// =====================================================================================

ScriptNodeItem::ScriptNodeItem(ScriptConstructorView * view, ScriptNode * node, QQuickItem * parent)
	: QQuickItem(parent)
	, _view(view)
	, _node(node)
{
	JASPTIMER_SCOPE(ScriptNodeItem ctor);
	setAcceptedMouseButtons(Qt::LeftButton | Qt::RightButton);

	// Hover shows a native tooltip via QToolTip (see hoverEnterEvent), replacing the old
	// per-item QtQuick ToolTip overlay that required one QML incubation per node item.
	setAcceptHoverEvents(true);

	// Propagate the view's QQmlContext into the C++-built item tree: without a context the
	// QQuickImage-based leaves get an empty pixmap from the loader (status Ready, 0x0).
	if(view)
		if(QQmlContext * context = qmlContext(view))
			QQmlEngine::setContextForObject(this, context);
}

void ScriptNodeItem::setToolTip(const QString & toolTip)
{
	if(_toolTip == toolTip)
		return;
	_toolTip = toolTip;
	emit toolTipChanged();
}

QString ScriptNodeItem::accessibleName() const
{
	//What AT reads: the item's label text leaf (a palette prototype has exactly one; nodes
	//built around an input instead fall back to their tooltip).
	for(QQuickItem * child : childItems())
		if(QQuickText * text = qobject_cast<QQuickText *>(child); text && !text->property("text").toString().isEmpty())
			return text->property("text").toString();

	return _toolTip;
}

ScriptNodeItem::~ScriptNodeItem()
{
	QToolTip::hideText();
	clearLeaves();
}

void ScriptNodeItem::clearLeaves()
{
	JASPTIMER_SCOPE(ScriptNodeItem clearLeaves);
	for(QQuickItem * leaf : _leaves)
		if(leaf)
			leaf->deleteLater();
	_leaves.clear();

	for(QQuickItem * comma : _argumentCommas)
		if(comma)
			comma->deleteLater();
	_argumentCommas.clear();

	for(QQuickItem * label : _argumentLabels)
		if(label)
			label->deleteLater();
	_argumentLabels.clear();

	//The label editor overlays a label leaf; it dies with the rebuild that clears them.
	if(_labelInput)	{ _labelInput->deleteLater();	_labelInput = nullptr; }
	_labelSlot = -1;
	_cancelLabelEdit = false;

	for(ScriptDropSpot * spot : _dropSpots)
		if(spot)
			spot->deleteLater();
	_dropSpots.clear();

	if(_openParen)	{ _openParen->deleteLater();	_openParen	= nullptr; }
	if(_closeParen)	{ _closeParen->deleteLater();	_closeParen	= nullptr; }
	if(_overline)	{ _overline->deleteLater();		_overline	= nullptr; }
	if(_fractionBar){ _fractionBar->deleteLater();	_fractionBar = nullptr; }
}

QQuickItem * ScriptNodeItem::makeText(const QString & text, bool bold)
{
	JASPTIMER_SCOPE(ScriptNodeItem makeText total);
	QQuickText * item = new QQuickText();
	item->setParentItem(this);
	item->setText(text);

	{
		JASPTIMER_SCOPE(ScriptNodeItem makeText setProps);
		JaspTheme * theme = JaspTheme::currentTheme();
		item->setVAlign(QQuickText::AlignVCenter);	// the old inline Text component set this for every text leaf
		item->setFont(viewFont(_view, bold));
		item->setColor(theme ? theme->textEnabled() : QColor("black"));
	}

	addLeaf(item);
	return item;
}

QQuickItem * ScriptNodeItem::makeImage(const QString & iconFile)
{
	JASPTIMER_SCOPE(ScriptNodeItem makeImage total);
	ScriptImage * item = new ScriptImage(this);
	item->setParentItem(this);
	{
		// Suspect #1 for slow init: the image load is asynchronous (ScriptImage ctor), but
		// setting the source can still trigger work on the GUI thread.
		JASPTIMER_SCOPE(ScriptNodeItem makeImage setSource);
		item->setSource(QUrl(themeIconPath() + "/" + iconFile)); // same string->QUrl conversion as the old property write
	}

	qreal dim = _view->blockDim();
	item->setWidth(dim);
	item->setHeight(dim);
	// Also pin the implicit size, otherwise the Image reports its source image's (huge)
	// intrinsic dimensions and blows up the layout.
	item->setImplicitWidth(dim);
	item->setImplicitHeight(dim);

	addLeaf(item);
	return item;
}

QQuickItem * ScriptNodeItem::makeParenText(const QString & text)
{
	JASPTIMER_SCOPE(ScriptNodeItem makeParenText total);
	QQuickText * item = new QQuickText();
	item->setParentItem(this);
	item->setText(text);

	{
		JASPTIMER_SCOPE(ScriptNodeItem makeParenText setProps);
		JaspTheme * theme = JaspTheme::currentTheme();
		item->setVAlign(QQuickText::AlignVCenter);	// the old inline Text component set this for every text leaf
		item->setFont(viewFont(_view));
		item->setColor(theme ? theme->textEnabled() : QColor("black"));
		item->setVisible(false); // visibility controlled in layout()
	}

	return item;
}

QQuickItem * ScriptNodeItem::makeComma()
{
	// Argument separator text (", ") — rendered between function/row-function arguments.
	QQuickText * item = new QQuickText();
	item->setParentItem(this);
	item->setText(", ");

	{
		JASPTIMER_SCOPE(ScriptNodeItem makeComma setProps);
		JaspTheme * theme = JaspTheme::currentTheme();
		item->setVAlign(QQuickText::AlignVCenter);	// the old inline Text component set this for every text leaf
		item->setFont(viewFont(_view));
		item->setColor(theme ? theme->textEnabled() : QColor("black"));
	}

	_argumentCommas.append(item);
	return item;
}

ScriptDropSpot * ScriptNodeItem::makeDropSpot(const DropTarget & target, const QString & placeholder)
{
	JASPTIMER_SCOPE(ScriptNodeItem makeDropSpot);
	ScriptDropSpot * spot = new ScriptDropSpot(_view, this);
	spot->setTarget(target);
	spot->setAcceptsDrops(_acceptsDrops);
	spot->setDefaultText(placeholder);
	_dropSpots.append(spot);
	return spot;
}

QQuickText * ScriptNodeItem::makeArgLabel(const QString & label)
{
	// An editable argument-name leaf for a row-function slot (data.frame's named columns).
	// An empty label renders as a subdued "name" hint; both are click targets for the inline
	// editor (ScriptNodeItem::mousePressEvent hit-tests _argumentLabels).
	QQuickText * item = new QQuickText();
	item->setParentItem(this);
	item->setText(label.isEmpty() ? tr("name") : label);

	JaspTheme * theme = JaspTheme::currentTheme();
	item->setVAlign(QQuickText::AlignVCenter);
	item->setFont(viewFont(_view));
	item->setColor(theme ? (label.isEmpty() ? theme->textDisabled() : theme->textEnabled()) : QColor("black"));

	return item;
}

void ScriptNodeItem::addLeaf(QQuickItem * leaf)
{
	_leaves.append(leaf);
}

qreal ScriptNodeItem::textWidth(QQuickItem * textItem) const
{
	if(!textItem) return 0;
	return textItem->property("implicitWidth").toReal();
}

void ScriptNodeItem::setAcceptsDrops(bool accepts)
{
	_acceptsDrops = accepts;
	for(ScriptDropSpot * spot : _dropSpots)
		spot->setAcceptsDrops(accepts);
}

void ScriptNodeItem::setNested(bool nested)
{
	_nested = nested;
}

bool ScriptNodeItem::shouldDrag(qreal x) const
{
	// For columns the icon (leftmost blockDim) is a click target for opening the type menu, not a drag handle.
	if(_node && _node->type() == ScriptNode::Type::Column && _acceptsDrops)
		return x >= _view->blockDim();

	return true;
}

int ScriptNodeItem::columnActualType(ScriptNodeColumn * col) const
{
	//An outward node's type lives in the REFERENCED dataset: the type provider only knows the
	//own dataset's columns and would answer with a wrong (same-named) column's type there, so
	//look the column up in the referenced dataset - the same lookup the code emission does
	//(ScriptNodeColumn::toR). A stale slice (dataset gone) falls back to scale: the run fails
	//loudly downstream anyway. The user type override wins when stamped.
	if(!col->dataSetName().empty())
	{
		if(col->columnTypeUser() > 0)
			return col->columnTypeUser();

		if(Workspace * ws = Workspace::singleton())
			if(DataSet * dataSet = ws->dataSetByTitle(tq(col->dataSetName())))
				if(Column * column = dataSet->column(col->columnName()))
					return int(column->type());

		return int(columnType::scale);
	}

	return _view->model()->columnTypeProvider() ? _view->model()->columnTypeProvider()->columnType(col->columnName()) : int(columnType::scale);
}

bool ScriptNodeItem::typeIconAllowed(int t, int actualType, const intset & slotAllowed) const
{
	//A date/datetime/currency request delivers through the numeric path (the storage-v2
	//reinterpretation at read): a column whose stored values are strings cannot serve it, so
	//those types are greyed out for it as well. The classic three transform through the labels
	//path and stay available on every column.
	if((t == int(columnType::date) || t == int(columnType::datetime) || t == int(columnType::currency))
		&& !columnTypeIsNumeric(static_cast<columnType>(actualType)))
		return false;

	return slotAllowed.count(t) > 0;
}

void ScriptNodeItem::rebuild()
{
	JASPTIMER_SCOPE(ScriptNodeItem rebuild);
	clearLeaves();

	if(!_node) return;

	JaspTheme * theme = JaspTheme::currentTheme(); // may be null: always guard before use
	qreal block = _view->blockDim();

	// Create a child item for an existing model child and place it into the drop spot.
	auto fillSpot = [&](ScriptDropSpot * spot, ScriptNode * child)
	{
		if(!child) return;
		ScriptNodeItem * childItem = _view->makeNodeItem(child, spot);
		childItem->setNested(spot->target().dropsNested);
		spot->setFilledItem(childItem);
	};

	// Inline editor for number/string literals.
	auto makeLiteralInput = [&](const QString & text)
	{
		QQuickTextInput * input = new QQuickTextInput();
		input->setSelectByMouse(true);
		input->setParentItem(this);
		input->setText(text);
		input->setFont(viewFont(_view));
		input->setColor(theme ? theme->textEnabled() : QColor("black"));
		addLeaf(input);
		connect(input, SIGNAL(editingFinished()), this, SLOT(onLiteralEditFinished()));
	};

	switch(_node->type())
	{
	case ScriptNode::Type::Number:
		// The literal's R text is shortest-round-trip, so the editor shows exactly the value that is
		// applied and parses back to it (QString::number would round to 6 significant digits, and the
		// rounded text is written back into the model when the editor loses focus).
		makeLiteralInput(tq(_node->toR()));
		break;
	case ScriptNode::Type::String:
		makeLiteralInput(QString::fromStdString(static_cast<ScriptNodeLiteral*>(_node.data())->stringValue()));
		break;
	case ScriptNode::Type::Boolean:
	{
		auto * lit = static_cast<ScriptNodeLiteral*>(_node.data());
		QQuickCheckBox * box = new QQuickCheckBox();
		box->setParentItem(this);
		box->setChecked(lit->boolValue());
		addLeaf(box);
		connect(box, SIGNAL(toggled()), this, SLOT(onBooleanToggled()));
		break;
	}
	case ScriptNode::Type::Column:
	{
		JASPTIMER_SCOPE(ScriptNodeItem rebuildColumn);
		auto * col = static_cast<ScriptNodeColumn*>(_node.data());

		// WHERE the node lives decides its display: a PALETTE prototype (acceptsDrops false)
		// always renders its plain name - the accordion structure already says where it is.
		// A DROPPED node renders the invariant-id shorthand (D<dsId>.F<filterId>.<column> /
		// D<dsId>."Filter title") ONLY when it came from another dataset: "current dataset"
		// is the one the constructor is linked with by default (the context filter's dataset
		// - ScriptConstructorView::contextDataSetId), not shownDataSet in general.
		const bool inPalette	= !_acceptsDrops;
		const int  contextDsId	= _view ? _view->contextDataSetId() : -1;

		if(col->isRowRef())
		{
			//The "Row" pseudo-column: text-only, no icon, no type cycling - the display is
			//the plain word "Row" (the tooltip carries the explanation).
			makeText("Row");
			break;
		}

		if(col->isFilterRef())
		{
			//A FILTER used as data (the accordion's filter entries and their dropped nodes):
			//the referenced filter's logical vector is untyped, so there is no column type to
			//resolve, no type icon and no icon-click cycling - it gets the filter icon.
			makeImage(QString("filter.png"));

			//The TITLE is resolved live (a renamed filter still reads rightly); an
			//unresolvable one keeps the stored NAME verbatim - toR emits it unchanged too, so
			//the run fails LOUDLY instead of silently degrading (the loud-failure doctrine).
			//Live lookup ONLY: building a tooltip/display must never attach another dataset's
			//stored filter (the materialising filterById is run-time business).
			QString filterTitle;
			if(Workspace * ws = Workspace::singleton())
				if(Filter * filter = ws->filterByIdLive(col->filterId()))
					filterTitle = filter->title();
			if(filterTitle.isEmpty())
				filterTitle = tq(col->filterName());

			QString displayText;
			if(col->dataSetId() >= 0 && !inPalette && col->dataSetId() != contextDsId)
				displayText = "D" + QString::number(col->dataSetId()) + "." + filterTitle;
			else if(col->dataSetId() < 0 && !col->dataSetName().empty())
			{
				//Unstamped (old stored JSON): the chain it emits (sans type tail).
				displayText = tq(col->dataSetName());
				if(!col->filterName().empty())
					displayText += "." + tq(col->filterName());
			}
			else
				displayText = filterTitle;	//palette entry, or dropped from the current dataset: plain title
			makeText(displayText);
		}
		else
		{
			int actual = columnActualType(col);
			int effective = col->effectiveColumnType(actual);

			//A column whose effective type differs from its dataset type gets the "transformed"
			//icon (the one with the asterisk). Clicking the icon opens the type menu (all used
			//types; the ones this context cannot serve disabled - see mousePressEvent).
			varIconType iconType = (effective == actual) ? varIconType::DefaultIconType : varIconType::TransformedIconType;
			makeImage(getIconFilename(static_cast<columnType>(effective), iconType));

			QString displayText = tq(col->columnName());
			if(col->dataSetId() >= 0)
			{
				if(!inPalette && col->dataSetId() != contextDsId)
				{
					//Dropped from another dataset: the invariant-id shorthand. The ids are
					//stable across renames (the R emission resolves the CURRENT titles through
					//them) and the plain ids keep the display compact. The column segment
					//stays unquoted per the feature's display decision.
					QStringList segments;
					segments << "D" + QString::number(col->dataSetId());
					if(col->filterId() >= 0)
						segments << "F" + QString::number(col->filterId());
					segments << displayText;
					displayText = segments.join('.');
				}
				//else: a palette prototype, or a dropped node from the current dataset - the
				//plain name (the accordion says where it lives; the tooltip carries the
				//provenance).
			}
			else if(!col->dataSetName().empty())
			{
				// an unstamped outward node (old stored JSON) displays the chain it emits
				//(sans type tail), DS.F.Col, so the palette item and the dropped node are
				//distinguishable from the own-dataset columns that carry the same bare name.
				QStringList segments;
				segments << tq(col->dataSetName());
				if(!col->filterName().empty() && col->filterName() != DEFAULT_FILTER_NAME)
					segments << tq(col->filterName());
				segments << displayText;
				displayText = segments.join('.');
			}
			makeText(displayText);
		}
		break;
	}
	case ScriptNode::Type::Operator:
	case ScriptNode::Type::OperatorVertical:
	{
		JASPTIMER_SCOPE(ScriptNodeItem rebuildOperator);
		auto * op = static_cast<ScriptNodeOperator*>(_node.data());
		const ScriptOperatorDef * def = ScriptConstructorRegistry::instance().operatorDef(op->op(), op->isVertical());

		// Horizontal operators wrap their children in parentheses; vertical (division) does not.
		bool nest = !op->isVertical();
		const ScriptConstructorMode mode = _view->model()->mode();

		ScriptDropSpot * leftSpot = makeDropSpot(DropTarget{DropTarget::Kind::OperatorLeft, op, 0, op->dropKeysLeft(mode), false, nest}, "...");

		if(op->isVertical() && _acceptsDrops)
		{
			// Fraction: the horizontal line is drawn in layout(); the ÷ image is only the bar prototype.
			QQuickRectangle * fractionBar = new QQuickRectangle();
			fractionBar->setParentItem(this);
			fractionBar->setColor(theme ? theme->textEnabled() : QColor("black"));
			fractionBar->setVisible(false);
			_fractionBar = fractionBar;
		}
		else if(def && !def->image.empty())
			makeImage(tq(def->image));
		else
			makeText(QString::fromStdString(op->op()), true);

		ScriptDropSpot * rightSpot = makeDropSpot(DropTarget{DropTarget::Kind::OperatorRight, op, 1, op->dropKeysRight(mode), false, nest}, "...");

		// Parentheses shown when this operator is nested inside another node's drop spot.
		_openParen	= makeParenText("(");
		_closeParen	= makeParenText(")");

		fillSpot(leftSpot, op->leftChild());
		fillSpot(rightSpot, op->rightChild());
		break;
	}
	case ScriptNode::Type::Function:
	{
		JASPTIMER_SCOPE(ScriptNodeItem rebuildFunction);
		auto * func = static_cast<ScriptNodeFunction*>(_node.data());
		const ScriptFunctionDef * funcDef = ScriptConstructorRegistry::instance().functionDef(func->functionName());
		const bool hasImage = funcDef && !funcDef->image.empty();
		const bool radix = funcDef && funcDef->radix;

		if(radix && _acceptsDrops)
		{
			// Radical: a √ head (drawn tall) with an overline layered above the argument in layout().
			ScriptImage * head = new ScriptImage(this);
			head->setParentItem(this);
			head->setSource(QUrl(themeIconPath() + "/rootHead.png")); // same string->QUrl conversion as the old property write
			head->setFillMode(QQuickImage::Stretch);	// fill the box so the head's right edge is exact
			head->setWidth(block);
			head->setHeight(block);
			addLeaf(head);

			QQuickRectangle * overline = new QQuickRectangle();
			overline->setParentItem(this);
			overline->setColor(theme ? theme->textEnabled() : QColor("black"));
			overline->setVisible(false);
			_overline = overline;
		}
		else if(radix) // operator bar: plain square-root symbol
			makeImage(QString("sqrtSelector.png"));
		else if(hasImage)
			makeImage(tq(funcDef->image));
		else
		{
			QString displayName = (funcDef && !funcDef->friendlyName.empty()) ? tq(funcDef->friendlyName) : QString::fromStdString(func->functionName());
			makeText(displayName);
		}

		// Single-argument functions (all but abs, per the registry's parensSingleArg flag)
		// wrap their child in parentheses.
		const bool parensSingleArg = funcDef ? funcDef->parensSingleArg : true;
		bool nest = (func->childCount() == 1 && parensSingleArg);

		// Functions show parentheses around their arguments unless they are a single-argument
		// math symbol rendered as an image (e.g. sum -> Σ).
		_showParens = (func->childCount() > 1) || !hasImage;

		for(int i = 0; i < func->childCount(); i++)
		{
			const auto & arg = func->arguments()[i];
			ScriptDropSpot * spot = makeDropSpot(DropTarget{DropTarget::Kind::FunctionArg, func, i, arg.dropKeys, arg.optional, nest}, QString::fromStdString(arg.name));
			fillSpot(spot, arg.value);
		}

		_openParen	= makeParenText("(");
		_closeParen	= makeParenText(")");
		for(int i = 0; i + 1 < func->childCount(); i++)
			makeComma();
		break;
	}
	case ScriptNode::Type::RowFunction:
	{
		JASPTIMER_SCOPE(ScriptNodeItem rebuildRowFunction);
		auto * rowFunc = static_cast<ScriptNodeRowFunction*>(_node.data());
		const ScriptFunctionDef * rowDef = ScriptConstructorRegistry::instance().rowFunctionDef(rowFunc->functionName());
		const bool hasImage = rowDef && !rowDef->image.empty();

		// Row functions with a math-symbol image render as "row" + the symbol (e.g. rowSum -> row Σ).
		// Others render their name as text.
		if(hasImage)
		{
			makeText("row");
			makeImage(tq(rowDef->image));
		}
		else
			makeText(QString::fromStdString(rowFunc->functionName()));

		_showParens = (rowFunc->childCount() > 1) || !hasImage;

		// data.frame (datasetOnly) renders an editable argument-name leaf per slot: the
		// user's named columns ("" renders as a subdued "name" hint). Clicking it opens the
		// inline editor (mousePressEvent hit-tests _argumentLabels).
		const bool withLabels = rowDef && rowDef->datasetOnly;

		for(int i = 0; i < rowFunc->childCount(); i++)
		{
			if(withLabels)
				_argumentLabels.append(makeArgLabel(tq(rowFunc->childLabel(i))));

			ScriptDropSpot * spot = makeDropSpot(DropTarget{DropTarget::Kind::RowFunctionArg, rowFunc, i, rowFunc->slotDropKeys(i, _view->model()->mode()), true}, "...");
			fillSpot(spot, rowFunc->childAt(i));
		}

		_openParen	= makeParenText("(");
		_closeParen	= makeParenText(")");
		for(int i = 0; i + 1 < rowFunc->childCount(); i++)
			makeComma();
		break;
	}
	}

	// Compute the hover tooltip for this element.
	refreshToolTip();

	layout();
}

void ScriptNodeItem::refreshToolTip()
{
	if(!_node) return;

	JASPTIMER_SCOPE(ScriptNodeItem tooltip);
	QString tip;

	switch(_node->type())
	{
	case ScriptNode::Type::Operator:
	case ScriptNode::Type::OperatorVertical:
	{
		const std::string & op = static_cast<ScriptNodeOperator*>(_node.data())->op();
		if(const ScriptOperatorDef * def = ScriptConstructorRegistry::instance().operatorDef(op, static_cast<ScriptNodeOperator*>(_node.data())->isVertical()))
			tip = def->toolTipForMode(_view->model()->mode());
		break;
	}
	case ScriptNode::Type::Function:
	{
		const std::string & fn = static_cast<ScriptNodeFunction*>(_node.data())->functionName();
		if(const ScriptFunctionDef * def = ScriptConstructorRegistry::instance().functionDef(fn))
			tip = def->toolTipForMode(_view->model()->mode());
		break;
	}
	case ScriptNode::Type::RowFunction:
	{
		const std::string & fn = static_cast<ScriptNodeRowFunction*>(_node.data())->functionName();
		if(const ScriptFunctionDef * def = ScriptConstructorRegistry::instance().rowFunctionDef(fn))
			tip = def->toolTipForMode(_view->model()->mode());
		break;
	}
	case ScriptNode::Type::Column:
	{
		auto * col = static_cast<ScriptNodeColumn*>(_node.data());

		QStringList parts;

		// A name too long for the palette is shown elided, so the tooltip carries it in full.
		//A filter ref has no column name (its display title is the filter's, which the source
		//line below already carries in full), so it skips this line.
		if(_textElided && !col->columnName().empty())
			parts << tq(col->columnName());

		// The source slice as "<Dataset title> - <Filter title>", resolved LIVE through the
		//invariant ids (a renamed dataset/filter still reads rightly; unresolvable ones keep
		//the stored names). Palette entries AND dropped nodes share this rendering - the
		//verbose qualified emission lives only in the generated R.
		QString dataSetTitle = tq(col->dataSetName());
		QString filterTitle;
		if(Workspace * ws = Workspace::singleton())
		{
			if(col->dataSetId() >= 0)
				if(DataSet * ds = ws->dataSetById(col->dataSetId()))
					dataSetTitle = ds->title();
			if(col->filterId() >= 0)
				if(Filter * filter = ws->filterByIdLive(col->filterId()))	//live only: display never materialises
					filterTitle = filter->title();
		}
		//Legacy fallback for unstamped nodes: the stored name, but the v1 dataset-level
		//reference (no filter or the internal DEFAULT_FILTER spelling) shows the dataset only.
		if(filterTitle.isEmpty() && !col->filterName().empty() && col->filterName() != DEFAULT_FILTER_NAME)
			filterTitle = tq(col->filterName());

		if(!dataSetTitle.isEmpty())
		{
			QString sourceLine = dataSetTitle;
			if(!filterTitle.isEmpty())
				sourceLine += " - " + filterTitle;
			parts << sourceLine;
		}

		if(col->isRowRef())
		{
			parts << tr("The 1-based row numbers of this slice, as filtered and sorted.");
		}
		else if(col->isFilterRef())
		{
			// What dropping it does: the filter's logical vector becomes an ordinary column
			//of the formula (the filter-as-data form of the generated R). The drag-disabled
			//context entry cannot be dropped at all (dropping the filter whose slice this
			//constructor runs on is the circular self-reference the engine rejects loudly),
			//so it says so instead.
			if(_draggable)
				parts << tr("Drops the filter's logical (TRUE/FALSE) values as a column.");
			else
				parts << tr("This is the filter whose rows this constructor works on: it cannot be used as data in its own code.");
		}
		else if(dataSetTitle.isEmpty())
		{
			if(_acceptsDrops)
				parts << tr("Click icon to change column type");

			const int actual		= _view->columnType(col->columnName());
			const int effective		= col->effectiveColumnType(actual);

			const QString description = _view->columnDescription(tq(col->columnName()));
			if(!description.isEmpty())
				parts << tr("Column description: ") + description;

			if(effective != actual)
			{
				// Preview the type the column is shown (and generated) as: a type forced by the drop slot
				// leaves columnTypeUser() at -1.
				const QString preview = _view->columnTransformedPreview(tq(col->columnName()), effective);
				if(!preview.isEmpty())
					parts << preview;
			}
		}

		tip = parts.join("\n\n");
		break;
	}
	default:
		break;
	}

	setToolTip(tip);
}

void ScriptNodeItem::layout()
{
	if(!_node) return;

	JASPTIMER_SCOPE(ScriptNodeItem layout);
	qreal block = _view->blockDim();
	qreal spacing = _view->spacing();
	qreal x = 0, maxH = block;
	bool elided = false;

	// Lay out leaves and drop spots left-to-right in creation order.
	// placeLeaf places one item at x (vertically centred in the block laid out so far) and
	// advances x by w + spacing. preferWidth takes the explicit width first (operator glyphs
	// are sized directly); otherwise implicitWidth is preferred, falling back to width/height.
	auto placeLeaf = [&](QQuickItem * item, qreal & x, qreal & maxH, qreal block, qreal spacing, bool preferWidth)
	{
		if(!item) return;

		qreal w, h;
		if(preferWidth)
		{
			w = item->width() > 0 ? item->width() : item->property("implicitWidth").toReal();
			h = item->height() > 0 ? item->height() : block;
		}
		else
		{
			w = item->property("implicitWidth").toReal();
			if(w <= 0) w = item->width();
			h = item->property("implicitHeight").toReal();
			if(h <= 0) h = item->height();
			if(h <= 0) h = block;

			// Text wider than the cap is elided to it (implicitWidth keeps reporting the full
			// width, so this stays stable across repeated layouts).
			if(_maxTextWidth > 0 && w > _maxTextWidth)
				if(QQuickText * text = qobject_cast<QQuickText*>(item))
				{
					text->setElideMode(QQuickText::ElideRight);
					text->setWidth(_maxTextWidth);
					w		= _maxTextWidth;
					elided	= true;
				}
		}

		item->setX(x);
		item->setY((maxH > h ? (maxH - h) / 2 : 0));
		x += w + spacing;
		maxH = std::max(maxH, h);
	};

	auto placeNext = [&](QQuickItem * item) { placeLeaf(item, x, maxH, block, spacing, false); };

	// The visual left-to-right order (leaves interleaved with drop spots) is re-derived from the
	// node type below; the _leaves/_dropSpots lists are creation-ordered and not visual-ordered.
	ScriptNode::Type t = _node->type();

	const ScriptFunctionDef * radixFuncDef = t == ScriptNode::Type::Function && _acceptsDrops
		? ScriptConstructorRegistry::instance().functionDef(static_cast<ScriptNodeFunction*>(_node.data())->functionName())
		: nullptr;
	const bool radix = radixFuncDef && radixFuncDef->radix;

	if(radix)
	{
		// Radical: √ head on the left, an overline above the argument, the argument below it.
		QQuickItem * head = _leaves.isEmpty() ? nullptr : _leaves.first();
		ScriptDropSpot * arg = _dropSpots.isEmpty() ? nullptr : _dropSpots.first();

		const qreal overlineH = std::max(qreal(2.0), block * 0.15);

		qreal argW = 0, argH = block;
		if(arg)
		{
			arg->layout();
			argW = arg->width();
			argH = arg->height();
		}

		const qreal totalH = std::max(block, overlineH + argH);

		if(head)
		{
			head->setX(0);
			head->setY(0);
			head->setWidth(block);
			head->setHeight(totalH);
		}

		if(_overline)
		{
			_overline->setVisible(true);
			_overline->setX(block);
			_overline->setY(0);
			_overline->setWidth(argW);
			_overline->setHeight(overlineH);
		}

		if(arg)
		{
			arg->setX(block);
			arg->setY(overlineH + 1);
		}

		x = block + argW;
		maxH = totalH + 1;
	}
	else if(t == ScriptNode::Type::Operator || t == ScriptNode::Type::OperatorVertical)
	{
		auto * op = static_cast<ScriptNodeOperator*>(_node.data());
		ScriptDropSpot * left = _dropSpots.size() > 0 ? _dropSpots[0] : nullptr;
		ScriptDropSpot * right = _dropSpots.size() > 1 ? _dropSpots[1] : nullptr;

		// Vertical (fraction) division stacks numerator above a horizontal line above denominator.
		if(op->isVertical() && _acceptsDrops)
		{
			if(left)	left->layout();
			if(right)	right->layout();

			qreal leftW  = left  ? left->width()  : 0;
			qreal leftH  = left  ? left->height() : block;
			qreal rightW = right ? right->width() : 0;
			qreal rightH = right ? right->height() : block;

			const qreal barH = std::max(qreal(2.0), block * 0.1);
			const qreal barW = std::max(std::max(leftW, rightW), block);

			if(left)
			{
				left->setX((barW - leftW) / 2);
				left->setY(0);
			}

			if(_fractionBar)
			{
				_fractionBar->setVisible(true);
				_fractionBar->setX(0);
				_fractionBar->setY(leftH);
				_fractionBar->setWidth(barW);
				_fractionBar->setHeight(barH);
			}

			if(right)
			{
				right->setX((barW - rightW) / 2);
				right->setY(leftH + barH + 1);
			}

			x = barW;
			maxH = leftH + barH + rightH + 1;
		}
		else
		{
			bool showParens = _nested && _openParen && _closeParen;
			if(_openParen)	_openParen->setVisible(showParens);
			if(_closeParen)	_closeParen->setVisible(showParens);

			if(showParens) placeNext(_openParen);

			if(left) { left->layout(); placeNext(left); }

			QQuickItem * opVisual = _leaves.isEmpty() ? nullptr : _leaves.first();
			placeLeaf(opVisual, x, maxH, block, spacing, true);

			if(right) { right->layout(); placeNext(right); }

			if(showParens) placeNext(_closeParen);
		}
	}
	else if(t == ScriptNode::Type::Function || t == ScriptNode::Type::RowFunction)
	{
		// Lay out all name leaves left-to-right. Row functions with a math symbol render as
		// "row" text + image (e.g. rowSum -> "row" + Σ), so there can be more than one leaf;
		// they abut each other (no spacing).
		for(QQuickItem * nameVisual : _leaves)
			placeLeaf(nameVisual, x, maxH, block, 0, false);

		if(_openParen)	_openParen->setVisible(_showParens);
		if(_closeParen)	_closeParen->setVisible(_showParens);

		if(_showParens) placeNext(_openParen);

		for(int i = 0; i < _dropSpots.size(); i++)
		{
			if(i < _argumentLabels.size())
				placeNext(_argumentLabels[i]);

			ScriptDropSpot * spot = _dropSpots[i];
			spot->layout();
			placeNext(spot);

			if(i + 1 < _dropSpots.size() && i < _argumentCommas.size())
				placeNext(_argumentCommas[i]);
		}

		if(_showParens) placeNext(_closeParen);
	}
	else
	{
		// Leaves (column, number, string, boolean)
		for(QQuickItem * leaf : _leaves)
			placeLeaf(leaf, x, maxH, block, spacing, false);
	}

	// An item that had to elide carries its full text in the tooltip instead.
	if(elided != _textElided)
	{
		_textElided = elided;
		refreshToolTip();
	}

	_preferredWidth = x > 0 ? x - spacing : 0;
	_preferredHeight = maxH;
	setImplicitWidth(_preferredWidth);
	setImplicitHeight(_preferredHeight);
	setWidth(_preferredWidth);
	// The hover-grow affordance (opt-in, the palette's foldable prototypes): a hovered item
	// grows by a quarter block; the view re-stacks the entries below (relayoutPaletteEntries).
	// The view only opts CLOSED entries in - an open one is already expanded.
	setHeight(_preferredHeight + (_hoverGrow && _hovered && _view ? _view->blockDim() / 4 : 0));
}

// -------------------------------------------------------------------------------------
// Mouse handling -> forwards to the view's drag orchestration
// -------------------------------------------------------------------------------------

void ScriptNodeItem::mousePressEvent(QMouseEvent * event)
{
	if(!_acceptsDrops)
	{
		// Palette / operator-bar prototype: spawn a fresh draggable node.
		if(event->button() == Qt::LeftButton)
		{
			if(_onClick)
			{
				//Click-before-drag prototype (the accordion's filter entries): the press only
				//grabs and records - a plain click must fold, not spawn. The grab is held from
				//here on, exactly like the immediate-spawn path, so the spawned drag keeps a
				//grabber when the move threshold is crossed.
				grabMouse();
				_pressScenePos = event->scenePosition();
				_clickSpawned = false;
				event->accept();
			}
			else
			{
				grabMouse();
				_view->spawnFromPrototype(_node, event->scenePosition());
				event->accept();
			}
		}
		else
			event->ignore();
		return;
	}

	if(event->button() == Qt::RightButton)
	{
		// Right-click deletes the node (matches old DragGeneric behaviour).
		// Remove the node from the model and rebuild the view so no item keeps a dangling
		// ScriptNode pointer (the model deletes the node subtree immediately).
		_view->model()->removeNode(_node);
		_view->refresh();
		_view->nodeEdited();
		event->accept();
		return;
	}

	//Clicking an argument-name leaf (data.frame's named columns) opens its inline editor
	//instead of starting a drag.
	if(event->button() == Qt::LeftButton)
	{
		const int labelSlot = labelSlotAt(event->position());
		if(labelSlot >= 0)
		{
			openLabelEditor(labelSlot);
			event->accept();
			return;
		}
	}

	if(!shouldDrag(event->position().x()))
	{
		//Press on the icon zone: a click (press + release both here) opens the type menu on
		//RELEASE (see mouseReleaseEvent) - opening mid-press would drop the in-flight release
		//into the freshly shown menu.
		if(_node && _node->type() == ScriptNode::Type::Column)
		{
			auto * col = static_cast<ScriptNodeColumn*>(_node.data());

			//A filter/row reference has no column type to set (the icon is not a type
			//selector for them): the click does nothing.
			if(col->isFilterRef() || col->isRowRef())
			{
				event->ignore();
				return;
			}

			//Press on the icon zone: a click (press + release both here) opens the type menu on
			//RELEASE (see mouseReleaseEvent) - opening mid-press would drop the in-flight
			//release into the freshly shown menu.
			_typeMenuClick = true;
			event->accept();
			return;
		}

		event->ignore();
		return;
	}

	//Any press that is not an icon-click press cancels a stale icon-click flag, so a later
	//drag's release can never take the type-menu branch (see mouseReleaseEvent).
	_typeMenuClick = false;

	grabMouse();
	_view->startDragExisting(this, event->scenePosition());
	event->accept();
}

void ScriptNodeItem::mouseMoveEvent(QMouseEvent * event)
{
	if(!_acceptsDrops && _onClick && !_clickSpawned)
	{
		//Click-before-drag prototype: only a press that MOVES becomes the usual drag. The spawn
		//goes through the same spawnFromPrototype path as the immediate one, so this item stays
		//the mouse grabber and everything downstream (dragMove/endDrag) behaves as before.
		const qreal moveThreshold = _view ? _view->blockDim() / 2 : 10;

		//A drag-disabled click-before-drag prototype (the context filter entry) absorbs moves:
		//its drop could never run anyway (circular self-reference), so only the click remains.
		if(_draggable)
		{
			if((event->scenePosition() - _pressScenePos).manhattanLength() > moveThreshold)
			{
				_clickSpawned = true;
				_view->spawnFromPrototype(_node, event->scenePosition());
			}

			if(_clickSpawned && _view)
				_view->dragMove(event->scenePosition());
		}

		event->accept();
		return;
	}

	if(_view)
		_view->dragMove(event->scenePosition());
	event->accept();
}

void ScriptNodeItem::mouseReleaseEvent(QMouseEvent * event)
{
	if(_typeMenuClick)
	{
		_typeMenuClick = false;
		ungrabMouse();

		//A click = press + release both inside the icon zone: open the type menu there.
		if(!shouldDrag(event->position().x()))
			openTypeMenu(event->position());

		event->accept();
		return;
	}

	ungrabMouse();

	if(!_acceptsDrops && _onClick && !_clickSpawned)
	{
		//A plain click (never moved) on a click-before-drag prototype: fold/unfold.
		//The callback rebuilds the palette deferred, so this item dies after the event.
		if(_onClick)
			_onClick();
		event->accept();
		return;
	}

	if(_view)
		_view->endDrag(event->scenePosition());
	event->accept();
}

void ScriptNodeItem::openTypeMenu(const QPointF & pos)
{
	if(!_node || _node->type() != ScriptNode::Type::Column)
		return;

	auto * col = static_cast<ScriptNodeColumn*>(_node.data());

	//A filter/row reference has no column type to set (same rule as the press handler).
	if(col->isFilterRef() || col->isRowRef())
		return;

	//All used types (the order contract shared with the data table toggles and the recipe
	//filter bars), each with its type icon and friendly name, the current one bold, and the
	//ones this context cannot serve greyed out (-disabled icon, dimmed text): the slot's
	//specs, and - for date/datetime/currency - string-based columns, which deliver through
	//the numeric path and cannot serve them. Picking an entry sets the type directly (no
	//more cycling).
	auto whyNotASet = _view->model()->allowedColumnTypes(_node);
	const auto allowed = intset(whyNotASet.begin(), whyNotASet.end());
	const int actualType	= columnActualType(col);
	const int effectiveType	= col->effectiveColumnType(actualType);

	//The chooser is a plain item in the view's own tree - NOT a QQuickMenu: the constructor's
	//chrome is C++-built items anyway, and a "real" menu drags in the native-menu/platform
	//paths (which is exactly what never showed, macOS in particular). The catcher item below
	//swallows the next click anywhere else and closes the chooser.
	QQuickItem * viewItem = _view;

	QQuickItem * chooser = new QQuickItem(viewItem);
	chooser->setZ(1000);
	chooser->setPosition(QPointF(0, 0));
	chooser->setSize(QSizeF(viewItem->width(), viewItem->height()));

	JaspTheme * theme = JaspTheme::currentTheme();
	const qreal iconDim	= _view->blockDim();
	const qreal rowH	= iconDim + 8;
	const qreal margin	= 4;

	QQuickRectangle * panel = new QQuickRectangle(chooser);
	panel->setParentItem(chooser);
	panel->setColor(theme ? theme->controlBackgroundColor() : QColor("white"));
	panel->setRadius(0);	//sharp corners, no border - like the datasetview's columntype changer

	qreal y		= margin;
	qreal maxTextW	= 0;

	for(int t : ScriptConstructorModel::_usedColumnTypes())
	{
		const bool isAllowed	= typeIconAllowed(t, actualType, allowed);
		const bool isEffective	= t == effectiveType;

		//Row background + hover/selected highlights in the datasetview columntype changer's
		//scheme (CustomMenu's delegate): the current choice keeps itemSelectedColor with white
		//text and wins over hover; hovered rows get buttonColorHovered; the rest transparent.
		QQuickRectangle * row = new QQuickRectangle(panel);
		row->setParentItem(panel);
		row->setPosition(QPointF(margin, y));
		row->setHeight(rowH);
		row->setColor(Qt::transparent);

		//C++-built rows have no QQmlContext, and the image loader resolves through it (see
		//ScriptImage's ctor comment - without a context the pixmap completes EMPTY, which is
		//why the icons were black). Hand down the view's context like every other C++-built
		//item in the constructor does.
		if(QQmlContext * context = qmlContext(viewItem))
			QQmlEngine::setContextForObject(row, context);

		ScriptImage * icon = new ScriptImage(row);
		icon->setParentItem(row);
		icon->setSource(QUrl(themeIconPath() + "/" + getIconFilename(static_cast<columnType>(t), isAllowed ? varIconType::DefaultIconType : varIconType::DisabledIconType)));
		icon->setPosition(QPointF(0, (rowH - iconDim) / 2));
		icon->setSize(QSizeF(iconDim, iconDim));
		icon->setImplicitWidth(iconDim);
		icon->setImplicitHeight(iconDim);

		QQuickText * label = new QQuickText(row);
		label->setParentItem(row);
		label->setText(QColumnUtils::getTypeFriendly(static_cast<columnType>(t)));
		label->setFont(viewFont(_view, false));
		label->setColor(theme ? (isEffective ? theme->white() : isAllowed ? theme->textEnabled() : theme->textDisabled()) : QColor("black"));
		label->setPosition(QPointF(iconDim + 6, (rowH - label->implicitHeight()) / 2));

		const qreal rowW = iconDim + 6 + label->implicitWidth();
		row->setWidth(rowW);
		maxTextW = qMax(maxTextW, label->implicitWidth());

		if(isAllowed)
		{
			QQuickMouseArea * area = new QQuickMouseArea(row);
			area->setParentItem(row);
			area->setPosition(QPointF(0, 0));
			area->setSize(QSizeF(rowW, rowH));
			area->setCursorShape(Qt::PointingHandCursor);
			area->setHoverEnabled(true);

			//hover highlight (the selected row keeps itemSelectedColor and wins over hover)
			if(!isEffective)
			{
				const QPointer<QQuickRectangle>		rowGuard(row);
				const QPointer<QQuickMouseArea>		areaGuard(area);
				connect(area, &QQuickMouseArea::hoveredChanged, this, [this, rowGuard, areaGuard, theme]()
				{
					if(!rowGuard || !areaGuard || !theme)
						return;
					rowGuard->setColor(areaGuard->hovered() ? theme->buttonColorHovered() : QColor(Qt::transparent));
				});
			}

			const QPointer<ScriptNodeColumn>	colGuard(col);
			const QPointer<QQuickItem>		chooserGuard(chooser);
			connect(area, &QQuickMouseArea::clicked, this, [this, colGuard, chooserGuard, picked = t]()
			{
				if(chooserGuard)
					chooserGuard->deleteLater();	//close the chooser before the refresh rebuilds the tree

				if(!colGuard || !_view)
					return;

				_view->model()->setColumnTypeUser(colGuard, picked);
				_view->refresh();
				_view->nodeEdited();
			});
		}

		y += rowH;
	}

	const qreal panelW	= maxTextW + iconDim + 6 + 2 * margin;
	const qreal panelH	= y + margin;
	panel->setSize(QSizeF(panelW, panelH));

	QPointF viewPos = viewItem->mapFromItem(this, pos);
	viewPos.setX(qBound(qreal(0), viewPos.x(), qMax(qreal(0), viewItem->width() - panelW)));
	viewPos.setY(qBound(qreal(0), viewPos.y(), qMax(qreal(0), viewItem->height() - panelH)));
	panel->setPosition(viewPos);

	//The shadow underneath, like the datasetview's columntype changer (CustomMenu's menuShadow)
	QQuickRectangularShadow * shadow = new QQuickRectangularShadow(chooser);
	shadow->setParentItem(chooser);
	shadow->setPosition(viewPos);
	shadow->setSize(QSizeF(panelW, panelH));
	shadow->setColor(theme ? theme->shadow() : QColor(0, 0, 0, 80));
	shadow->setBlur(5);
	shadow->setSpread(2);
	shadow->setOffset(QVector2D(2, 2));
	shadow->setRadius(0);
	shadow->setZ(0);
	panel->setZ(1);

	//The catcher is a full-view sibling of the panel (z under it): clicks anywhere outside the
	//panel land here and close the chooser; clicks on the panel/rows never reach it.
	QQuickMouseArea * catcher = new QQuickMouseArea(chooser);
	catcher->setParentItem(chooser);
	catcher->setPosition(QPointF(0, 0));
	catcher->setSize(chooser->size());
	catcher->setZ(-1);	//under the panel (a sibling of it inside the chooser)

	const QPointer<QQuickItem> chooserGuard(chooser);
	connect(catcher, &QQuickMouseArea::clicked, this, [chooserGuard]()
	{
		if(chooserGuard)
			chooserGuard->deleteLater();
	});
}

void ScriptNodeItem::mouseDoubleClickEvent(QMouseEvent * event)
{
	event->accept();
}

void ScriptNodeItem::hoverEnterEvent(QHoverEvent * event)
{
	if(!_toolTip.isEmpty())
		QToolTip::showText(event->globalPosition().toPoint(), _toolTip, nullptr, QRect(), 15000);

	// The hover-grow affordance (opt-in, the accordion's filter entries): same as the
	// dataset headers - grow by a quarter block, re-stack below, restore on leave.
	if(_hoverGrow && _view && !_hovered)
	{
		_hovered = true;
		layout();
		_view->relayoutPaletteEntries();
	}

	event->accept();
}

void ScriptNodeItem::hoverMoveEvent(QHoverEvent * event)
{
	//The type icon is a click target (opens the type chooser) on real column nodes: point at
	//it, default cursor elsewhere (the rest of the node starts a drag).
	if(_view && _node && _node->type() == ScriptNode::Type::Column && _acceptsDrops)
	{
		auto * col = static_cast<ScriptNodeColumn*>(_node.data());
		if(!col->isFilterRef() && !col->isRowRef() && event->position().x() < _view->blockDim())
		{
			setCursor(Qt::PointingHandCursor);
			event->accept();
			return;
		}
	}

	unsetCursor();
	event->accept();
}

void ScriptNodeItem::hoverLeaveEvent(QHoverEvent * event)
{
	QToolTip::hideText();
	unsetCursor();

	if(_hoverGrow && _view && _hovered)
	{
		_hovered = false;
		layout();
		_view->relayoutPaletteEntries();
	}

	event->accept();
}

void ScriptNodeItem::onLiteralEditFinished()
{
	QQuickItem * input = qobject_cast<QQuickItem*>(sender());
	if(!input || !_node) return;

	QString text = input->property("text").toString();

	if(_node->type() == ScriptNode::Type::Number)
	{
		bool ok = false;
		double value = text.toDouble(&ok);

		if(ok)
			_view->model()->setLiteralNumber(static_cast<ScriptNodeLiteral*>(_node.data()), value);
		else
			input->setProperty("text", tq(_node->toR()));
	}
	else if(_node->type() == ScriptNode::Type::String)
	{
		if(!text.isEmpty())
			_view->model()->setLiteralString(static_cast<ScriptNodeLiteral*>(_node.data()), fq(text));
	}

	_view->nodeEdited();
}

int ScriptNodeItem::labelSlotAt(const QPointF & localPos) const
{
	for(int i = 0; i < _argumentLabels.size() && i < _dropSpots.size(); i++)
	{
		QQuickItem * label = _argumentLabels[i];
		if(!label) continue;

		const qreal w = std::max(label->width(), label->property("implicitWidth").toReal());
		const qreal h = std::max(label->height(), label->property("implicitHeight").toReal());
		if(QRectF(label->x() - 2, label->y() - 2, w + 4, h + 4).contains(localPos))
			return i;
	}

	return -1;
}

QQuickTextInput * ScriptNodeItem::ensureLabelInput()
{
	if(_labelInput)
		return _labelInput;

	QQuickTextInput * input = new QQuickTextInput();
	input->setParentItem(this);
	input->setSelectByMouse(true);
	JaspTheme * theme = JaspTheme::currentTheme();
	input->setFont(viewFont(_view));
	input->setColor(theme ? theme->textEnabled() : QColor("black"));
	input->setVisible(false);
	input->setZ(20); //above the label leaf and any filled child
	input->installEventFilter(this); // Escape must cancel, not commit, the edit
	connect(input, SIGNAL(editingFinished()), this, SLOT(onLabelEditFinished()));

	_labelInput = input;
	return _labelInput;
}

void ScriptNodeItem::openLabelEditor(int slot)
{
	if(!_node || _node->type() != ScriptNode::Type::RowFunction)
		return;

	auto * rowFunc = static_cast<ScriptNodeRowFunction*>(_node.data());
	if(slot < 0 || slot >= rowFunc->slotCount())
		return;

	_labelSlot = slot;

	QQuickTextInput * input = ensureLabelInput();
	input->setProperty("text", tq(rowFunc->childLabel(slot)));

	//Overlay the slot's label leaf (positioned by layout()); grow a little beyond the
	//current text so a longer name can be typed without the field clipping it.
	if(slot < _argumentLabels.size() && _argumentLabels[slot])
	{
		QQuickItem * label = _argumentLabels[slot];
		input->setX(label->x());
		input->setY(label->y());
		input->setWidth(std::max(qreal(60), label->property("implicitWidth").toReal() + 16));
		input->setHeight(std::max(label->property("implicitHeight").toReal(), _view->blockDim()));
	}

	_cancelLabelEdit = false;
	input->setVisible(true);
	input->forceActiveFocus();
}

bool ScriptNodeItem::eventFilter(QObject * obj, QEvent * event)
{
	// Escape cancels the label edit (focus loss commits it, like the literal editors).
	if(event->type() == QEvent::KeyPress && obj == _labelInput)
	{
		if(static_cast<QKeyEvent*>(event)->key() == Qt::Key_Escape)
		{
			_cancelLabelEdit = true;
			if(_labelInput)
			{
				_labelInput->setVisible(false);
				_labelInput->setFocus(false);
			}
			return true;
		}
	}

	return QQuickItem::eventFilter(obj, event);
}

void ScriptNodeItem::onLabelEditFinished()
{
	QQuickTextInput * input = qobject_cast<QQuickTextInput*>(sender());
	if(!input || !_node || _node->type() != ScriptNode::Type::RowFunction)
		return;

	const bool cancelled = _cancelLabelEdit;
	_cancelLabelEdit = false;

	QString text = input->property("text").toString().trimmed();

	input->setVisible(false);
	input->setFocus(false);

	if(cancelled)
		return;

	auto * rowFunc = static_cast<ScriptNodeRowFunction*>(_node.data());

	if(_labelSlot < 0 || _labelSlot >= rowFunc->slotCount())
		return;

	_view->model()->setRowFunctionChildLabel(rowFunc, _labelSlot, fq(text));
	_view->refresh();	//re-lays the label leaf (its text/width changed) from the model
	_view->nodeEdited();
}

void ScriptNodeItem::onBooleanToggled()
{
	QQuickItem * box = qobject_cast<QQuickItem*>(sender());
	if(!box || !_node || _node->type() != ScriptNode::Type::Boolean) return;

	bool checked = box->property("checked").toBool();
	_view->model()->setLiteralBool(static_cast<ScriptNodeLiteral*>(_node.data()), checked);
	_view->nodeEdited();
}
