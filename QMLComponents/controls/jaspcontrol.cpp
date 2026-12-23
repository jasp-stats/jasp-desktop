#include "jaspcontrol.h"
#include "jasplistcontrol.h"
#include "filter.h"
#include "variableinfo.h"
#include "log.h"
#include "analysisform.h"
#include "jasptheme.h"
#include "qutils.h"
#include "preferencesmodelbase.h"
#include <QQmlProperty>
#include <QQmlContext>
#include <QQmlEngine>
#include <QTimer>
#include <QQuickWindow>

const QStringList JASPControl::_optionReservedNames = {"data", "version"};

QMap<QQmlEngine*, QQmlComponent*> JASPControl::_mouseAreaComponentMap;
QByteArray JASPControl::_mouseAreaDef = "\
	import QtQuick\n\
	import QtQuick.Controls\n\
	MouseArea {\n\
	z:					5\n\
	// Guard `parent`: the area is created (and, during reparenting, re-created) without a visual\n\
	// parent now and then, and an unguarded `parent.mouseAreaZone` then evaluates this binding\n\
	// with a null parent, producing the TypeError 'Cannot read property mouseAreaZone of null'.\n\
	// With no parent there is nothing to fill yet; the binding re-evaluates once it has one.\n\
	anchors.fill:		parent ? parent.mouseAreaZone : null\n\
	acceptedButtons:	Qt.NoButton\n\
	ToolTip.text:		parent ? parent.toolTip : ''\n\
	ToolTip.visible:	ToolTip.text && containsMouse\n\
}";

QQmlComponent* JASPControl::getMouseAreaComponent(QQmlEngine* engine)
{
	QQmlComponent* result = _mouseAreaComponentMap[engine];
	if (result == nullptr)
	{
		result = new QQmlComponent(engine);
		result->setData(_mouseAreaDef, QUrl());
		_mouseAreaComponentMap[engine] = result;
	}

	return result;
}

JASPControl::JASPControl(QQuickItem *parent) : QQuickItem(parent)
{
	setFlag(ItemIsFocusScope);
	setActiveFocusOnTab(true);
							 
	//connect(this, &JASPControl::visibleChanged,			this, &JASPControl::helpMDChanged);
	//connect(this, &JASPControl::visibleChildrenChanged,	this, &JASPControl::helpMDChanged);
	//connect(this, &JASPControl::implicitWidthChanged,	[this] () { setWidth(implicitWidth());		if (_preferredWidthBinding) setPreferredWidth(int(implicitWidth()), true);		});
	//connect(this, &JASPControl::implicitHeightChanged,	[this] () { setHeight(implicitHeight());	if (_preferredHeightBinding) setPreferredHeight(int(implicitHeight()), true);	});
	
	connect(this, &JASPControl::titleChanged,			this,		&JASPControl::helpMDChanged);
	connect(this, &JASPControl::infoChanged,			this,		&JASPControl::helpMDChanged);
	connect(this, &JASPControl::hasErrorChanged,		this,		&JASPControl::_hightlightBorder);
	connect(this, &JASPControl::hasWarningChanged,		this,		&JASPControl::_hightlightBorder);
	connect(this, &JASPControl::isDependencyChanged,	this,		&JASPControl::_hightlightBorder);
	connect(this, &JASPControl::activeFocusChanged,		this,		&JASPControl::_hightlightBorder);
	connect(this, &JASPControl::backgroundChanged,		[this] () { if (!_focusIndicator)		setFocusIndicator(_background); });
	connect(this, &JASPControl::infoChanged,			[this] () { if (_toolTip.isEmpty())		setToolTip(info());				});
	connect(this, &JASPControl::toolTipChanged,			[this] () { setShouldStealHover(		!_toolTip.isEmpty());			});
	connect(this, &JASPControl::indentChanged,			[this] () { QQmlProperty(this, "Layout.leftMargin", qmlContext(this)).write( (indent() && JaspTheme::currentTheme()) ? JaspTheme::currentTheme()->indentationLength() : 0); });
	connect(this, &JASPControl::debugChanged,			[this] () { _setBackgroundColor(); setVisibleByDebug(); } );
	connect(this, &JASPControl::parentDebugChanged,		[this] () { _setBackgroundColor(); setVisibleByDebug(); } );
	connect(this, &JASPControl::boundValueChanged,		this,		&JASPControl::_resetBindingValue);
	connect(this, &JASPControl::activeFocusChanged,		this,		&JASPControl::_setFocus);
	connect(this, &JASPControl::activeFocusChanged,		this,		&JASPControl::_notifyFormOfActiveFocus);
	// A QML binding on visible (e.g. `visible: bayesian`) may show again a control hidden by debug: hide it again.
	connect(this, &QQuickItem::visibleChanged,			this,		[this] () { if (isVisible() && _isHiddenByDebug()) setVisible(false); });
}

JASPControl::~JASPControl()
{
	// Other controls keep raw pointers to this one in their _depends set (e.g. a row control with a source in the form, or a row component whose
	// ListModel rebuilds its rows): remove them, otherwise AnalysisForm::sortControls (and dependingControlsAreInitialized) would follow a dangling pointer.
	for (JASPControl* dependent : _dependents)
		dependent->_depends.erase(this);
	for (JASPControl* dependency : _depends)
		if (dependency)
			dependency->_dependents.erase(this);

	//first we disconnect the children because reconnectWithYourChildren connected them to the parent
	//These might get triggered during the destructor of QQuickItem and then crash jasp...
	for (JASPControl* child : getChildJASPControls(_childControlsArea))
		child->cleanUp();

	cleanUp();
}

void JASPControl::setFocusOnTab(bool focus)
{
	if (focus != activeFocusOnTab())
	{
		setActiveFocusOnTab(focus);
		emit focusOnTabChanged();
	}
}

void JASPControl::setInnerControl(QQuickItem* control)
{
	if (control != _innerControl)
	{
		_innerControl = control;
		if (_innerControl && !qobject_cast<JASPControl*>(_innerControl))
		{
			connect(_innerControl, &QQuickItem::activeFocusChanged, this, &JASPControl::_hightlightBorder);
			//capture focus reason
			control->installEventFilter(this);
		}

		emit innerControlChanged();
	}
}

void JASPControl::setPreferredHeight(int preferredHeight, bool isBinding)
{
	if (!isBinding) _preferredHeightBinding = false; // unbind with implicitHeight

	if (preferredHeight != _preferredHeight)
	{
		_preferredHeight = preferredHeight;
		//setProperty("Layout.preferredHeight", preferredHeight); // This does not work...
		bool success = QQmlProperty(this, "Layout.preferredHeight", qmlContext(this)).write(preferredHeight);

		emit preferredHeightChanged();
	}
}

void JASPControl::setPreferredWidth(int preferredWidth, bool isBinding)
{
	if (!isBinding) _preferredWidthBinding = false; // unbind with implicitWidth

	if (preferredWidth != _preferredWidth)
	{
		_preferredWidth = preferredWidth;
		QQmlProperty(this, "Layout.preferredWidth", qmlContext(this)).write(preferredWidth);

		emit preferredWidthChanged();
	}
}

void JASPControl::_setBackgroundColor()
{
	if (background() && JaspTheme::currentTheme() && (debug() || parentDebug()))
		background()->setProperty("color", JaspTheme::currentTheme()->debugBackgroundColor());
}

bool JASPControl::_isHiddenByDebug() const
{
	return (debug() || parentDebug()) && !(_form && _form->showDebugControls());
}

void JASPControl::setVisibleByDebug()
{
	// Debug controls are shown only in the forms of the module loaded in developer mode.
	// The analysis of the form (and so its module) is known only after the control is completed:
	// the control is hidden first, and the form calls this again when it sets its controls up.
	// The debug property is set by the developer of the analysis, and switching developer mode reloads the forms:
	// so nothing else changes whether a debug control is shown.
	if (!debug() && !parentDebug())
		return;

	setVisible(!_isHiddenByDebug());
}

void JASPControl::_resetBindingValue()
{
	// If a control gets a value from a JASP file, this value may differ from its default value sets by a QML binding:
	// this QML binding may then change the value during the initialization of the form.
	// In this case, restore the original value.
	// This holds as well when the options of an already initialized form are bound again: the syntax bridge parses
	// every R syntax call (and jaspTools every test) with a cached form, `checked: secondaryFactor.count === 0` must
	// not override the `colorAnyway = FALSE` it was given.
	if (isBound() && hasUserInteractiveValue() && initializedWithValue() && form() && form()->bindingOptions())
		boundControl()->resetBoundValue();
}

void JASPControl::setHasError(bool hasError)
{
	if (hasError != _hasError)
	{
		_hasError = hasError;
		emit hasErrorChanged();
	}
}

void JASPControl::setHasWarning(bool hasWarning)
{
	if (hasWarning != _hasWarning)
	{
		_hasWarning = hasWarning;
		emit hasWarningChanged();
	}
}

void JASPControl::componentComplete()
{
	QQuickItem::componentComplete();
	_setBackgroundColor();

	connect(this, &JASPControl::initializedChanged, this, &JASPControl::_checkControlName);

	if (_useControlMouseArea)
	{
		if (!_mouseAreaZone)
			_mouseAreaZone = this;
		QQmlComponent* comp = getMouseAreaComponent(qmlEngine(this));
		QVariantMap props = { {"hoverEnabled", shouldStealHover()}, {"cursorShape", cursorShape()} };

		_mouseAreaObj = qobject_cast<QQuickItem*>(comp->createWithInitialProperties(props, qmlContext(this)));
		if (_mouseAreaObj)
		{
			//The MouseArea is a top-level object created from C++, so QQmlComponent made it
			//CppOwnership ("indestructible", see QQmlComponentPrivate::beginCreate): the QV4
			//GC will never collect it. setParentItem only makes it a *visual* child, and
			//QQuickItem's destructor merely unparents its childItems without deleting them,
			//so without a QObject parent this object leaked on every control destruction
			//(~0.9 MB per analysis form create/remove cycle, C2 leak hunt 2026-12-21).
			_mouseAreaObj->setParent(this);
			_mouseAreaObj->setParentItem(this);
			QQuickItem::connect(_mouseAreaObj, SIGNAL(hoveredChanged()), this,  SLOT(_hoveredChangedSlot()) );
		}
		else
			Log::log() << "Cannot create a Mouse Area!!!" << std::endl;
	}

	QQmlContext* context = qmlContext(this);
	bool isDynamic = context->contextProperty("isDynamic").toBool();
	_form = context->contextProperty("form").value<AnalysisForm*>();
	setVisibleByDebug(); // A row control knows here its analysis, the static controls of a form get it from AnalysisForm::_setUp

	if (!isDynamic && _form)
	{
		// For statically build controls in a form, the form self will setup the controls when the form is completely loaded
		// (by calling the AnalysisForm::setAnalysisUp function).
		_form->addControl(this);
	}
	else
	{
		// The control is created dynamically, this is the case for row components.
		// They are created either from a ListView (or a TableView): when all terms of the ListView are set, the row components are created, and then initialized (via rhe ListModel::setUpRowControls function).
		// Here the parent ListView and the key for this control is stored.
		JASPListControl* parentlistView = nullptr;
								 
		emit formIsKnown(_form);

		QVariant listViewVar = context->contextProperty("listView");
		if (!listViewVar.isNull())
			parentlistView = listViewVar.value<JASPListControl*>();
		else
		{
			QVariant tableViewVar = context->contextProperty("tableView");
			if (!tableViewVar.isNull())
				parentlistView = tableViewVar.value<JASPListControl*>();
		}

		if (parentlistView && parentlistView != this)
		{
			_parentListView = parentlistView;
			emit parentListViewChanged();

			if (!listViewVar.isNull())
			{
				_parentListViewKey = context->contextProperty("rowValue").toString();
				_parentListViewFilterId = context->contextProperty("rowFilterId").toInt();	// the row's filter identity (twins share a name, never this)
				connect(parentlistView->model(), &ListModel::keyTermChanged, this, &JASPControl::parentListViewKeyChanged);
			}
			else
				_parentListViewKey = context->contextProperty("rowIndex").toString();
		}

		JASPListControl* listControl = qobject_cast<JASPListControl*>(this);
		if (listControl)
			listControl->setUpModel(); // setUpModel must be called before setUp.

		// For controls made via row components, wait for all controls to be created before calling the setUp: setUp links the controls together via their sources. So in this case, the rowControls calls the setUp once all the controls are made.
		if (parentlistView)
			parentlistView->addRowControl(parentRowKey(), this);	// register under the row's FULL identity
		else
		{
			setUp(); // For controls not made via a row components (as in FactorsForm), setUp must be called
			if (!_form)
				setInitialized();
		}
	}

	if (_background == nullptr && _innerControl != nullptr)
	{
		QVariant innerControlBackround = _innerControl->property("background");
		if (!innerControlBackround.isNull())
			_background = innerControlBackround.value<QQuickItem*>();
	}

	// Set the parentDebug property to children items when the item is completed (and the children are already created)
	if (_debug)
		setParentDebugToChildren(_debug);

	if (_form)
		connect(this, &JASPControl::boundValueChanged, _form, &AnalysisForm::boundValueChangedHandler);
}

void JASPControl::setCursorShape(int shape)
{
	_cursorShape = shape;

	if (_mouseAreaObj)
		_mouseAreaObj->setProperty("cursorShape", shape);
}

void JASPControl::addControlError(QString message)
{
	if (message.isEmpty())	return;

	if (_form)
		_form->addControlError(this, message, false);
	else
		setHasError(true);
}

void JASPControl::addControlErrorTemporary(QString message)
{
	if (message.isEmpty())	return;

	if (_form)
		_form->addControlError(this, message, true);
	else
		setHasError(true);
}

void JASPControl::addControlErrorPermanent(QString message)
{
	if (message.isEmpty())	return;

	if (_form)
		_form->addControlError(this, message, false, false, false);
	else
		setHasError(true);
}

void JASPControl::addControlWarning(QString message)
{
	if (message.isEmpty())	return;

	if (_form)
		_form->addControlError(this, message, false, true);
	else
		setHasWarning(true);
}

void JASPControl::addControlWarningTemporary(QString message)
{
	if (message.isEmpty())	return;

	if (_form)
		_form->addControlError(this, message, true, true);
	else
		setHasWarning(true);
}

void JASPControl::clearControlError()
{
	if (_form)
		_form->clearControlError(this);
	else
	{
		setHasError(false);
		setHasWarning(false);
	}
}

QList<JASPControl*> JASPControl::getChildJASPControls(const QQuickItem * item, bool collapseStructuralControls)
{
	QList<JASPControl*> result;

	if (!item)
		return result;

	QList<QQuickItem*> childItems = item->childItems();

	for (QQuickItem* childItem : childItems)
	{
		JASPControl* childControl = qobject_cast<JASPControl*>(childItem);

		if (childControl)
		{
			if (childControl->_isHiddenByDebug())
				continue;

			if (collapseStructuralControls && childControl->controlType() == ControlType::GroupBox && !childControl->hasLabelOrInfo())
				// If a Group has no label, title or info, then it is used probably for layout purpose.
				// Just skip it: this is necessary for generating properly the markdown help
				result.append(getChildJASPControls(childControl, collapseStructuralControls));
			else
				result.push_back(childControl);
		}
		else if (childItem->objectName() == "Section")
		{
			// The Expander button QML is not a JASPControl directly, it is composed by the button and a GridLayout wrapped up by a FocusScape
			// So take here the Button to have a real JASPControl.
			JASPControl* expanderButton = childItem->property("button").value<JASPControl*>();
			result.push_back(expanderButton);
		}
		else
			result.append(getChildJASPControls(childItem, collapseStructuralControls));
	}

	return result;
}

BoundControl *JASPControl::boundControl()
{
	return isBound() ? dynamic_cast<BoundControl*>(this) : nullptr;
}

const BoundControl *JASPControl::boundControl() const
{
	return isBound() ? dynamic_cast<const BoundControl*>(this) : nullptr;
}

bool JASPControl::addDependency(JASPControl *item)
{
	if (_depends.count(item) > 0 || this == item || !item)
		return false;

	_insertDependency(item);
	return true;
}

void JASPControl::removeDependency(JASPControl *item)
{
	if (_depends.erase(item) > 0 && item)
		item->_dependents.erase(this);
}

void JASPControl::_insertDependency(JASPControl *item)
{
	_depends.insert(item);
	if (item)
		item->_dependents.insert(this);
}

QString JASPControl::friendlyName() const
{
	return ControlTypeToFriendlyString(controlType());
}

void JASPControl::setParentDebug(bool parentDebug)
{
	if (_parentDebug != parentDebug)
	{
		_parentDebug = parentDebug;
		setParentDebugToChildren(_parentDebug || _debug);
		emit parentDebugChanged();
	}
}

void JASPControl::setFocusIndicator(QQuickItem *focusIndicator)
{
	if (focusIndicator != _focusIndicator)
	{
		if (focusIndicator)
		{
			QObject* border = focusIndicator->property("border").value<QObject*>();
			if (border)
			{
				_defaultBorderColor = border->property("color").value<QColor>();
				_defaultBorderWidth = border->property("width").toFloat();
			}
		}

		_focusIndicator = focusIndicator;

		emit focusIndicatorChanged();
	}
}

void JASPControl::_hightlightBorder()
{
	if (!_focusIndicator) return;

	QObject* border = _focusIndicator->property("border").value<QObject*>();
	if (!border) return;

	QColor	targetBorderColor = _defaultBorderColor,
			currentBorderColor = border->property("color").value<QColor>();

	JaspTheme* theme = JaspTheme::currentTheme();
	if (hasError())				targetBorderColor = theme->controlErrorTextColor();
	else if (hasWarning())		targetBorderColor = theme->controlWarningTextColor();
	else if (isDependency())	targetBorderColor = theme->dependencyBorderColor();
	else if (hasActiveFocus() && focusOnTab() && (!_innerControl || _innerControl->hasActiveFocus()))  targetBorderColor = theme->focusBorderColor();

	if (currentBorderColor != targetBorderColor)
		border->setProperty("color", targetBorderColor);

	float	targetBorderWidth = (targetBorderColor == _defaultBorderColor) ? _defaultBorderWidth : theme->jaspControlHighlightWidth(),
			currentBorderWidth = border->property("width").toFloat();

	// A running animation keeps changing the width after we return here, so it must be stopped whenever it is heading
	// somewhere else than where we want to go now. Comparing the current width alone does not catch that: an animation
	// that has not had the chance to run yet still sits on the width it started from. That happens whenever a control
	// is highlighted and unhighlighted within a single pass of the eventloop, as the Sections of a form are while it
	// is being built, and it would leave the border highlighted while the color is already back to normal.
	bool animatingElsewhere = _borderAnimation.state() == QAbstractAnimation::Running && !qFuzzyCompare(_borderAnimation.endValue().toFloat(), targetBorderWidth);

	if (animatingElsewhere || !qFuzzyCompare(currentBorderWidth, targetBorderWidth))
	{
		_borderAnimation.stop();
		if (qFuzzyCompare(targetBorderWidth, _defaultBorderWidth))
			border->setProperty("width", targetBorderWidth); // No animation when coming back to normal.
		else
		{
			_borderAnimation.setTargetObject(border);
			_borderAnimation.setPropertyName("width");
			_borderAnimation.setDuration(800);
			_borderAnimation.setEasingCurve(QEasingCurve::OutElastic);
			_borderAnimation.setEndValue(targetBorderWidth);
			_borderAnimation.start();
		}
	}
}

void JASPControl::setDebug(bool debug)
{
	if (_debug != debug)
	{
		_debug = debug;
		setParentDebugToChildren(_parentDebug || _debug);
		emit debugChanged();
	}
}

void JASPControl::setParentDebugToChildren(bool debug)
{
	if (_childControlsArea)
		for (JASPControl* childControl : getChildJASPControls(_childControlsArea))
			childControl->setParentDebug(debug);
}

void JASPControl::focusInEvent(QFocusEvent *event)
{
	QQuickItem::focusInEvent(event);
	_focusReason = event->reason();
	_hasActiveFocus = true;
}

//Installed of innercontrol and non JASPControl children to capture focus reason
bool JASPControl::eventFilter(QObject *watched, QEvent *event)
{
	if (event->type() == QEvent::FocusIn)
	{
		QFocusEvent* focusEvent = static_cast<QFocusEvent*>(event);
		_focusReason = focusEvent->reason();
		_hasActiveFocus = true;
	}
	#ifdef __APPLE__
	if (event->type() == QEvent::MouseButtonPress)
	{
		QQuickItem* item = qobject_cast<QQuickItem*>(watched);
		if(item)
			item->forceActiveFocus(Qt::FocusReason::MouseFocusReason);
	}
	#endif
		return false;
}

void JASPControl::_checkControlName()
{
	checkOptionName(_name);
}

bool JASPControl::checkOptionName(const QString &name)
{
	// Do not check the option name if the control is not yet initialized: the isBound property is maybe not yet set
	// A RadioButton uses the name as value of a RadioButtonGroup option, so it's not an option self, so don't check it
	// (the RadioButtonGroup will take care that the Radio Button names are consistent.
	if (!form() || !initialized() || nameIsOptionValue()) return true;

	// Some controls without bound value, have a name (like Available Variables List). This name must also be checked
	if (!isBound() && name.isEmpty()) return true;

	// If a control is bound, it must have a name.
	if (isBound())
	{
		QString label = humanFriendlyLabel();

		if (name.isEmpty())
		{
			if (!label.isEmpty())	addControlError(tr("Control with label '%1' has no name").arg(label));
			else					addControlError(tr("A control has no name"));
		}
		return false;
	}

	if (_optionReservedNames.contains(name))
	{
		addControlError(tr("Option name '%1' is a reserved word").arg(name));
		return false;
	}

	JASPControl* anotherControl = form()->getControl(name);
	if (anotherControl && anotherControl != this)
	{
		addControlError(tr("2 controls have the same name: %1").arg(name));
		anotherControl->addControlError(tr("2 controls have the same name: %1").arg(name));
		return false;
	}

	if (form()->isFormulaName(name))
	{
		addControlError(tr("A control and a formula have the same name '%1'").arg(name));
		return false;
	}

	return true;
}

QString JASPControl::ControlTypeToFriendlyString(ControlType controlType)
{
	switch(controlType)
	{
	default:
	case ControlType::DefaultControl:				return tr("Option");				break;
	case ControlType::Expander:						return tr("Section");				break;
	case ControlType::CheckBox:						return tr("CheckBox");				break;
	case ControlType::Switch:						return tr("Switch");				break;
	case ControlType::TextField:					return tr("Entry Field");			break;
	case ControlType::RadioButton:					return tr("Radio Button");			break;
	case ControlType::RadioButtonGroup:				return tr("Radio Buttons");			break;
	case ControlType::VariablesListView:			return tr("Variables List");		break;
	case ControlType::ComboBox:						return tr("DropDown");				break;
	case ControlType::FactorLevelList:				return tr("Factor Level List");		break;
	case ControlType::InputListView:				return tr("Input ListView");		break;
	case ControlType::TableView:					return tr("TableView");				break;
	case ControlType::Slider:						return tr("Slider");				break;
	case ControlType::TextArea:						return tr("TextArea");				break;
	case ControlType::Button:						return tr("Button");				break;
	case ControlType::FactorsForm:					return tr("Factors Form");			break;
	case ControlType::ComponentsList:				return tr("List of Components");	break;
	case ControlType::GroupBox:						return tr("Group Box");				break;
	case ControlType::TabView:						return tr("Tab View");				break;
	case ControlType::VariablesForm:				return tr("Variables Form");		break;
	case ControlType::ColorPicker:					return tr("Color Picker");			break;
	}
}

bool JASPControl::hasInfoSomewhere() const
{
	if(!info().isEmpty()) return true;

	for (JASPControl* control : getChildJASPControls(_childControlsArea ? _childControlsArea : this))
		if (control->hasInfoSomewhere()) return true;

	return false;
}

QString JASPControl::printLabelMD(int depth) const
{
	QString label = fullLabel();
	if(label.isEmpty() && !infoAddControlType())
		return QString();

	QStringList md;
	// Print the label as a header, in italic or in bold
	if	(infoLabelItalic())				md << "*";
	else								md << "**";

	if (infoAddControlType())			md << (friendlyName() + (!label.isEmpty() ? " - " : ""));

	md << label << (infoLabelItalic() ? "*" : "**");
	if (!info().isEmpty() && !label.endsWith(":")) // Add ':' when necessary
		md << ":";
	md << " ";

	return md.join("");
}

bool JASPControl::hasLabelOrInfo() const
{
	return !fullLabel().isEmpty() || !info().isEmpty();
}

QJSValue JASPControl::boundJson() const
{
	return boundControl() ? tqj(boundControl()->createJson(), this) : QJSValue();
}

JASPControls JASPControl::getMDSubItems(const QQuickItem* parentItem) const
{
	JASPControls MDSubItems;

	if (!parentItem)
		parentItem = _childControlsArea ? _childControlsArea : this;

	for (JASPControl* childControl : getChildJASPControls(parentItem, true))
	{
		// In case of RadioButtonGroup, if at least one of the RadioButton has info, then all RadioButtons should be listed even if they don't have any info
		if (childControl->hasInfoSomewhere() || (controlType() == ControlType::RadioButtonGroup && childControl->controlType() == ControlType::RadioButton))
		{
			JASPControls MDGrandChilren = childControl->getMDSubItems();

			if (!childControl->hasLabelOrInfo())
				// The child does not have label nor info: just add its own children to the parent
				MDSubItems.insert(MDSubItems.end(), MDGrandChilren.begin(), MDGrandChilren.end());
			else
				MDSubItems.push_back(childControl);
		}
	}

	return MDSubItems;
}

QString JASPControl::generateMDHelp(int depth) const
{
	JASPControls MDSubItems = getMDSubItems();
	QStringList markdown;
	markdown << printLabelMD(depth) << info() << "\n";

	if (MDSubItems.size() > 0)
	{
		bool addBullet = MDSubItems.size() > 1 || (depth == 0 && MDSubItems[0]->hasLabelOrInfo());
		markdown << "\n";
		for (const auto& childMD : MDSubItems)
			markdown << QString{depth * 2, ' '} << (addBullet ? "- " : "") << childMD->generateMDHelp(depth + 1);
	}

	return markdown.join("");
}

QString JASPControl::generateDoxygenHelp() const
{
	QString result;
	if (isBound() && !info().isEmpty())
		result += "#' @param " + name() + ", " + info() + "\n";

	return result;
}

void JASPControl::setChildControlsArea(QQuickItem * childControlsArea)
{
	_childControlsArea = childControlsArea;

	//If there is a child control we would like to be kept informed of it
	if(_childControlsArea)
		connect(_childControlsArea, &QQuickItem::childrenChanged, this, &JASPControl::reconnectWithYourChildren, Qt::UniqueConnection);

	//Just in case the children are there already:
	reconnectWithYourChildren();
}

void JASPControl::reconnectWithYourChildren()
{
	for (JASPControl* child : getChildJASPControls(_childControlsArea))
	{
		//Unique so that it doesn't matter how many times we connect
		connect(child, &JASPControl::helpMDChanged,		this, &JASPControl::helpMDChanged,		Qt::UniqueConnection);
		connect(child, &JASPControl::hasErrorChanged,	this, &JASPControl::hasErrorChanged,	Qt::UniqueConnection);
		connect(child, &JASPControl::hasWarningChanged, this, &JASPControl::hasWarningChanged,	Qt::UniqueConnection);
	}

	//Just in case:
	emit helpMDChanged();
	emit hasErrorChanged();
	emit hasWarningChanged();
}

void JASPControl::parentListViewKeyChanged(const QString &oldName, const QString &newName)
{
	if (oldName == _parentListViewKey)
		_parentListViewKey = newName;
}

void JASPControl::setName(const QString &name)
{
	if (name != _name && checkOptionName(name))
	{
		_name = name;
		emit nameChanged();
	}
}

bool JASPControl::hasError() const
{
	if(_controlType != ControlType::Expander)	return _hasError;
	else										return childHasError();
}

bool JASPControl::hasWarning() const
{
	if(_controlType != ControlType::Expander)	return _hasWarning;
	else										return childHasWarning();
}

bool JASPControl::childHasError() const
{
	for (JASPControl* child : getChildJASPControls(_childControlsArea))
		if(child->childHasError())
			return true;

	return _hasError;
}

bool JASPControl::childHasWarning() const
{
	for (JASPControl* child : getChildJASPControls(_childControlsArea))
		if(child->childHasWarning())
			return true;

	return _hasWarning;
}

bool JASPControl::hovered() const
{
	if (_mouseAreaObj)
		return _mouseAreaObj->property("containsMouse").toBool();
	else
		return false;
}

QString JASPControl::humanFriendlyLabel() const
{

	QString label = property("label").toString();

	if (label.isEmpty())
		label = property("title").toString();

	if (label.isEmpty())
		label = name();

	label = label.simplified();
	if (label.right(1) == ":")
		label = label.chopped(1);

	return label;

}

QVector<JASPControl::ParentKey> JASPControl::getParentKeys()
{
	QVector<JASPControl::ParentKey> parentKeys;
	JASPListControl* parentControl =  parentListView();
	QString parentKeyValue = parentListViewKey();

	while (parentControl)
	{
		parentKeys.prepend({parentControl->name().toStdString(), parentControl->optionKeyValue().toStdString(), Term::readTerm(parentKeyValue).scomponents()});
		parentKeyValue = parentControl->parentListViewKey();
		parentControl = parentControl->parentListView();
	}

	return parentKeys;
}

void JASPControl::runRScript(const QString &script, bool useDataSetEnv)
{
	QString id = parentListView() ? (parentListView()->name() + "." + parentListViewKey() + "." + name()) : name();

	form()->runRScript(script, id, useDataSetEnv);
}

void JASPControl::runFilter(const QString & name)
{
	form()->runFilter(name);
}

void JASPControl::rScriptDoneHandler(const QString &)
{
	throw std::runtime_error("runRScript done but handler not implemented!\nImplement an override for rScriptDoneHandler\n");
}

void JASPControl::filterDoneHandler(int dataSetID, const QString &name, const QString & error)
{
	//throw std::runtime_error("runFilter done but handler not implemented!\nImplement an override for filterDoneHandler\n");
	//No need to be annoying about it, each control that cares about a particular filter can just check it and the default does nothing.
}

void JASPControl::_setFocus()
{
	if (!hasActiveFocus())
		setFocus(false);
}

void JASPControl::_notifyFormOfActiveFocus()
{
	if (!hasActiveFocus())
		_hasActiveFocus = false;

	//All JASP controls are focusscopes when they receive focus due to a child being clicked the reason is 8 for some reason (undocumented as of 3-1-2023)
	//Objects like jasp groupboxes could unrightfully be marked as the active jasp control when a child jasp control gets focus
	//For this reason we check if the focus reason is the result of user input or the focus scope system.
	if (_form && _focusReason >= Qt::MouseFocusReason && _focusReason <= Qt::OtherFocusReason)
		_form->setActiveJASPControl(this, hasActiveFocus());
}

void JASPControl::_addExplicitDependency(const QVariant& depends)
{
	if (!depends.isValid() || depends.isNull()) return;

	JASPControl* control = depends.value<JASPControl*>();
	if (control)
		_insertDependency(control);
	else if (depends.canConvert<QString>())
	{
		//A depends name may legitimately target an OPTION that has no control registered in this
		//form, and an unresolved name carries no ordering constraint, so ignore it - inserting a
		//null dependency would crash AnalysisForm::sortControls (and everything else that walks
		//_depends, like dependingControlsAreInitialized) the moment it is dereferenced.
		//(The dataset selection used to need this: on desktop its dropdown was unnamed. It is a
		//named, registered FilterSelect now, and its edge is recorded from the varInfo resolution
		//in sortControls, so a form never has to declare `depends: "<selectionOption>"` itself.)
		JASPControl* depControl = form() ? form()->getControl(depends.toString()) : nullptr;
		if (depControl && depControl != this)
			_insertDependency(depControl);
	}
	else if (depends.canConvert<QVariantList>())
	{
		QVariantList varDeps = depends.toList();
		for (const QVariant& varDep : varDeps)
			_addExplicitDependency(varDep);
	}
}

void JASPControl::addExplicitDependency()
{
	_addExplicitDependency(_explicitDepends);
}

bool JASPControl::dependingControlsAreInitialized()
{
	bool dependenciesAreInitialized = true;

	for (JASPControl* c : _depends)
	{
		if (!c->_readyForDependents())
			dependenciesAreInitialized = false;
	}
	return dependenciesAreInitialized;
}

bool JASPControl::_readyForDependents() const
{
	// While the form binds its options, a control that is not bound yet, or that waits itself for its dependencies,
	// still has the value of a previous bind: a control depending on it must wait for it (INTERNAL-jasp#3501: the
	// variables of an assigned list in a TabView row were removed as they were not yet in its available list, whose
	// source was bound after the TabView).
	return _initialized && _deferredInitialization.empty() && !(_form && _form->waitsForItsBind(this));
}

void JASPControl::setInitialized(const Json::Value &value)
{
	// Only the latest request counts: an initialization still waiting for the dependencies must not bind its older value
	// after this one (e.g. a row control initialized with its defaults when the form was set up, and then bound with the
	// options of a parse while its sources were bound only later).
	_dropDeferredInitialization();

	if (dependingControlsAreInitialized())
		_setInitialized(value);
	else
	{
		for (JASPControl* c : _depends)
			if (!c->_readyForDependents())
				_deferredInitialization.push_back(
					connect(c, &JASPControl::initializedChanged, this, [this, value]() { if (dependingControlsAreInitialized()) _setInitialized(value); }));
	}
}

void JASPControl::_dropDeferredInitialization()
{
	for (const QMetaObject::Connection & connection : _deferredInitialization)
		disconnect(connection);

	_deferredInitialization.clear();
}

void JASPControl::setUnitialized()
{
	_initialized = false;
	_initializedWithValue = Json::nullValue;
}
								 
void JASPControl::cleanUp()
{
	blockSignals(true);
}

void JASPControl::_setInitialized(const Json::Value &value)
{
	// The control gets its value now: a deferred initialization must not fire later on (each dependency that gets
	// initialized again would rebind it with the value of that older request, see setInitialized).
	_dropDeferredInitialization();

	// Until this control is bound, it is not initialized with the value of this bind: a value change during its own
	// bindTo must not be 'restored' by _resetBindingValue to the value of a previous bind of the same form.
	_initializedWithValue = false;

	BoundControl* bControl = boundControl();
	if (bControl)
	{
		if (!_initialized) // If it was already initialized, don't reset its default value: this can be the case when R syntax is re-run
			bControl->setDefaultBoundValue(bControl->createJson());
		// (zoo run 8, boundG): the null-path self-rebind of an already-initialized
		//control absent from this parse goes through the family's selfRebindFormat (default
		//Engine = today's builder; the assigned-terms family answers Storage, whose per-term
		//{name, filterId?, types} objects the applier parses back WITH their provenance - the
		//Engine builder deliberately omits per-term filterIds, so a round-trip through it
		//erased the stamps and the intake re-stamped the terms with the control's own host,
		//silently re-routing a typed copy or a host-restamped term onto the wrong
		//dataset).
		bControl->bindTo(value == Json::nullValue
			? (bControl->selfRebindFormat() == BoundControl::Storage ? bControl->createJson(BoundControl::Storage) : bControl->createJson())
			: value);
	}

	_initialized = true;
	_initializedWithValue = (value != Json::nullValue);
	emit initializedChanged();
}

VariableInfo * JASPControl::resolvedVarInfo()
{
	// (host-bound): the explicit host of this control serves its namespace
	//while it holds one; otherwise the analysis-wide VariableInfo does (the analysis filter,
	//else the shown filter - how every non-aware analysis has always worked). No component-chain
	//walk any more: resolvedSelectionHost() is a LOCAL resolution (see JASPListControl), and the
	//form's VariableInfo remains the legitimate analysis-level endpoint.
	if (JASPControl * host = resolvedSelectionHost())
		return host->ownedSelectionVarInfo();	//an ACTIVE host by construction, so non-null

	return form() ? form()->varInfo() : nullptr;
}

JASPControl * JASPControl::selectionDependency()
{
	JASPControl * host = resolvedSelectionHost();
	if (!host || host == this)			//a host's own selection is not a dependency on itself
		return nullptr;

	const QString option = host->ownedSelectionOptionName();
	if (option.isEmpty())
		return nullptr;

	//The FilterSelect dropdown registers itself under the option's name (see FilterSelect.qml), and
	//binding IT is what pushes the saved filter id into the host; a host hands out its selection
	//VariableInfo only while its selection (and so its dropdown Loader) is available, so finding no
	//control here means the option was renamed after the form completed: no constraint, as before.
	return form() ? form()->getControl(option) : nullptr;
}

bool JASPControl::dependsOnForTest(const QString & controlName) const
{
	JASPControl * other = form() ? form()->getControl(controlName) : nullptr;
	return other && _depends.count(other) > 0;
}

int JASPControl::resolvedSelectionFilterIdForTest()
{
	VariableInfo * varInfo = resolvedVarInfo();
	Filter * f = varInfo ? dynamic_cast<Filter *>(varInfo->provider()) : nullptr;
	return f ? f->id() : -1;
}
