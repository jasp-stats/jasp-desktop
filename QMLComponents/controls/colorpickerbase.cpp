#include "colorpickerbase.h"
#include "qutils.h"
#include <QMetaProperty>

ColorPickerBase::ColorPickerBase(QQuickItem* parent)
	: JASPControl(parent), BoundControlBase(this)
{
	_controlType = ControlType::ColorPicker;
}

bool ColorPickerBase::isJsonValid(const Json::Value &value) const
{
	return value.type() == Json::stringValue;
}

Json::Value ColorPickerBase::createJson() const
{
	return fq(value());
}

QString ColorPickerBase::value() const
{
	return property("value").toString();
}

void ColorPickerBase::bindTo(const Json::Value &value)
{
	BoundControlBase::bindTo(value);

	if (value.isString())
		setProperty("value", tq(value.asString()));
}

void ColorPickerBase::setUp()
{
	JASPControl::setUp();

	// value is a property (an alias to the value of its TextField) declared in ColorPicker.qml: connect to its notify signal
	// so that a color typed or picked by the user becomes the value of the option.
	int				propertyIndex	= metaObject()->indexOfProperty("value");
	QMetaProperty	valueProperty	= metaObject()->property(propertyIndex);
	if (propertyIndex >= 0 && valueProperty.hasNotifySignal())
		connect(this, valueProperty.notifySignal(), this, metaObject()->method(metaObject()->indexOfSlot("valueChangedSlot()")));
}

void ColorPickerBase::valueChangedSlot()
{
	setBoundValue(fq(value()));
}
