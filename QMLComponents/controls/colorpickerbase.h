#ifndef COLORPICKERBASE_H
#define COLORPICKERBASE_H

#include "jaspcontrol.h"
#include "boundcontrols/boundcontrolbase.h"


class ColorPickerBase : public JASPControl, public BoundControlBase
{
	Q_OBJECT
	QML_ELEMENT

public:
	ColorPickerBase(QQuickItem* parent = nullptr);

	bool		isJsonValid(const Json::Value& value)		const	override;
	Json::Value createJson()								const	override;
	void		bindTo(const Json::Value& value)					override;
	void		setUp()												override;
	QString		value()										const;

protected slots:
	void		valueChangedSlot();
};

#endif // COLORPICKERBASE_H
