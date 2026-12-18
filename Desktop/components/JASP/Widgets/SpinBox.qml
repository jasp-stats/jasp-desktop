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

import QtQuick
import QtQuick.Controls
import JASP.Controls	as JaspControls
import JASP

Item
{
					id:						root
	property alias	value:					valueField.text
	property double defaultValue:			0
	property alias	doubleValidator:		doubleValidator
	property bool	negativeValues:			false
	property double	min:					negativeValues ? -Infinity : 0
	property double	max:					Infinity
	property int	decimals:				0
	property alias  inclusive:				doubleValidator.inclusive
	property alias	to:						root.max
	property alias	from:					root.min
	property double	lastValidValue:			defaultValue
	property double	stepSize:				1
	property alias	text:					label.text
	property string toolTip:				""
	property string info:					""
	property string title:					""
	property alias	implicitWidthLabel:		label.implicitWidth
	property alias	widthLabel:				label.width

					width:					plus.x + plus.width
					height:					valueField.height

					Keys.onDownPressed:		(event)=> { minus.clicked(); event.accepted = true; }
					Keys.onUpPressed:		(event)=> { plus.clicked();  event.accepted = true; }
					Keys.onEnterPressed:	(event)=> { valueField.focus = !valueField.focus;	}
					Keys.onReturnPressed: 	(event)=> {	valueField.focus = !valueField.focus;	}

					activeFocusOnTab:		true
					
					Accessible.role:				Accessible.SpinBox
					Accessible.name:				text
					Accessible.description:			info === undefined || info == "" ? toolTip !== undefined && toolTip != "" ? toolTip :  qsTr("Spinbox %1").arg(title) : info
					Accessible.onIncreaseAction:	plus.clicked()
					Accessible.onDecreaseAction:	minus.clicked()
					
				
					

	signal editingFinished()
	
	Component.onCompleted: valueField.onEditingFinished.connect(editingFinished);
	
	function setValue(val)
	{
		var pow				= Math.pow(10, decimals);
		val					= Math.round(val * pow) / pow;
		val					= Math.min(root.max, Math.max(root.min, val));
		valueField.text		= String(val);
		editingFinished()
	}

	Text
	{
		id:						label
		text:					""
		font:					jaspTheme.font
		color:					enabled ? jaspTheme.textEnabled : jaspTheme.textDisabled
		width:					!visible ? 0 : implicitWidth
		visible:				text !== ""
		anchors
		{
			left:				parent.left
			verticalCenter:		parent.verticalCenter
		}
	}

	JaspControls.RoundedButton
	{
		id:						minus
		iconSource:				jaspTheme.iconPath + "/subtraction-sign-small.svg" //jaspTheme.iconPath + "/addition-sign-small.svg"
		onClicked:				root.setValue(Number(valueField.text) - root.stepSize)
		width:					height * 1.5
		icon.x:					buttonPadding
		anchors
		{
			left:				label.right
			leftMargin:			label.visible ? jaspTheme.labelSpacing : 0
		}

		activeFocusOnTab: false
	}

	TextField
	{
		id:							valueField
		validator:					JaspControls.JASPDoubleValidator { id: doubleValidator; bottom: root.min; top: root.max ; decimals: root.decimals }
		anchors
		{
			left:					minus.right
			leftMargin:			-.5 * minus.height
			verticalCenter:			parent.verticalCenter
		}
		width:						jaspTheme.spinBoxWidth
		height:						plus.height
		font:						jaspTheme.font
		horizontalAlignment:		Text.AlignHCenter
		padding:					jaspTheme.jaspControlPadding
		Keys.onReturnPressed: (event)=>		valueField.processInput()
		Keys.onEnterPressed:		valueField.processInput()
		Keys.onEscapePressed: 		text = root.lastValidValue
		z:							10

		property bool	inputError:		false	///< Set when the user committed an invalid value; paints the border red and shows what was restored until a valid value is entered again
		property string	errorMessage:	""

		onTextChanged:				if(acceptableInput) { root.lastValidValue = text; inputError = false }
		selectByMouse:				true
		selectedTextColor:			jaspTheme.white
		selectionColor:				jaspTheme.itemSelectedColor
		color:						enabled ? jaspTheme.textEnabled : jaspTheme.textDisabled

        activeFocusOnTab: false

		function processInput()
		{
			if (!acceptableInput)
			{
				text = root.lastValidValue

				var	minText	= isFinite(root.min) ? root.min : null,
					maxText	= isFinite(root.max) ? root.max : null

				if (minText !== null && maxText !== null)	errorMessage = qsTr("The value must be between %1 and %2").arg(minText).arg(maxText)
				else if (minText !== null)					errorMessage = qsTr("The value must be at least %1").arg(minText)
				else if (maxText !== null)					errorMessage = qsTr("The value must be at most %1").arg(maxText)
				else										errorMessage = qsTr("The value must be a number")

				inputError = true
			}
			else
			{
				inputError = false
				root.lastValidValue = Number(text)
			}
		}

		ToolTip.text:				inputError ? errorMessage + "\n" + qsTr("Restoring last correct value: %1").arg(root.lastValidValue) : root.toolTip
		ToolTip.visible:			inputError ? (hoverMe.containsMouse || valueField.activeFocus || minus.hovered || plus.hovered) : (root.toolTip !== "" && ( hoverMe.containsMouse || minus.hovered || plus.hovered ))
		ToolTip.toolTip.background:		Rectangle { color: jaspTheme.tooltipBackgroundColor; radius: jaspTheme.borderRadius }

		background: Rectangle
		{
			id:				controlBackground
			color:			jaspTheme.controlBackgroundColor
			border.width:	1
			border.color:	valueField.inputError ? jaspTheme.redDarker : (!valueField.activeFocus ? jaspTheme.borderColor : jaspTheme.focusBorderColor)
		}
	}

	JaspControls.RoundedButton
	{
		id:					plus
		iconSource:			jaspTheme.iconPath + "/addition-sign-small.svg"
		onClicked:			root.setValue(Number(valueField.text) + root.stepSize)
		width:				height * 1.5
		icon.x:				width - buttonPadding - icon.width
		
		anchors.left:		valueField.right
		anchors.leftMargin: height * -.5

		activeFocusOnTab: false
	}

	
	MouseArea
	{
		id:					hoverMe
		anchors.fill:		valueField
		hoverEnabled:		true
		acceptedButtons:	Qt.NoButton
		onWheel: 			(wheel)=> { if(wheel.angleDelta.y > 0) plus.clicked(); else minus.clicked(); }
    }
}
