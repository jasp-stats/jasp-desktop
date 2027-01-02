//
// Copyright (C) 2013-2023 University of Amsterdam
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
import JASP
import JASP.Widgets
import JASP.Controls
import QtQuick.Controls as QTC
import QtQuick.Layouts
Item
{
	id:							common
	implicitHeight:				Math.max(leftColumn.childrenRect.height, rightColumn.childrenRect.height) + 2 * jaspTheme.generalAnchorMargin
	height:						implicitHeight
	property bool showIcons:	true
	property alias columnNameValue:			columnNameVariablesWindow.value
	property alias columnTitleValue:		columnTitleVariablesWindow.value
	property alias columnDescriptionValue:	columnDescriptionVariablesWindow.text
	property alias columnComputedTypeValue:	computedTypeVariableWindow.value
	property alias columnTypeValue:			columnTypeVariableWindow.value

	function focusOnTheNamePlease()
	{
		if (visible && columnModel.isVirtual)
			columnNameVariablesWindow.forceActiveFocus()
	}
	
	Connections
	{
		target: columnModel
		function onVisibleChanged()			{ focusOnTheNamePlease(); }
		function onChosenColumnChanged()	{ focusOnTheNamePlease(); }
		function onIsVirtualChanged()		{ focusOnTheNamePlease(); }
	}
	


	Column
	{
		id:			leftColumn
		width:		Math.max(columnTypeVariableWindow.implicitWidth, computedTypeVariableWindow.implicitWidth, columnNameVariablesWindow.implicitWidth)
		spacing:	jaspTheme.rowGroupSpacing

		anchors
		{
			top:		common.top
			left:		common.left
			bottom:		common.bottom
			margins:	jaspTheme.generalAnchorMargin
		}

		property int labelWidth:	Math.max(columnTypeVariableWindow.controlLabel.implicitWidth, computedTypeVariableWindow.controlLabel.implicitWidth, columnNameVariablesWindow.controlLabel.implicitWidth,
												currencyCodeVariablesWindow.visible ? currencyCodeVariablesWindow.controlLabel.implicitWidth : 0,
												timezoneVariablesWindow.visible ? timezoneVariablesWindow.controlLabel.implicitWidth : 0)

		RowLayout
		{
			height:				longNameRow.height

			TextField
			{
				id:					columnNameVariablesWindow
				inputType:			"text"
				placeholderText:	qsTr("<First fill in the column name>")
				value:				columnModel.column ? columnModel.column.name : ""
				onEditingFinished:	if((columnModel.column ? columnModel.column.name : "") !== displayValue) 
										columnModel.setColumnNameQ(displayValue)
				undoModel:			columnModel
				editable:           columnModel.nameEditable
				label:				qsTr("Name: ")
				controlLabel.width:	leftColumn.labelWidth
			}
		}


		DropDown
		{
			id: columnTypeVariableWindow

			label:				qsTr("Column type: ")
			isBound:			false
			showVariableTypeIcon: true
			values:				columnModel.columnTypeValues
			currentValue:		columnModel.currentColumnType
			onValueChanged:		columnModel.currentColumnType = currentValue
			fieldWidth:			200 * jaspTheme.uiScale
			controlLabel.width:	leftColumn.labelWidth
			enabled:			!columnModel.isVirtual

		}

		DropDown
		{
			id: computedTypeVariableWindow

			label:				qsTr("Computed type: ")
			values:				columnModel.computedTypeValues
			currentValue:		columnModel.computedType
			onValueChanged:		columnModel.computedType = currentValue
			fieldWidth:			200 * jaspTheme.uiScale

			controlLabel.width:	leftColumn.labelWidth
			enabled:			!columnModel.isVirtual && columnModel.computedTypeEditable
		}

		RowLayout
		{
			spacing:	jaspTheme.rowGroupSpacing
			visible:	columnModel.currentColumnType === "currency"

			TextField
			{
				id:					currencyCodeVariablesWindow
				label:				qsTr("Currency: ")
				placeholderText:	qsTr("<ISO 4217 code, e.g. EUR>")
				fieldWidth:			120 * jaspTheme.uiScale
				value:				columnModel.currencyCode
				onEditingFinished:	if(columnModel.currencyCode !== displayValue.trim().toUpperCase()) columnModel.currencyCode = displayValue.trim().toUpperCase()
				controlLabel.width:	leftColumn.labelWidth
				enabled:			!columnModel.isVirtual
			}

			Text
			{
				text:				columnModel.currencySymbol !== "" ? qsTr("Shown as: %1").arg(columnModel.currencySymbol) : qsTr("<Unknown symbol for this code>")
				color:				jaspTheme.textEnabled
				visible:			columnModel.currencyCode !== ""
			}
		}

		TextField
		{
			id:					timezoneVariablesWindow
			label:				qsTr("Timezone: ")
			placeholderText:	qsTr("<IANA id, e.g. Europe/Amsterdam; empty means UTC>")
			fieldWidth:			200 * jaspTheme.uiScale
			value:				columnModel.timezone
			onEditingFinished:	if(columnModel.timezone !== displayValue) columnModel.setTimezoneQ(displayValue)
			controlLabel.width:	leftColumn.labelWidth
			visible:			columnModel.currentColumnType === "datetime"
			enabled:			!columnModel.isVirtual
		}

		Item
		{
			implicitWidth:			parent.width
			implicitHeight:			showAnalysisButton.height
			visible:				columnModel.computedType === "analysisNotComputed" || columnModel.computedType === "analysis"

			RoundedButton
			{
				activeFocusOnTab:	true
				id:					showAnalysisButton
				text:				qsTr("Show parent analysis")
				width:				parent.width - x
				x:					leftColumn.labelWidth
				onClicked:			columnModel.column.showAnalysisForm()
			}
		}
	}

	Column
	{
		id:			rightColumn
		spacing:	jaspTheme.rowGroupSpacing

		anchors
		{
			top:		common.top
			left:		leftColumn.right
			right:		common.right
			bottom:		common.bottom
			margins:	jaspTheme.generalAnchorMargin
		}

		property int labelWidth:	Math.max(columnTitleVariablesWindow.controlLabel.implicitWidth, descriptionLabel.implicitWidth)

		RowLayout
		{
			id:					longNameRow
			width:				parent.width


			TextField
			{
				id:					columnTitleVariablesWindow
				label:				qsTr("Long name: ");
				placeholderText:	qsTr("<Fill in a more descriptive name of the column>")
				fieldWidth:			longNameRow.width - ( rightColumn.labelWidth + closeButton.width + helpButton.width)
				value:				columnModel.column ? columnModel.column.title : ""
				onEditingFinished:	if((columnModel.column ? columnModel.column.title : "") !== displayValue) columnModel.setColumnTitleQ(displayValue)
				undoModel:			columnModel
				controlLabel.width:	rightColumn.labelWidth
				enabled:			!columnModel.isVirtual
			}

			Row
			{
				HelpButton
				{
					id:					helpButton
					height:				common.showIcons ? 33 * jaspTheme.uiScale : 0
					width:				height
					visible:			common.showIcons
					helpMD:				allHelp.variableslabeleditorhelp
					buttonPadding:		6 * preferencesModel.uiScale
				}

				MenuButton
				{
					id:					closeButton
					height:				33 * jaspTheme.uiScale
					width:				common.showIcons ? height : 0
					iconSource:			jaspTheme.iconPath + "collapse.png"
					onClicked:			variablesContainer.requestClose()
					toolTip:			qsTr("Close variable window")
					radius:				height
					visible:			common.showIcons
				}
			}
		}

		Item
		{
			id:					descriptionRow
			width:				parent.width
			height:				Math.max(descriptionLabel.height, columnDescriptionVariablesWindow.height)
			enabled:			!columnModel.isVirtual

			Label
			{
				id:				descriptionLabel
				text:			qsTr("Description: ")
				width:			rightColumn.labelWidth
			}

			TextArea
			{
				id:					columnDescriptionVariablesWindow
				height:				implicitHeight
				width:				implicitWidth
				x:					rightColumn.labelWidth + jaspTheme.labelSpacing //Cause that happens inside TextField between labelRect and actual control
				implicitHeight:		columnTypeVariableWindow.height + computedTypeVariableWindow.height + rightColumn.spacing
				implicitWidth:		descriptionRow.width - x
				control.padding:	3 * jaspTheme.uiScale

				text:				columnModel.column ? columnModel.column.description : ""
				wrapMode:           TextEdit.Wrap
				onEditingFinished: 	if((columnModel.column ? columnModel.column.description : "") !== text) columnModel.setColumnDescriptionQ(text)
				applyScriptInfo:	""
				placeholderText:	"..."
				undoModel:			columnModel
				useTabAsSpaces:		false

			}
		}
	}


}
