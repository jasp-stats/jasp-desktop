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
import "."
import "./FileMenu"


FocusScope
{
	id:			variablesContainer

	Accessible.role:	Accessible.Pane
	Accessible.name:	qsTr("Variables Window")

	visible:	columnModel.visible

	// Close through the usual apply/discard/cancel route (guard unsaved computed-column edits):
	// stays open when the user cancels or the edits cannot be applied, and returns whether it
	// closed. Used by both close buttons and by the Filter/Variables exclusivity logic.
	function requestClose()
	{
		if(!computedColumnWindow.askIfChangedOrClose())
			return false

		columnModel.visible = false
		return true
	}

	property real calculatedBaseHeight:			(columnInfoTop.height + jaspTheme.generalAnchorMargin * 2)
	property real calculatedMinimumHeight:		calculatedBaseHeight * 1.5
	property real calculatedPreferredHeight:	calculatedBaseHeight * 4
	property real calculatedMaximumHeight:		!tabView.visible ? calculatedBaseHeight :  0.90 * parent.height

	Connections
	{
		target: columnModel

		function onBeforeChangingColumn(chosenColumn)
		{
			if (columnModel.visible && columnModel.chosenColumn >= 0)
			{
				columnModel.setColumnNameQ(		(columnModel.compactMode ? tabInfo : columnInfoTop).columnNameValue)
				columnModel.setColumnTitleQ(	(columnModel.compactMode ? tabInfo : columnInfoTop).columnTitleValue)
				columnModel.setColumnDescriptionQ((columnModel.compactMode ? tabInfo : columnInfoTop).columnDescriptionValue)
				columnModel.computedType		= (columnModel.compactMode ? tabInfo : columnInfoTop).columnComputedTypeValue
				columnModel.currentColumnType	= (columnModel.compactMode ? tabInfo : columnInfoTop).columnTypeValue
			}
		}
		
		function onChosenColumnChanged(chosenColumn)
		{
			if(columnModel.chosenColumn > -1 && columnModel.chosenColumn < dataSetModel.columnCount())
				//to prevent the editText in the labelcolumn to get stuck and overwrite the next columns data... We have to remove activeFocus from it
				columnInfoTop.focus = true //So we just put it somewhere
		}
	}

	Item
	{
		id:		minWidthVariables

		property int minWidth: 500 * preferencesModel.uiScale
		
		onHeightChanged: columnModel.setCompactMode(height < calculatedBaseHeight * 3)
					
		anchors
		{
			fill:			parent
			rightMargin:	Math.min(0, variablesContainer.width - minWidth)
		}

		Rectangle
		{
			color:				jaspTheme.uiBackground
			border.color:		jaspTheme.uiBorder
			border.width:		1
			anchors.fill:		parent
			z:					-1
		}

		ColumnBasicInfo
		{
			id:					columnInfoTop
			anchors
			{
				top:			parent.top
				left:			parent.left
				right:			parent.right
				margins:		jaspTheme.generalAnchorMargin
			}
			
			visible:			!columnModel.compactMode
		}
		
		
		Rectangle
		{
			id: tabView

			visible:				columnModel.tabs.length > 0

			anchors
			{
				top:			columnModel.compactMode ? parent.top : columnInfoTop.bottom
				left:			parent.left
				right:			parent.right
				bottom:			parent.bottom
				margins:		jaspTheme.generalAnchorMargin
			}

			color: jaspTheme.uiBackground

			property var	currentTabButton
			// Be careful with https://bugreports.qt.io/browse/QTBUG-129500: the currentTabButton is set with onCheckedChanged but the tabView is not yet initialized, so the mapToItem may crash
			// As workaround the index is used: during the initialization, the first tabButton is checked, and its x is anyway 0.
			property real	currentTabX:		currentTabButton && currentTabButton.index > 0 ? currentTabButton.mapToItem(tabView, 0, 0).x : 0
			property real	currentTabWidth:	currentTabButton ? currentTabButton.width : 0

			QTC.TabBar
			{
				id:						tabbar
				contentHeight:			tabBarHeight + tabButtonRadius
				width:					parent.width - closeButton.width
				background:				Rectangle { color: jaspTheme.uiBackground }

				property real	tabBarHeight:		28 * preferencesModel.uiScale
				property real	tabButtonRadius:	5 * preferencesModel.uiScale

				Repeater
				{
					id:		tabButtonRepeater
					model:	columnModel.tabs

					QTC.TabButton
					{
						id:			tabButton
						height:		tabbar.height
						width:		labelText.implicitWidth + 20 * preferencesModel.uiScale
						
						required property int index

						Accessible.role:			Accessible.PageTab
						Accessible.name:			columnModel.tabs[index].title
						Accessible.description:		qsTr("Switch to %1 tab").arg(columnModel.tabs[index].title)
						Accessible.onPressAction:	{ tabbar.currentIndex = index; }

						onCheckedChanged:	if (checked)
												tabView.currentTabButton				= tabButton;

						background: Rectangle
						{
							color:			checked ? jaspTheme.uiBackground : jaspTheme.grayLighter
							radius:			tabbar.tabButtonRadius
							border.width:	1
							border.color:	checked ? jaspTheme.uiBorder : jaspTheme.borderColor
						}

						contentItem: Text
						{
							// The bottom of buttons are hidden to remove their bottom line with the radius
							// So the text has to be moved higher from the horizontal middle line.
							id:						labelText
							topPadding:				-tabbar.tabButtonRadius * 3/4
							text:					columnModel.tabs[index].title
							font:					jaspTheme.font
							color:					jaspTheme.black
							horizontalAlignment:	Text.AlignHCenter
							verticalAlignment:		Text.AlignVCenter
							opacity:				checked ? 1 : .6
						}

						MouseArea
						{
							anchors.fill	: parent
							cursorShape		: checked ? Qt.ArrowCursor : Qt.PointingHandCursor
							acceptedButtons	: Qt.NoButton
						}
					}
				}
			}

			HelpButton
			{
				id:					helpButton
				height:				columnModel.compactMode ? 33 * jaspTheme.uiScale : 0
				width:				height
				buttonPadding:		6 * preferencesModel.uiScale
				toolTip:			qsTr("Open Documentation")
				helpMD:				allHelp.variableslabeleditorhelp
				anchors.right:		closeButton.left
				anchors.top:		tabView.top
				anchors.topMargin:	jaspTheme.generalAnchorMargin * -0.5
			}
			
			MenuButton
			{
				id:					closeButton
				height:				33 * jaspTheme.uiScale
				width:				columnModel.compactMode ? height : 0
				iconSource:			jaspTheme.iconPath + "collapse.png"
				onClicked:			variablesContainer.requestClose()
				toolTip:			qsTr("Close variable window")
				radius:				height
				visible:			columnModel.compactMode
				
				anchors.top:		tabView.top
				anchors.topMargin:	jaspTheme.generalAnchorMargin * -0.5
				anchors.left:		tabbar.right
				
			}

			Rectangle
			{
				// This hides the bottom border of the buttons (with their radius)
				id:			roundingHider
				width: tabbar.contentWidth
				height: tabbar.tabButtonRadius + 1
				anchors
				{
					left:		parent.left
					top:		parent.top
					topMargin:	tabbar.tabBarHeight
				}
				color: jaspTheme.uiBackground
				z: 1

				Rectangle
				{
					// The Tabbar removes the left border. Redraw it.
					anchors.left:	parent.left
					anchors.top:	parent.top
					anchors.bottom: parent.bottom
					width:			1
					color:			jaspTheme.uiBorder
				}
			}

			Rectangle
			{
				// Rectangle to draw the border under the tabbar
				id: borderView
				anchors
				{
					fill:		parent
					topMargin:	tabbar.tabBarHeight
				}
				z:				1
				border.width:	1
				border.color:	jaspTheme.uiBorder
				color:			"transparent"
			}

			Rectangle
			{
				// Hide the line onder the active tab
				z:				1
				height:			1
				width:			tabView.currentTabWidth - 2
				color:			jaspTheme.uiBackground
				x:				tabView.currentTabX + 1
				anchors.top:	borderView.top
			}

			StackLayout
			{
				id:					stack
				currentIndex:		tabbar.currentIndex >= 0 ? componentIndex[columnModel.tabs[tabbar.currentIndex].name] : -1
				clip:				true
				
				property var componentIndex:
				{
					"computed":			0,
					"label" :			1,
					"missingValues" :	2,
					"basicInfo":		3
				}
				

				anchors
				{

					top:		tabbar.bottom
					bottom:		parent.bottom
					left:		parent.left
					right:		parent.right
					margins:	jaspTheme.generalAnchorMargin * 0.5
					topMargin:	jaspTheme.generalAnchorMargin * 0.25
				}

				ComputeColumnWindow
				{
					id: computedColumnWindow
				}

				Rectangle
				{
					id:			labelsView
					color:		jaspTheme.uiBackground
					enabled:	!columnModel.isVirtual
					
					CheckBox
					{
						id:					columnHasLabels
						objectName:			"columnHasLabels"
						label:				qsTr("Use labels")
						checked:			columnModel.column &&  columnModel.column.hasLabels
						onCheckedChanged:	if(columnModel.column && columnModel.column.hasLabels !== checked) columnModel.setHasLabelsQ(checked) //Through the undo stack
					}
				
					LabelEditorWindow
					{
						id:					labelEditonWindow
						enabled:			columnModel.column && columnModel.column.hasLabels
						height:				labelsView.height - y
						opacity:			enabled ? 1 : .5
						anchors
						{
							top:		columnHasLabels.bottom
							left:		parent.left
							right:		parent.right
							margins:	jaspTheme.generalAnchorMargin
						}
					}
				}

				Rectangle
				{
					id:			missingValuesView
					color:		jaspTheme.uiBackground
					enabled:	!columnModel.isVirtual

					CheckBox
					{
						id:					useCustomValues
						label:				qsTr("Use custom values")
						checked:			columnModel.useCustomEmptyValues
						onCheckedChanged:	columnModel.useCustomEmptyValues = checked
					}

					PrefsMissingValues
					{
						id:					missingValues
						height:				missingValuesView.height - y
						anchors
						{
							top:		useCustomValues.bottom
							left:		parent.left
							margins:	jaspTheme.generalAnchorMargin
						}
						enabled:			useCustomValues.checked
						showTitle:			false
						model:				columnModel
						resetButtonTooltip: qsTr("Reset missing values with the ones set in your workspace")
						splitMe:			true
					}
				}
			
				ColumnBasicInfo
				{
					id:				tabInfo
					showIcons:		false
				}
			}
		}
	}
}


