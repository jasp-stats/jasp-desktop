//
// Copyright (C) 2013-2026 University of Amsterdam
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
import QtQuick.Layouts
import JASP
import JASP.Controls as JC

/*!
	\qmltype QualifiedColumnPicker
	\inqmlmodule JASP.Controls 1.0
	\brief Picker/autocomplete for outward multi-slice column references.

	A popup fed by \c Workspace::qualifiedColumnCandidates(contextFilterId): every column of
	every filter of every loaded dataset, rendered by \c Workspace::renderQualifiedColumnRef.
	The context filter's own columns come out as the bare names (that namespace is the
	fallback for unqualified names - the editor's own dataset for the filter editor, the
	selected compute/input filter for the compute editors); every other slice comes out as the
	minimal qualified surface form ("DS"."Col", "F"."Col" when the filter name is unique, the
	full form otherwise). Insertion puts the rendered code VERBATIM at the target's cursor:
	stored code stays raw (the column.cpp:547 contract) - encoding to tokens happens only at
	run, engine-side.

	The editors instantiate this once per R editor and open it from an "insert reference"
	button; the search field gives the type-to-filter autocomplete behaviour.
*/
Popup
{
	id: qualifiedColumnPicker

	///< The editor TextArea the reference is inserted into (a QtQuick.Controls TextArea).
	property var		target: null
	///< The bare-name fallback namespace: the edited filter (FilterWindow), the selected
	///  compute filter (ComputeColumnWindow) or the selected input filter (ComputeDataSetPanel).
	///  -1 = no context: every candidate renders qualified.
	property int		contextFilterId: -1
	///< The Workspace the catalog comes from.
	property var		workspace: null
	///< The candidate list, {code, label, dataSetTitle, filterName, filterTitle, columnName,
	///  filterId, isBare} entries; rebuilt from the workspace on every open.
	property var		candidates: []

	width:				420 * jaspTheme.uiScale
	height:				340 * jaspTheme.uiScale
	padding:			10 * jaspTheme.uiScale
	modal:				false
	closePolicy:		Popup.CloseOnEscape | Popup.CloseOnPressOutside

	background: Rectangle
	{
		color:			jaspTheme.fileMenuColorBackground
		border.color:	jaspTheme.borderColor
		border.width:	1
		radius:			jaspTheme.borderRadius
	}

	property var visibleCandidates:
	{
		const needle = searchField.text.toLowerCase()

		if(!needle.length)
			return candidates

		return candidates.filter(function(candidate)
		{
			return candidate.label.toLowerCase().indexOf(needle) >= 0
				|| candidate.code.toLowerCase().indexOf(needle)  >= 0
		})
	}

	onAboutToShow:	rebuildCandidates()
	onOpened:
	{
		listView.currentIndex = 0
		searchField.forceActiveFocus()
	}
	onClosed:		if(target) target.forceActiveFocus()

	///Rebuild the candidate list from the workspace (fresh every open: datasets, filters and
	///columns can have changed since last time - the catalog is never cached).
	function rebuildCandidates()
	{
		candidates = workspace ? workspace.qualifiedColumnCandidates(contextFilterId) : []
	}

	///The insertion primitive the editors share: the rendered surface form goes in at the
	///target's cursor followed by a trailing space so the next typed R token is separated.
	///Only picker insertions get the space; typing the reference by hand is untouched.
	///Returns whether something was inserted.
	function insertCandidate(candidate)
	{
		if(!target || !candidate || !candidate.code || candidate.code.length === 0)
			return false

		const position	= target.cursorPosition
		const inserted	= candidate.code + " "

		target.insert(position, inserted)
		target.cursorPosition = position + inserted.length //keep the caret after what we inserted
		target.forceActiveFocus()

		return true
	}

	///Open the picker near the target's cursor (the autocomplete position).
	function openForInsertion()
	{
		searchField.text = ""
		rebuildCandidates()

		if(target && target.visible)
		{
			//Opens next to the cursor, like a normal autocomplete popup: above the cursor when
			//there is room, below it otherwise, and clamped into the window either way. x/y are
			//relative to the popup's parent item (the item it is declared in), not the window.
			const referenceItem = qualifiedColumnPicker.parent
			const cursorPoint   = referenceItem ? target.mapToItem(referenceItem, 0, target.cursorRectangle.y)
												 : target.mapToItem(null, 0, target.cursorRectangle.y)
			const windowWidth   = target.Window ? target.Window.width  : 800
			const windowHeight  = target.Window ? target.Window.height : 600
			const gap           = 4 * jaspTheme.uiScale

			let posY = cursorPoint.y - height - gap
			if(posY < 0)
				posY = cursorPoint.y + target.cursorRectangle.height + gap

			x = Math.max(0, Math.min(cursorPoint.x, windowWidth - width))
			y = Math.max(0, Math.min(posY, windowHeight - height))
		}

		open()
		searchField.forceActiveFocus()
		listView.currentIndex = 0
	}

	contentItem: ColumnLayout
	{
		spacing: 8 * jaspTheme.uiScale

		RowLayout
		{
			Layout.fillWidth:	true
			spacing:			6 * jaspTheme.uiScale

			Text
			{
				Layout.fillWidth:		true
				text:					qsTr("Insert a column reference")
				font:					jaspTheme.fontGroupTitle
				color:					jaspTheme.textEnabled
				elide:					Text.ElideRight
			}

			JC.MenuButton
			{
				objectName:		"qualifiedColumnPickerCloseButton"
				width:			24 * jaspTheme.uiScale
				height:			width
				radius:			height
				iconSource:		jaspTheme.iconPath + "close-button.png"
				toolTip:		qsTr("Close")
				onClicked:		qualifiedColumnPicker.close()
			}
		}

		TextField
		{
			id:						searchField
			objectName:				"qualifiedColumnPickerSearchField"
			Layout.fillWidth:		true
			Layout.preferredHeight:	26 * jaspTheme.uiScale
			placeholderText:		qsTr("Search columns…")
			placeholderTextColor:	jaspTheme.textDisabled
			font:					jaspTheme.font
			color:					jaspTheme.textEnabled
			selectionColor:			jaspTheme.itemSelectedColor
			selectedTextColor:		jaspTheme.white
			padding:				0
			leftPadding:			6 * jaspTheme.uiScale
			rightPadding:			6 * jaspTheme.uiScale
			selectByMouse:			true
			verticalAlignment:		TextInput.AlignVCenter

			background: Rectangle
			{
				color:			jaspTheme.controlBackgroundColor
				border.color:	searchField.activeFocus ? jaspTheme.focusBorderColor : jaspTheme.borderColor
				border.width:	1
				radius:			jaspTheme.borderRadius
			}

			onTextChanged:			listView.currentIndex = 0

			function insertSelected()
			{
				if(!visibleCandidates.length)
					return

				qualifiedColumnPicker.insertCandidate(visibleCandidates[Math.max(listView.currentIndex, 0)])
				qualifiedColumnPicker.close()
			}

			Keys.onDownPressed:		(event) => {
										if(visibleCandidates.length)
										{
											listView.forceActiveFocus()
											listView.currentIndex = Math.max(listView.currentIndex, 0)
											event.accepted = true
										}
									}
			Keys.onEscapePressed:	(event) => { qualifiedColumnPicker.close(); event.accepted = true }
			Keys.onReturnPressed:	(event) => { searchField.insertSelected(); event.accepted = true }
			Keys.onEnterPressed:	(event) => { searchField.insertSelected(); event.accepted = true }
		}

		//The reference list sits on a JASP control background with a border, like the
		//variables lists and dropdown popups. Rows are themed rectangles rather than the
		//platform ItemDelegate (whose default palette paints a black highlight with dark text).
		Rectangle
		{
			Layout.fillWidth:	true
			Layout.fillHeight:	true
			color:				jaspTheme.controlBackgroundColor
			border.color:		jaspTheme.borderColor
			border.width:		1
			radius:				jaspTheme.borderRadius
			clip:				true

			ListView
			{
				id:						listView
				objectName:				"qualifiedColumnRefsList"
				anchors
				{
					fill:			parent
					leftMargin:		3 * jaspTheme.uiScale
					topMargin:		3 * jaspTheme.uiScale
					bottomMargin:	3 * jaspTheme.uiScale
					rightMargin:	3 * jaspTheme.uiScale + jaspTheme.scrollbarBoxWidthBig
				}
				clip:					true
				model:					visibleCandidates
				keyNavigationEnabled:	true
				spacing:				1 * jaspTheme.uiScale

				Keys.onReturnPressed:	(event) => { searchField.insertSelected(); event.accepted = true }
				Keys.onEnterPressed:	(event) => { searchField.insertSelected(); event.accepted = true }
				Keys.onEscapePressed:	(event) => { qualifiedColumnPicker.close(); event.accepted = true }

				delegate: Rectangle
				{
					id:						delegateRectangle
					required property var	modelData

					//The column name once, with its dataset/filter provenance as subtitle -
					//the old label+code pair repeated the same column on both lines.
					readonly property string	contextLabel:
						modelData.dataSetTitle + (modelData.filterName === "DEFAULT_FILTER" ? "" : " · " + modelData.filterTitle)

					width:					listView.width
					height:					38 * jaspTheme.uiScale
					radius:					jaspTheme.borderRadius
					color:					ListView.isCurrentItem ? jaspTheme.itemSelectedColor
											: delegateMouse.containsMouse ? jaspTheme.itemHoverColor
											: "transparent"

					Text
					{
						id:				labelText
						anchors
						{
							left:		parent.left
							right:		parent.right
							top:		parent.top
							leftMargin:	8 * jaspTheme.uiScale
							rightMargin:8 * jaspTheme.uiScale
							topMargin:	5 * jaspTheme.uiScale
						}
						text:			delegateRectangle.modelData.columnName
						font:			jaspTheme.font
						color:			ListView.isCurrentItem ? jaspTheme.white : jaspTheme.textEnabled
						elide:			Text.ElideRight
					}

					Text
					{
						anchors
						{
							left:		labelText.left
							right:		labelText.right
							top:		labelText.bottom
							topMargin:	1 * jaspTheme.uiScale
						}
						text:			delegateRectangle.contextLabel
						font:			jaspTheme.fontCode
						color:			ListView.isCurrentItem ? jaspTheme.white : jaspTheme.textDisabled
						elide:			Text.ElideRight
					}

					MouseArea
					{
						id:				delegateMouse
						anchors.fill:	parent
						hoverEnabled:	true
						cursorShape:	Qt.PointingHandCursor
						onClicked:
						{
							qualifiedColumnPicker.insertCandidate(delegateRectangle.modelData)
							qualifiedColumnPicker.close()
						}
					}
				}
			}

			Text
			{
				anchors.centerIn:	parent
				visible:			visibleCandidates.length === 0
				text:				qsTr("No matching column reference")
				font:				jaspTheme.font
				color:				jaspTheme.textDisabled
			}

			//JASPScrollBar is a plain Item driven by a Flickable, not a QQuickScrollBar, so it
			//cannot attach through ScrollBar.vertical: overlay it next to the list, like
			//ComponentsList does.
			JASPScrollBar
			{
				flickable:		listView
				manualAnchor:	true
				vertical:		true
				z:				2

				anchors
				{
					top:		parent.top
					right:		parent.right
					bottom:		parent.bottom
					margins:	2 * jaspTheme.uiScale
				}
			}
		}
	}
}
