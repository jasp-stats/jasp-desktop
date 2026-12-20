import QtQuick
import QtQuick.Controls
import JASP.Controls		as JaspControls
import QtQml.Models
import QtQuick.Layouts
Item
{
					id:			itemDelegateItem
	property bool	showShadow:	itemShadowText !== undefined && itemText !== undefined && itemText !== itemShadowText

	Accessible.role:		Accessible.Cell
	Accessible.name:		qsTr("Row %1, Col %2: %3")
								.arg(rowIndex + 1)
								.arg(columnName || columnIndex + 1)
								.arg(itemText || "")
	Accessible.description:	qsTr("Data cell at row %1, column %2")
								.arg(rowIndex + 1)
								.arg(columnName || columnIndex + 1)
	
	TextMetrics
	{
		id:		itemDelegateTextMetrics
		font:	itemDelegateText.font
		text:	itemText === undefined ? "" : itemText
		
		
		property real specialWidth:				! showShadow
												? itemDelegateItem.width 
												: Math.max(
													Math.min(itemDelegateTextMetrics.width, itemDelegateItem.width / 2), 
													itemDelegateItem.width
												)
	}
	
	TextMetrics
	{
		id:		itemDelegateLabelMetrics
		font:	itemDelegateLabel.font
		text:	itemShadowText === undefined ? "" : itemShadowText
	}

	RowLayout
	{
		anchors.fill:				parent
		spacing:					jaspTheme.itemPadding
		
		Text
		{
			id:						itemDelegateText
			text:					itemText === undefined ? "" : itemText
			textFormat:				Text.PlainText
			color:					itemActive ? jaspTheme.textEnabled : jaspTheme.textDisabled
			font:					jaspTheme.font
			verticalAlignment:		Text.AlignVCenter
			elide:					Text.ElideRight
			horizontalAlignment:	Text.AlignLeft
			height:					parent.height
			padding:				0
			Layout.maximumWidth:	! showShadow 
									? parent.width 
									: itemDelegateLabelMetrics.width > parent.width / 2
									? parent.width / 2
									: parent.width - ( itemDelegateLabelMetrics.width + 2*jaspTheme.itemPadding)
		}
			
		Text
		{
			id:						itemDelegateLabel
			text:					itemShadowText === undefined ? "" : itemShadowText
			textFormat:				Text.PlainText
			color:					jaspTheme.textDisabled
			font:					jaspTheme.font
			verticalAlignment:		Text.AlignVCenter
			horizontalAlignment:	Text.AlignRight
			elide:					Text.ElideLeft
			visible:				showShadow
			height:					parent.height
			padding:				0
			Layout.fillWidth:		true
		}
	}

	JASPMouseAreaToolTipped
	{
		z:					1234
		hoverEnabled:		true
		anchors.fill:		itemHighlight
		acceptedButtons:	Qt.LeftButton | Qt.RightButton
		//Data mode: the grid owns the press so a drag selects cells instead of the flickable
		//dragging the data around. Analysis mode: dragging flicks, as it always did.
		preventStealing:	ribbonModel.dataMode

		toolTipText:		(itemShadowText !== undefined && itemText !== undefined && itemText !== itemShadowText)
								? ((itemDelegateText.truncated || itemDelegateLabel.truncated) ? qsTr("%1 - %2").arg(itemText).arg(itemShadowText) : "")
								: (itemDelegateText.truncated ? itemText : "")

		onPressed: (mouse) =>
		{
			dataTableView.gotoColumn = -1	//a click anywhere in the data drops the Go-to header highlight

			//All press semantics (plain = select+anchor+draggable, shift = extend and keep dragging,
			//ctrl = toggle) live in DataSetViewBase::pressCell so the QML cannot re-anchor by accident.
			//
			//In every mode a press puts the keyboard focus in the grid: a click in the data says the user
			//works there, so Ctrl+F opens the data's Find window and not the results search (MainPage.qml
			//decides that on the focus). Outside the data mode nothing else happens: no selection, no edit.
			dataTableView.view.forceActiveFocus()

			if(!ribbonModel.dataMode)
				return;

			if(mouse.button === Qt.LeftButton)
				dataTableView.view.pressCell(rowIndex, columnIndex, mouse.modifiers)
			//Excel semantics: right-clicking a cell that is not in the selection selects it first,
			//so the menu's cut/copy/fill act on the clicked cell instead of a stale selection.
			else if(mouse.button === Qt.RightButton && !dataTableView.view.isSelected(rowIndex, columnIndex))
				dataTableView.view.select(rowIndex, columnIndex, false, false)
		}

        onClicked:	(mouse) =>
		{
			//In onClicked the button has just been released, so mouse.buttons is already Qt.NoButton:
			//a right-click must be tested with mouse.button. (The old mouse.buttons check never
			//matched for a right-click, so the data menu only ever showed on the headers and the
			//cell editor, never on the cell itself.)
			if(mouse.button === Qt.RightButton)
			{
				//No upfront mode switch here: the menu opens in whatever mode is showing, and an
				//entry that writes data asks for the data (editing) mode itself, per action, through
				//DataSetViewBase::dataModeRequested (the ribbon is hooked up to it in MainWindow).
				//The press never selects in analysis mode (selection is a data-mode affair), so
				//select the clicked cell now for the menu's cut/copy/fill to act on. When the cell
				//is already in the selection the selection survives, exactly like Excel.
				if(!dataTableView.view.isSelected(rowIndex, columnIndex))
					dataTableView.view.select(rowIndex, columnIndex, false, false)

				dataTableView.view.clearEdit()
				dataTableView.showPopupMenu(itemHighlight, mapToGlobal(mouse.x, mouse.y), rowIndex, columnIndex);
			}

			if (columnModel.visible)
				columnModel.chosenColumn = columnIndex
		}

		onDoubleClicked: (mouse) =>
		{
			if(mouse.button !== Qt.LeftButton)
				return

			//Click selects, double-click (or F2, or typing) edits: Excel/SPSS style. In analysis
			//mode the data is not editable, so a double-click takes you to the data (editing)
			//mode instead - like double-clicking a cell in Excel's formula view.
			if(!ribbonModel.dataMode)
				ribbonModel.dataMode = true
			else if(itemEditable)
				dataTableView.view.edit(rowIndex, columnIndex)
		}

		onReleased:			dataTableView.view.releaseCell()
		onCanceled:			dataTableView.view.releaseCell()

		onPositionChanged:	(mouse) =>
		{
			if(ribbonModel.dataMode && Boolean(mouse.buttons & Qt.LeftButton))
				dataTableView.view.dragCell(rowIndex, columnIndex, mouse.modifiers)
		}

	}

	Rectangle
	{
		id:				itemHighlight
		visible:		ribbonModel.dataMode && (dataTableView.selection && dataTableView.selection.hasSelection && dataTableView.view.isSelected(rowIndex, columnIndex))

		color:			jaspTheme.itemHighlight
		opacity:		1.0
		z:				-1

		anchors
		{
			fill:			 parent
			topMargin:		-dataTableView.itemVerticalPadding
			leftMargin:		-dataTableView.itemHorizontalPadding
			rightMargin:	-dataTableView.itemHorizontalPadding
			bottomMargin:	-dataTableView.itemVerticalPadding
		}
	}

	//The cell the find bar found last: colored in every mode, because the selection (above) is only
	//drawn in the data (edit) mode and a match would otherwise be invisible while viewing analyses.
	Rectangle
	{
		id:				findMatchHighlight
		objectName:		"findMatchHighlight"
		visible:		dataTableView.view.findMatchRow === rowIndex && dataTableView.view.findMatchCol === columnIndex
		color:			jaspTheme.findMatchColor
		z:				-1

		anchors
		{
			fill:			 parent
			topMargin:		-dataTableView.itemVerticalPadding
			leftMargin:		-dataTableView.itemHorizontalPadding
			rightMargin:	-dataTableView.itemHorizontalPadding
			bottomMargin:	-dataTableView.itemVerticalPadding
		}
	}

}
