import QtQuick
import QtQuick.Controls
import JASP.Controls		as JaspControls
import QtQml.Models


Rectangle
{
	color:	ribbonModel.dataMode && (dataTableView.view.selectionMin.y <= rowIndex && dataTableView.view.selectionMax.y >= rowIndex) 
			? jaspTheme.itemSelectedNoFocusColor 
			: jaspTheme.buttonColor

	Accessible.role:		Accessible.RowHeader
	Accessible.name:		qsTr("Row %1").arg(rowNumber + 1)
	Accessible.description:	qsTr("Row header for row %1. Click to select, shift for multi-select.")
								.arg(rowNumber + 1)
	Text
	{
		text:				rowNumber
		font:				jaspTheme.font
		anchors.centerIn:	parent
		color:				virtual ? jaspTheme.textDisabled : jaspTheme.textEnabled
	}

	MouseArea
	{
		anchors.fill:		parent
		//enabled:			ribbonModel.dataMode
		hoverEnabled:		true
		//The row header owns its press in data mode: dragging over headers must extend the
		//selection, not flick the view.
		preventStealing:	ribbonModel.dataMode
		ToolTip.visible:	containsMouse
		ToolTip.text:		qsTr("Click here to select the row, hold shift for selecting multiple.")
		ToolTip.timeout:	3000
		ToolTip.delay:		500
		ToolTip.toolTip.background:		Rectangle { color: jaspTheme.tooltipBackgroundColor; radius: jaspTheme.borderRadius }
		cursorShape:		Qt.PointingHandCursor
		acceptedButtons:	Qt.LeftButton | Qt.RightButton
		onPressed: 			(mouseEvent)=>
							{
								if(mouseEvent.button === Qt.LeftButton)
								{
									dataTableView.view.forceActiveFocus()
									dataTableView.view.select(rowIndex, -1, mouseEvent.modifiers & Qt.ShiftModifier, mouseEvent.modifiers & Qt.ControlModifier);
								}
							}

		onPositionChanged:	(mouseEvent) =>
							{
								//Dragging over row headers extends the selection across rows, and
								//scrolls when the drag reaches the viewport edge (no horizontal
								//scrolling: the mouse is on the header, not over a column)
								if((mouseEvent.buttons & Qt.LeftButton) && !(mouseEvent.modifiers & Qt.ControlModifier))
								{
									dataTableView.view.select(rowIndex, -1, true, false)
									dataTableView.view.pollSelectScroll(rowIndex, -1)
								}
							}

		onClicked: 			(mouseEvent)=>
							{
								if(mouseEvent.button === Qt.RightButton)
									dataTableView.showPopupMenu(parent, mapToGlobal(mouseEvent.x, mouseEvent.y), rowIndex, -1);
							}
	}
}
