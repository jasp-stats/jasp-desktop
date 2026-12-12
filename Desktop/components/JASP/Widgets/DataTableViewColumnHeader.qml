import QtQuick
import QtQuick.Controls
import JASP.Controls		as JaspControls
import QtQml.Models

Rectangle
{
	id:			headerRoot
	color:		(dataTableView.gotoColumn === columnIndex
				|| (!ribbonModel.dataMode || dataTableView.view.selectionMin.x == -1
					? columnModel.chosenColumn === columnIndex && columnModel.visible
					: (dataTableView.view.selectionMin.x <= columnIndex && dataTableView.view.selectionMax.x >= columnIndex))
				)
				? jaspTheme.itemSelectedNoFocusColor
				: jaspTheme.buttonColor
	
	border.width: 1
	border.color: jaspTheme.borderColor

	signal headerClicked()

	Accessible.role:		Accessible.ColumnHeader
	Accessible.name:		qsTr("Column: %1").arg(headerText)
	Accessible.description:	columnDescription || ""
	Accessible.onPressAction:	{ headerRoot.headerClicked(); }

	readonly	property int	__iconDim:			baseBlockDim * preferencesModel.uiScale
	readonly	property bool	__isSortColumn:		dataSetModel.rowSortColumnName !== "" && dataSetModel.rowSortColumnName === headerText

	function getColumnTypeIcon(type)
	{
		return String(dataSetModel.columnTypesWithIcons()[type]) === "" ? "" : jaspTheme.iconPath + dataSetModel.columnTypesWithIcons()[type]
	}


	Keys.onPressed: (event) =>
	{
		var controlPressed	= Boolean(event.modifiers & Qt.ControlModifier)

		if (controlPressed)
		{
			switch(event.key)
			{
			case Qt.Key_C:
				theView.copy(Qt.point(columnIndex, -1));
				event.accepted = true;
				break;
			case Qt.Key_X:
				theView.cut(Qt.point(columnIndex, -1));
				event.accepted = true;
				break;
			case Qt.Key_V:
				theView.paste(Qt.point(columnIndex, -1));
				event.accepted = true;
				break;
			}
		}
	}

	Item
	{
		id:						colIconArea
		anchors.verticalCenter: parent.verticalCenter
		anchors.left:			parent.left
		anchors.margins:		4 * jaspTheme.uiScale

		//Currency columns show their actual symbol as the "icon" when one is known: the identity
		//belongs to the data, not to a generic glyph. Everything else uses the type icon.
		property bool	showSymbolGlyph:	columnType === columnTypeCurrency && columnCurrencySymbol !== ""
		property string	iconSource:			getColumnTypeIcon(columnType)
		property int	iconDimension:		headerRoot.__iconDim

		width:					showSymbolGlyph ? iconDimension : (iconSource == "" ? 0 : iconDimension)
		height:					iconDimension

		function setColumnType(newColumnType)
		{
			dataTableView.view.setColumnType(columnIndex, newColumnType)
		}

		function openTypeMenu()
		{
			var functionCall      = function (index)
			{
				colIconArea.setColumnType(columnTypesModel.getType(index));
				customMenu.hideMenus()
			}

			var props = {
				"model":		columnTypesModel,
				"functionCall": functionCall,
				"menuTitle":	qsTr("Column type menu for %1").arg(headerText)
			};

			customMenu.scrollOri.x	= dataTableView.contentX;
			customMenu.scrollOri.y	= 0;

			customMenu.toggle(headerRoot, props);

			customMenu.menuScroll.x	= Qt.binding(function() { return -1 * (dataTableView.contentX - customMenu.scrollOri.x); });
			customMenu.menuScroll.y	= 0;
			customMenu.menuMinIsMin	= true
			customMenu.sceneWidth	= Qt.binding(function() { return dataTableView.width + dataTableView.x })
		}

		Text
		{
			id:					colSymbolGlyph
			anchors.centerIn:	parent
			visible:			colIconArea.showSymbolGlyph
			text:				columnCurrencySymbol
			font.family:		jaspTheme.font.family
			font.bold:			true
			font.pixelSize:		colIconArea.iconDimension * 0.72
			color:				jaspTheme.textEnabled
		}

		Image
		{
			id:					colIcon
			anchors.fill:		parent
			visible:			!colIconArea.showSymbolGlyph && colIconArea.iconSource !== ""
			source:				visible ? colIconArea.iconSource : ""
			sourceSize {	width:	width * 2
							height:	height * 2 }
		}

		MouseArea
		{
			enabled:			!virtual && computedColumnType !== computedColumnTypeAnalysis
			anchors.fill:		parent
			//qualified with the id: signal handlers resolve through the scope object and ids,
			//not through the item parent chain, so a bare openTypeMenu() is a ReferenceError.
			onClicked:			colIconArea.openTypeMenu()

			Accessible.role:			Accessible.PushButton
			Accessible.name:			qsTr("Change column type: %1").arg(headerText)
			Accessible.description:		qsTr("Open menu to change type for column %1").arg(headerText)
			Accessible.onPressAction:	{ if (enabled) colIconArea.openTypeMenu(); }

			hoverEnabled:		true
			ToolTip.visible:	containsMouse
			ToolTip.text:		qsTr("Click here to change column type")
			ToolTip.timeout:	3000
			ToolTip.delay:		500
			ToolTip.toolTip.background:		Rectangle { color: jaspTheme.tooltipBackgroundColor; radius: jaspTheme.borderRadius }
			cursorShape:		enabled ? Qt.PointingHandCursor : Qt.ArrowCursor
		}
	}


	Text
	{
		id:							headerTextItem

		text:						headerText
		font:						jaspTheme.font
		color:						jaspTheme.textEnabled
		textFormat:					Text.Normal
		elide:						Text.ElideRight
		horizontalAlignment:		Text.AlignLeft

		anchors.left:				colIconArea.right
		anchors.leftMargin:			colIconArea.anchors.margins
		anchors.verticalCenter:		headerRoot.verticalCenter
		anchors.right:				colIsComputed.left
	}
	
	DataTableViewColumnHeaderComputedColumnInfo
	{
		id:						colIsComputed

		anchors.right:			sortIndicator.left
		anchors.verticalCenter: parent.verticalCenter
		anchors.margins:		columnIsComputed ? 2 * jaspTheme.uiScale : 0
	}

	Image
	{
		id:						sortIndicator

		width:					headerRoot.__isSortColumn ? headerRoot.__iconDim : 0
		height:					headerRoot.__iconDim

		//The same icons the variables list's sort button uses: A-Z / Z-A
		source:					dataSetModel.rowSortAscending ? jaspTheme.iconPath + "sort-az.png" : jaspTheme.iconPath + "sort-za.png"
		sourceSize {	width:	headerRoot.__iconDim * 2
						height:	headerRoot.__iconDim * 2 }

		anchors.right:			colFilterOn.left
		anchors.margins:		headerRoot.__isSortColumn ? 2 * jaspTheme.uiScale : 0
		anchors.verticalCenter:	headerRoot.verticalCenter

		//z above the header's own click area, which spans the rest of the header
		MouseArea
		{
			z:					1
			enabled:			headerRoot.__isSortColumn
			anchors.fill:		parent
			hoverEnabled:		true
			cursorShape:		Qt.PointingHandCursor
			ToolTip.visible:	containsMouse
			ToolTip.text:		dataSetModel.rowSortAscending ? qsTr("Sorted ascending, click for the sort options") : qsTr("Sorted descending, click for the sort options")
			onClicked: (mouse) => dataTableView.showSortMenu(sortIndicator, mapToGlobal(mouse.x, mouse.y), columnIndex)
		}
	}


	Image
	{
		id:						colFilterOn

		width:					columnIsFiltered ? headerRoot.__iconDim : 0
		height:					headerRoot.__iconDim

		source:					jaspTheme.iconPath + "filter.png"
		sourceSize {	width:	headerRoot.__iconDim * 2
						height:	headerRoot.__iconDim * 2 }

		anchors.right:			parent.right
		anchors.margins:		columnIsFiltered ? 2 * jaspTheme.uiScale : 0
		anchors.verticalCenter:	parent.verticalCenter
	}

	Image
	{
		id:						addIcon
		source:					jaspTheme.iconPath + "round_addition.png"
		width:					virtual && dataSetModel.columnCount() === columnIndex ? headerRoot.__iconDim : 0
		height:					headerRoot.__iconDim

		sourceSize {	width:	width * 2
						height:	height * 2 }

		anchors.centerIn:		parent
	}


	MouseArea
	{
		//colIcon is a child of colIconArea: anchoring to it is a "nephew" anchor, which QML silently
		//ignores (zero geometry, dead double-click). colIconArea.right is the legal sibling form.
		anchors.left:		colIconArea.right
		anchors.top:		parent.top
		anchors.bottom:		parent.bottom
		anchors.right:		parent.right
		acceptedButtons:	Qt.LeftButton | Qt.RightButton
		//The header owns its press in data mode: dragging over headers must extend the column
		//selection, not flick the view.
		preventStealing:	ribbonModel.dataMode
		onDoubleClicked:	(mouseEvent)=>
		{
			if(mouseEvent.button !== Qt.LeftButton)
				return;

			if (columnModel.chosenColumn === columnIndex && columnModel.visible)
				columnModel.visible = false;
			else
			{
				columnModel.chosenColumn	= columnIndex;
				columnModel.visible			= true;
			}

		}

		onPressed:	(mouseEvent)=>
		{
			if(columnIndex >= 0 && mouseEvent.button === Qt.LeftButton)
			{
				dataTableView.gotoColumn = -1	//header click replaces the Go-to header highlight
				headerRoot.forceActiveFocus()
				headerRoot.headerClicked()

				dataTableView.view.select(-1, columnIndex, mouseEvent.modifiers & Qt.ShiftModifier, mouseEvent.modifiers & Qt.ControlModifier)
				columnModel.chosenColumn = columnIndex;

				if (virtual && dataSetModel.columnCount() === columnIndex)
					columnModel.visible	= true;
			}
		}

		onClicked:	(mouseEvent)=>
		{
			if(columnIndex >= 0 && mouseEvent.button === Qt.RightButton)
			{
				//ribbonModel.dataMode = true
				dataTableView.showPopupMenu(parent, mapToGlobal(mouseEvent.x, mouseEvent.y), -1, columnIndex)
			}
		}
		
		onPositionChanged:	(mouseEvent) =>
		{
			//Dragging over column headers extends the selection across columns, and scrolls when
			//the drag reaches the viewport edge (like dragging over cells does; no vertical
			//scrolling: the mouse is on the header, not over a row)
			if((mouseEvent.buttons & Qt.LeftButton) && !(mouseEvent.modifiers & Qt.ControlModifier))
			{
				dataTableView.view.select(-1, columnIndex, true, false)
				dataTableView.view.pollSelectScroll(-1, columnIndex)
			}
		}

		hoverEnabled:		true
		ToolTip.visible:	containsMouse
		ToolTip.text:		virtual ? qsTr("Add column")
								:   ("<b>" + columnTitle + "</b>"
									+ (computedColumnType === computedColumnTypeAnalysis ? "<br>" + qsTr("Computed by an analysis") + "<br>": "")
									+ (columnDescription === "" ? "" : "<br><i>" + columnDescription + "</i>")
									+ "<br><br>"
									+ (!columnModel.visible	? qsTr("Doubleclick here to change variable settings")
															: (columnModel.chosenColumn === columnIndex ? qsTr("Doubleclick here to close variable window")
																										: qsTr("Click here to change selected variable")
															  )
									  )
									+ (columnError == "" ? "" : "<br><br>" + qsTr("Computed column has error:<br>") + "<code'>" + columnError.replace("\n","<br>") + "</code>")
								  )
		cursorShape:		Qt.PointingHandCursor
	}

	//Drag the right edge to resize, doubleclick to fit the column to its contents again.
	//Lives at the end of the file so it sits on top of the header's own click area.
	Rectangle
	{
		id:					columnResizeHandle
		width:				6 * jaspTheme.uiScale
		color:				columnResizeHandleMouse.containsPress ? jaspTheme.grayLighter
							: columnResizeHandleMouse.containsMouse ? jaspTheme.grayMuchLighter : "transparent"
		anchors.right:		parent.right
		anchors.top:		parent.top
		anchors.bottom:		parent.bottom
		enabled:			!virtual

		MouseArea
		{
			id:						columnResizeHandleMouse
			anchors.fill:			parent
			hoverEnabled:			true
			cursorShape:			Qt.SizeHorCursor
			acceptedButtons:		Qt.LeftButton
			preventStealing:		true //a resize drag must never become a flick

			onPressed:				(mouse) => dataTableView.view.beginColumnResize(columnIndex, mapToGlobal(mouse.x, 0).x)
			onPositionChanged:		(mouse) => { if(mouse.buttons & Qt.LeftButton) dataTableView.view.updateColumnResize(mapToGlobal(mouse.x, 0).x) }
			onReleased:				dataTableView.view.endColumnResize()
			//If the grab is lost some other way (e.g. the window loses the mouse), still end the drag:
			//otherwise the view would keep "resizing" this column on stale move events.
			onCanceled:				dataTableView.view.endColumnResize()
			onDoubleClicked:		dataTableView.view.autoFitColumn(columnIndex)

			ToolTip.visible:		containsMouse
			ToolTip.text:			qsTr("Drag to resize the column, doubleclick to fit it to its contents")
			ToolTip.timeout:		3000
			ToolTip.delay:			500
			ToolTip.toolTip.background:	Rectangle { color: jaspTheme.tooltipBackgroundColor; radius: jaspTheme.borderRadius }
		}
	}
}
