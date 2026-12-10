import QtQuick
import QtQuick.Controls
import JASP.Controls		as JaspControls
import QtQml.Models
import QtQuick.Layouts

FocusScope
{
	id: __myRoot

	Accessible.role:	Accessible.Table
	Accessible.name:	qsTr("Data Table View")

	Accessible.onPressAction:	{ focusAndEdit(); }

	JaspControls.ALTNavigation.enabled:				true
	JaspControls.ALTNavigation.requestedPostfix:	"V"
	JaspControls.ALTNavigation.onTagMatch:			{ focusAndEdit(); }

	function focusAndEdit()
	{
		__myRoot.forceActiveFocus();
		var col = dataTableView.view.selectionMin.x >= 0 ? dataTableView.view.selectionMin.x : 0;
		var row = dataTableView.view.selectionMin.y >= 0 ? dataTableView.view.selectionMin.y : 0;
		dataTableView.view.select(row, col, false, false);
		dataTableView.view.edit(row, col);
	}

	signal doubleClicked()
	
	property alias isMainDataViewer:		dataTableView.isMainDataViewer
	property real calculatedMinimumHeight:	200 * jaspTheme.uiScale + (!computeDataSetPanel.visible ? 0 : computeDataSetPanel.height + jaspTheme.generalAnchorMargin)

	//Find bar: opened with Ctrl+F, searched through the view's find machinery so it walks exactly
	//the shown cells the user sees. F3/Shift+F3 repeat the last search; while the grid itself has
	//focus those keys are handled by DataSetViewBase (its ShortcutOverride suppresses these).
	//Ctrl+F itself lives in MainPage.qml: the results page wants the same key for "Search in results",
	//and two enabled shortcuts on one key cancel each other out, so that single shortcut decides which
	//one opens and calls openFind() (through DataPanel.openDataFind) for the data.
	function openFind() { dataFindBar.openFind() }
	
	//Fired when the focus is anywhere outside the grid (there the grid's own key handling owns F3).
	//The text is remembered first so the grid's own F3 (which reads the remembered search) is never
	//behind the field.
	Shortcut
	{
		sequence:		"F3"
		onActivated:
		{
			dataTableView.view.rememberSearch(dataFindInput.text, dataFindCase.checked)
			if(dataFindInput.text !== "") dataTableView.view.findNext(dataFindInput.text, dataFindCase.checked)
		}
	}

	Shortcut
	{
		sequence:		"Shift+F3"
		onActivated:
		{
			dataTableView.view.rememberSearch(dataFindInput.text, dataFindCase.checked)
			if(dataFindInput.text !== "") dataTableView.view.findPrev(dataFindInput.text, dataFindCase.checked)
		}
	}
	
	//Go to row/column: the small input in the status bar. A bare integer (or #N) jumps to that row
	//number in the current column, any other text to the column by name/title.
	Shortcut
	{
		sequences:		["Ctrl+G"]
		onActivated:
		{
			goToInput.forceActiveFocus()
			goToInput.selectAll()
		}
	}

	Rectangle
	{
		color:			jaspTheme.white
		anchors.fill:	parent
		z:				-1
		border.width:	1
		border.color:	jaspTheme.uiBorder

		Rectangle
		{
			id:					changeModeNotifier
			anchors.centerIn:	parent
			height:				changeModeNotifierText.implicitHeight * 1.5
			width:				changeModeNotifierText.implicitWidth + 2 * jaspTheme.generalMenuMargin
			radius:				20
			color:				jaspTheme.grayDarker
			opacity:			changeModeNotifierTimer.running ? 0.8 : 0
			visible:			opacity > 0

			Behavior on opacity	{ enabled: preferencesModel.animationsOn; PropertyAnimation { duration: 100 } }

			Connections
			{
				target:				ribbonModel
				function onDataModeChanged()
				{
					if (ribbonModel.dataMode)
						changeModeNotifierTimer.restart()
				}
			}

			Timer
			{
				id:				changeModeNotifierTimer
				running:		false
				repeat:			false
				interval:		900
			}

			Text
			{
				id:					changeModeNotifierText
				color:				jaspTheme.white
				font.family: 		jaspTheme.fontLabel.family
				font.bold:			jaspTheme.fontLabel.bold
				font.pixelSize:		26
				anchors.centerIn:	parent
				text:				qsTr("Change to data editing mode")
				z:					2
			}
		}

		JASPDataView
		{
			focus:					__myRoot.focus

			id:						dataTableView
			anchors.top:			dataStatusBar.bottom
			anchors.left:			parent.left
			anchors.right:			parent.right
			anchors.bottom:			computeDataSetPanel.visible ? computeDataSetPanel.top : dataSelectionBar.top

			itemHorizontalPadding:	8 * jaspTheme.uiScale
			itemVerticalPadding:	8 * jaspTheme.uiScale

			model:					dataSetModel
			cacheItems:				true //!ribbonModel.dataMode
			maxColWidth:			250 * jaspTheme.uiScale
			expandDataSet:			ribbonModel.dataMode
			onDoubleClicked:		__myRoot.doubleClicked()

			function showPopupMenu(fromItem, globalPos, rowIndex, columnIndex)
			{
				var ctrlCmd = MACOS ? qsTr("Cmd") : qsTr("Ctrl");
				var point   = Qt.point(columnIndex, rowIndex);
				var isVirtual	= dataTableView.view.isVirtual(point);
				var isColHeader = dataTableView.view.isColumnHeader(point);
				var isRowHeader = dataTableView.view.isRowHeader(point);
				var isCell		= dataTableView.view.isCell(point);

				var menuModel =
				[
					{ text: qsTr("Select All"),	shortcut: qsTr("%1+A").arg(ctrlCmd),											func: function() { dataTableView.view.selectAll() },			icon: "menu-select-all",	enabled: !isVirtual				},

					{ text: "---" },

					{ text: qsTr("Cut"),			shortcut: qsTr("%1+X").arg(ctrlCmd),										func: function() { dataTableView.view.cut(point) },				icon: "menu-data-cut",		enabled: !isVirtual				},
					{ text: qsTr("Copy"),			shortcut: qsTr("%1+C").arg(ctrlCmd),										func: function() { dataTableView.view.copy(point) },			icon: "menu-data-copy",		enabled: !isVirtual				},
					{ text: qsTr("Paste"),			shortcut: qsTr("%1+V").arg(ctrlCmd),										func: function() { dataTableView.view.paste(point)},			icon: "menu-data-paste"										},
					{ text: qsTr("Fill down"),		shortcut: qsTr("%1+D").arg(ctrlCmd),										func: function() { dataTableView.view.fillDown(); },										enabled: !isVirtual				},
					{ text: qsTr("Fill right"),																					func: function() { dataTableView.view.fillRight(); },										enabled: !isVirtual				},
					{ text: qsTr("Clear cells"),	shortcut: qsTr("Del"),														func: function() { dataTableView.view.cellsClear(); },			icon: "menu-cells-clear",	enabled: !isVirtual				},
					{ text: qsTr("Undo: %1").arg(dataTableView.view.undoText()),	shortcut: qsTr("%1+Z").arg(ctrlCmd),		func: function() { dataTableView.view.undo() },					icon: "menu-undo",			enabled: dataTableView.view.undoText() !== ""	},
					{ text: qsTr("Redo: %1").arg(dataTableView.view.redoText()),	shortcut: qsTr("%1+Shift+Z").arg(ctrlCmd),	func: function() { dataTableView.view.redo() },					icon: "menu-redo",			enabled: dataTableView.view.redoText() !== ""	},
				]
				
				
				if(!isVirtual && (isCell || isRowHeader))
				{
					menuModel.push({ text: "---" })
					if (isCell)
						menuModel.push({ text: qsTr("Select row"),									func: function() { dataTableView.view.select(				rowIndex, -1) },				icon: "menu-row-select"				})
					menuModel.push(
						{ text: qsTr("Insert row above"),											func: function() { dataTableView.view.rowInsertBefore(		rowIndex) },					icon: "menu-row-insert-before"		},
						{ text: qsTr("Insert row below"),											func: function() { dataTableView.view.rowInsertAfter(		rowIndex) },					icon: "menu-row-insert-after"		},
						{ text: qsTr("Delete row"),													func: function() { dataTableView.view.rowsDelete(			rowIndex);},					icon: "menu-row-remove"				})
				}

				if(!isVirtual && (isCell || isColHeader))
				{
					menuModel.push({ text: "---" });
					if (isCell)
						menuModel.push({ text: qsTr("Select column"),								func: function() { dataTableView.view.select(				-1, columnIndex) },				icon: "menu-column-select"			})
					menuModel.push(
						{ text: qsTr("Delete column"),												func: function() { dataTableView.view.columnsDelete(		columnIndex) },					icon: "menu-column-remove"			},
						{ text: qsTr("Insert column before"),										func: function() { dataTableView.view.columnInsertBefore(	columnIndex)				},	icon: "menu-column-insert-before"	},
						{ text: qsTr("Insert column after"),										func: function() { dataTableView.view.columnInsertAfter(	columnIndex)				},	icon: "menu-column-insert-after"	},
						{ text:	"---" },
						{ text: qsTr("Insert constructor column before"),							func: function() { dataTableView.view.columnInsertBefore(	columnIndex, true, false)	},	icon: "menu-column-insert-before"	},
						{ text: qsTr("Insert constructor column after"),							func: function() { dataTableView.view.columnInsertAfter(	columnIndex, true, false)	},	icon: "menu-column-insert-after"	},
						{ text: qsTr("Insert R column before"),										func: function() { dataTableView.view.columnInsertBefore(	columnIndex, true, true)	},	icon: "menu-column-insert-before"	},
						{ text: qsTr("Insert R column after"),										func: function() { dataTableView.view.columnInsertAfter(	columnIndex, true, true)	},	icon: "menu-column-insert-after"	},
						{ text:	"---" })
					menuModel = menuModel.concat(sortMenuEntries(columnIndex))
					menuModel.push(
						{ text:	"---" },
						{ text: qsTr("Reverse values"),												func: function() { dataTableView.view.columnReverseValues(	columnIndex)				},	icon: "menu-column-reverse-values"	},
						{ text: qsTr("Order labels by values"),										func: function() { dataTableView.view.columnautoSortByValues(	columnIndex)				},	icon: "menu-column-order-by-values"	}
						)

				 }

				showMenu(fromItem, globalPos, menuModel, qsTr("Context menu"));
			}

			//The three row-sort entries, with the check-mark on the current state of the filter's sort
			//spec: shared by the column context menu and the header's sort popup, which must offer
			//exactly the same options (like the variables list's SortMenuModel/SortMenuButton).
			function sortMenuEntries(columnIndex)
			{
				var state	= dataSetModel.rowSortStateForColumn(columnIndex)
				var check	= jaspTheme.currentIconPath() + "check-mark.png"

				return	[
							{ text: qsTr("None"),				func: function() { dataSetModel.clearRowSort() },						iconSource: state === 0 ? check : ""	},
							{ text: qsTr("Sort by name A-Z"),	func: function() { dataSetModel.sortColumn(columnIndex, true) },		iconSource: state === 1 ? check : ""	},
							{ text: qsTr("Sort by name Z-A"),	func: function() { dataSetModel.sortColumn(columnIndex, false) },		iconSource: state === 2 ? check : ""	},
						]
			}

			//Turns a menuModel (text/func/icon/iconSource/shortcut/enabled entries, "---" separators)
			//into the parallel arrays CustomMenu.show expects. An empty menuTitle omits the key, which
			//keeps CustomMenu's own default title - exactly like not passing the key at all.
			function showMenu(fromItem, globalPos, menuModel, menuTitle)
			{
				var menuText		= []
				var menuShortcuts	= []
				var menuFunctions	= []
				var menuIcons		= []
				var menuEnabled		= []

				for (var i = 0; i < menuModel.length; i++)
				{
					var menu = menuModel[i]

					menuText		.push(!menu.hasOwnProperty("text")		? "???"			: menu["text"]								)
					menuFunctions	.push(!menu.hasOwnProperty("func")		? function() {} : menu["func"]								)
					//iconSource carries a complete path (e.g. a png like the check-mark); icon is a name inside the theme icon dir (svg)
					menuIcons		.push( menu.hasOwnProperty("iconSource")? menu["iconSource"]
											: !menu.hasOwnProperty("icon")	? ""			: jaspTheme.iconPath + menu["icon"] + ".svg")
					menuShortcuts	.push(!menu.hasOwnProperty("shortcut")	? ""			: menu["shortcut"]							)
					menuEnabled		.push(!menu.hasOwnProperty("enabled")	? true			: menu["enabled"]							)
				}

				var props = {
					"hasIcons":		true,
					"model":		menuText,
					"icons":		menuIcons,
					"shortcut":		menuShortcuts,
					"enabled":		menuEnabled,
					"functionCall": function (index)
					{
						menuFunctions[index]();
						customMenu.hideMenus()
					}
				};

				if(menuTitle !== "")
					props["menuTitle"] = menuTitle;

				var fromItemPos = fromItem.mapFromGlobal(globalPos.x, globalPos.y)

				customMenu.show(fromItem, props, fromItemPos.x, fromItemPos.y);
			}

			//The sort popup: the same three options and check-mark presentation the variables list's
			//sort menu (SortMenuModel/SortMenuButton) uses, driven from the filter's sort spec.
			function showSortMenu(fromItem, globalPos, columnIndex)
			{
				showMenu(fromItem, globalPos, sortMenuEntries(columnIndex), "");
			}

			//Keyboard handling (navigation, editing, clipboard, undo/redo) lives in DataSetViewBase (C++).
			//The in-cell editor forwards its keys through DataSetViewBase::handleEditKey.

			editDelegate:			DataTableViewEdit {}
			itemDelegate:			DataTableViewItem {}
			rowNumberDelegate:		DataTableViewRowHeader {}
			columnHeaderDelegate:	DataTableViewColumnHeader {}

			leftTopCornerItem:
				Item
				{
					width:			dataTableView.rowNumberWidth
					
					JaspControls.RectangularButton
					{
						id:				filterToggleButton
						
						toolTip:		filterModel.filterVisible ? qsTr("Hide filter") : qsTr("Show filter")
						iconSource:		jaspTheme.iconPath + "filter.png"
						onClicked:		filterModel.filterVisible = !filterModel.filterVisible
						border.width:	1
						
						anchors
						{
							fill:		parent
							margins:	-1
						}
					}
				}

			extraColumnItem:
				JaspControls.RectangularButton
				{
					id:				addColumnButton
					x:				2.5
					y:				-1
					width:			visible ? height + 2 : 0
					toolTip:		qsTr("Add computed column")
					iconSource:		jaspTheme.iconPath + "/addition-sign.svg"
					onClicked:		createComputeDialog.open()
					border.width:	1
					visible:		!dataTableView.expandDataSet
				}


		}

		
		Rectangle
		{
			id:				dataStatusBar			
			color:			jaspTheme.grayMuchLighter
			border.color:	jaspTheme.grayLighter
			border.width:	1
			
			anchors.left:	parent.left
			anchors.right:	parent.right
			anchors.top:	parent.top
			
			height:			rowLayoutStatusBar.height + jaspTheme.generalAnchorMargin * 2
			
		
			Flickable
			{
				
				
				contentWidth:		rowLayoutStatusBar.width
				contentHeight:		rowLayoutStatusBar.height
	
				anchors.fill:		parent
				anchors.margins:	jaspTheme.generalAnchorMargin
				
				
				RowLayout
				{
					id:				rowLayoutStatusBar
					height:			24 * jaspTheme.uiScale
					
					//JaspControls.DropDown
					Text
					{
						id:					filterDropDown
						text:				qsTr("Showing: ") + filterModel.currentFilterTitle
						font:				jaspTheme.font
						color:				jaspTheme.textEnabled						
					}
					
					Repeater
					{
						model: dataSetModel.currentTypeIcons
						
						JaspControls.RoundedButton
						{
							
							iconSource:			jaspTheme.currentIconPath() + modelData
							
							implicitWidth:		rowLayoutStatusBar.height
							implicitHeight:		rowLayoutStatusBar.height
							
							onClicked:			dataSetModel.toggleColType(index, false)
							onDoubleClicked:	dataSetModel.toggleColType(index, true)
						}
					}
					
					TextField
					{
						id:						columnFilterInput
						text:					""
						placeholderText:		qsTr("Column filter")
						font:					jaspTheme.font
						color:					jaspTheme.textEnabled
						onTextChanged:			dataSetModel.columnFilter = text
						height:					rowLayoutStatusBar.height
						padding:				0
						
						hoverEnabled:				true
						ToolTip.visible:			hovered
						ToolTip.text:				qsTr("Type part of a column name to show only the columns whose names contain it (case-sensitive)")
						ToolTip.timeout:			5000
						ToolTip.delay:				500
						ToolTip.toolTip.background:	Rectangle { color: jaspTheme.tooltipBackgroundColor; radius: jaspTheme.borderRadius }
						
						background:				Rectangle
						{
							color:				jaspTheme.controlBackgroundColor
							border.color:		jaspTheme.buttonBorderColor
							border.width:		1
							radius:				jaspTheme.borderRadius
							implicitWidth:		200 * jaspTheme.uiScale
							implicitHeight:		rowLayoutStatusBar.height	
						}
					}
					
					//Go to row/column (Ctrl+G): a bare integer (or #N) jumps to that 1-based row number
					//in the current column, any other text to the column by name/title. Unknown input
					//briefly marks the field and reverts it.
					TextField
					{
						id:						goToInput
						placeholderText:		qsTr("Go to")
						font:					jaspTheme.font
						color:					jaspTheme.textEnabled
						height:					rowLayoutStatusBar.height
						padding:				0
						
						hoverEnabled:				true
						ToolTip.visible:			hovered
						ToolTip.text:				qsTr("Type a row number or a column name and press Enter to go there (%1)").arg(MACOS ? qsTr("Cmd+G") : qsTr("Ctrl+G"))
						ToolTip.timeout:			5000
						ToolTip.delay:				500
						ToolTip.toolTip.background:	Rectangle { color: jaspTheme.tooltipBackgroundColor; radius: jaspTheme.borderRadius }
						
						property bool notFound: false
						
						background:				Rectangle
						{
							color:				jaspTheme.controlBackgroundColor
							border.color:		goToInput.notFound ? jaspTheme.red : jaspTheme.buttonBorderColor
							border.width:		1
							radius:				jaspTheme.borderRadius
							implicitWidth:		100 * jaspTheme.uiScale
							implicitHeight:		rowLayoutStatusBar.height
						}
						
						onAccepted:
						{
							if(text.trim() === "")
								return
							
							if(dataTableView.view.goTo(text))
							{
								text		= ""
								notFound	= false
								dataTableView.view.forceActiveFocus()
							}
							else
							{
								text		= ""
								notFound	= true
								goToFeedbackTimer.restart()
							}
						}
						
						Timer
						{
							id:				goToFeedbackTimer
							interval:		1500
							onTriggered:	goToInput.notFound = false
						}
					}
					
					Text
					{
						id:						selectionStatsText
						text:					dataTableView.view.selectionStats
						visible:				text !== ""
						font:					jaspTheme.font
						color:					jaspTheme.textEnabled
					}
					
	
					//Text
					//{
					//	id:						dataFilterStatusText
					//	text:					filterModel.filter.statusBarText
					//	font:					jaspTheme.font
					//	color:					jaspTheme.textEnabled
					//}
					
				}
			}
		}
		
		//The Find window: a small, movable, fixed-size tool window titled "Find" (like Excel's), kept on
		//top of the main window. Typing here never reaches the grid's typing-to-edit. Escape or the
		//window's own close button closes it: the find-match color goes and the grid gets the focus back.
		//It keeps the id dataFindBar so the shortcuts and the status bar reach it as before.
		Window
		{
			id:				dataFindBar
			objectName:		"dataFindWindow"
			title:			qsTr("Find")
			visible:		false
			color:			jaspTheme.uiBackground
			flags:			Qt.Tool | Qt.CustomizeWindowHint | Qt.WindowTitleHint | Qt.WindowCloseButtonHint | Qt.MSWindowsFixedSizeDialogHint
			
			//No resizing by the user: the size always follows the content (also when the replace row opens).
			//All six come from the content itself, not from each other, so they can never disagree.
			readonly property int contentWidth:		dataFindContent.implicitWidth
			readonly property int contentHeight:	dataFindContent.implicitHeight
			
			width:			contentWidth
			height:			contentHeight
			minimumWidth:	contentWidth
			maximumWidth:	contentWidth
			minimumHeight:	contentHeight
			maximumHeight:	contentHeight
			
			property bool showReplace:	false
			property bool positioned:	false	//placed once next to the data view, afterwards it stays where the user moved it
			
			function openFind()
			{
				if(!positioned)
				{
					var topLeft	= __myRoot.mapToGlobal(__myRoot.width - width - jaspTheme.generalAnchorMargin, dataStatusBar.height + jaspTheme.generalAnchorMargin)
					x			= topLeft.x
					y			= topLeft.y
					positioned	= true
				}
				
				show()
				raise()
				requestActivate()
				dataFindInput.forceActiveFocus()
				dataFindInput.deselect()								//the previous search text is not selected,
				dataFindInput.cursorPosition = dataFindInput.length		//the cursor waits at its end
				updateMatchCount() //a text that was already there gets its counter back
			}
			
			function closeFind()
			{
				hide()
			}
			
			//Both closeFind() and the window's own close button end up here
			onVisibleChanged:
			{
				if(visible)
					return
				
				dataTableView.view.clearFindMatch()
				
				if(__myRoot.Window.window)
					__myRoot.Window.window.requestActivate()
				
				dataTableView.view.forceActiveFocus()
			}
			
			//Debounced on typing: remember the search (for F3/Shift+F3 in the grid) and jump to the
			//first match from the current cell. The counter refreshes through findStateChanged.
			function applySearch()
			{
				dataTableView.view.rememberSearch(dataFindInput.text, dataFindCase.checked)
				
				if(dataFindInput.text !== "")
					dataTableView.view.findNext(dataFindInput.text, dataFindCase.checked)
				else
					updateMatchCount()
			}
			
			function updateMatchCount()
			{
				if(!visible)
					return
				
				var info = dataTableView.view.matchInfo(dataFindInput.text, dataFindCase.checked)
				
				if(dataFindInput.text === "")	matchCountText.text = ""
				else if(info.total === 0)		matchCountText.text = qsTr("Not found")
				else if(info.total < 0)			matchCountText.text = qsTr("Too many to count")
				else if(info.current > 0)		matchCountText.text = qsTr("%1 of %2").arg(info.current).arg(info.total)
				else							matchCountText.text = qsTr("%1 matches").arg(info.total)
				
				matchCountText.notFound = info.total === 0
			}
			
			//F3/Shift+F3 while this window has the focus. Only enabled while it is active, and the main
			//window's pair only while it is not: Qt can count a shortcut of this (transient) window while
			//the main window has the focus, and two enabled shortcuts on one key run neither. (Ctrl+F needs
			//no copy here: the main window's opens/focuses this window through openFind() anyway.)
			Shortcut { sequence: "F3";			enabled: dataFindBar.active;	onActivated: if(dataFindInput.text !== "") dataTableView.view.findNext(dataFindInput.text, dataFindCase.checked)	}
			Shortcut { sequence: "Shift+F3";	enabled: dataFindBar.active;	onActivated: if(dataFindInput.text !== "") dataTableView.view.findPrev(dataFindInput.text, dataFindCase.checked)	}
			
			Timer
			{
				id:				dataFindDebounce
				interval:		300
				onTriggered:	dataFindBar.applySearch()
			}
			
			Connections
			{
				target: dataTableView.view
				
				function onFindStateChanged() { dataFindBar.updateMatchCount() }
			}
			
			Item
			{
				id:				dataFindContent
				anchors.fill:	parent
				focus:			true
				implicitWidth:	dataFindRows.implicitWidth	+ 2 * jaspTheme.generalAnchorMargin
				implicitHeight:	dataFindRows.implicitHeight	+ 2 * jaspTheme.generalAnchorMargin
				
				Keys.onEscapePressed: (event) => { dataFindBar.closeFind(); event.accepted = true }
				
				ColumnLayout
				{
					id:					dataFindRows
					anchors.centerIn:	parent
					spacing:			jaspTheme.generalAnchorMargin
					
					RowLayout
					{
						spacing:	jaspTheme.itemPadding
						
						TextField
						{
							id:					dataFindInput
							placeholderText:	qsTr("Find")
							font:				jaspTheme.font
							color:				jaspTheme.textEnabled
							padding:			0
							
							background: Rectangle
							{
								color:				jaspTheme.controlBackgroundColor
								border.color:		jaspTheme.buttonBorderColor
								border.width:		1
								radius:				jaspTheme.borderRadius
								implicitWidth:		180 * jaspTheme.uiScale
								implicitHeight:		24 * jaspTheme.uiScale
							}
							
							onTextChanged:
							{
								replaceReportText.text = ""
								dataFindDebounce.restart()
							}
							
							//Enter searches immediately (no debounce) and remembers the text, so the grid's F3
							//picks up exactly what was just searched.
							Keys.onReturnPressed:	(event) => { if(text !== "") { dataTableView.view.rememberSearch(text, dataFindCase.checked); dataTableView.view.findNext(text, dataFindCase.checked); } event.accepted = true }
							Keys.onEnterPressed:	(event) => { if(text !== "") { dataTableView.view.rememberSearch(text, dataFindCase.checked); dataTableView.view.findNext(text, dataFindCase.checked); } event.accepted = true }
						}
						
						Text
						{
							id:					matchCountText
							property bool notFound: false
							
							text:		""
							font:		jaspTheme.font
							color:		notFound ? jaspTheme.red : jaspTheme.textEnabled
							visible:	text !== ""
						}
						
						JaspControls.RectangularButton
						{
							iconSource:	jaspTheme.currentIconPath() + "arrow-up.png"
							toolTip:	qsTr("Find previous (Shift+F3)")
							onClicked:	dataTableView.view.findPrev(dataFindInput.text, dataFindCase.checked)
						}
						
						JaspControls.RectangularButton
						{
							iconSource:	jaspTheme.currentIconPath() + "arrow-down.png"
							toolTip:	qsTr("Find next (F3)")
							onClicked:	dataTableView.view.findNext(dataFindInput.text, dataFindCase.checked)
						}
						
						JaspControls.CheckBox
						{
							id:					dataFindCase
							text:				qsTr("Match case")
							
							onCheckedChanged:
							{
								replaceReportText.text = ""
								dataFindDebounce.restart()
							}
						}
						
						JaspControls.RectangularButton
						{
							iconSource:	jaspTheme.currentIconPath() + (dataFindBar.showReplace ? "expander-arrow-up.png" : "expander-arrow-down.png")
							toolTip:	dataFindBar.showReplace ? qsTr("Hide replace") : qsTr("Show replace")
							onClicked:	dataFindBar.showReplace = !dataFindBar.showReplace
						}

					}
					
					RowLayout
					{
						visible:	dataFindBar.showReplace
						spacing:	jaspTheme.itemPadding
						
						TextField
						{
							id:					dataReplaceInput
							placeholderText:	qsTr("Replace with")
							font:				jaspTheme.font
							color:				jaspTheme.textEnabled
							padding:			0
							
							background: Rectangle
							{
								color:				jaspTheme.controlBackgroundColor
								border.color:		jaspTheme.buttonBorderColor
								border.width:		1
								radius:				jaspTheme.borderRadius
								implicitWidth:		180 * jaspTheme.uiScale
								implicitHeight:		24 * jaspTheme.uiScale
							}
							
							Keys.onReturnPressed:	(event) => { dataTableView.view.replaceCurrent(dataFindInput.text, text, dataFindCase.checked); event.accepted = true }
							Keys.onEnterPressed:	(event) => { dataTableView.view.replaceCurrent(dataFindInput.text, text, dataFindCase.checked); event.accepted = true }
						}
						
						JaspControls.RectangularButton
						{
							text:		qsTr("Replace")
							toolTip:	qsTr("Replace in the current cell and find the next match")
							onClicked:	dataTableView.view.replaceCurrent(dataFindInput.text, dataReplaceInput.text, dataFindCase.checked)
						}
						
						JaspControls.RectangularButton
						{
							text:		qsTr("Replace All")
							toolTip:	qsTr("Replace every match in the shown data as one undoable step")
							onClicked:
							{
								var replaced = dataTableView.view.replaceAll(dataFindInput.text, dataReplaceInput.text, dataFindCase.checked)
								replaceReportText.text = replaced > 0 ? qsTr("Replaced %1").arg(replaced) : qsTr("Nothing replaced")
							}
						}
						
						Text
						{
							id:			replaceReportText
							text:		""
							font:		jaspTheme.font
							color:		jaspTheme.textEnabled
							visible:	text !== ""
						}
					}
				}
			}
		}
		
		Rectangle
		{
			id:				dataSelectionBar			
			color:			jaspTheme.uiBackground
			border.color:	jaspTheme.grayLighter
			border.width:	1
			
			anchors.left:	parent.left
			anchors.right:	parent.right
			anchors.bottom:	parent.bottom
			
			height:			dataTabButtons.height + jaspTheme.generalAnchorMargin * 2
			//z:				-1
			
			Rectangle
			{
				anchors
				{
					top:			parent.top
					left:			parent.left
					right:			parent.right
					bottom:			dataTabButtonsFlickable.top
					topMargin:		border.width * -1
					bottomMargin:	-1
				}
				
				//z:				1
				
				color:			jaspTheme.white
				border.color:	jaspTheme.uiBorder
				border.width:	1
				
			}
			
		
			Flickable
			{
				id:					dataTabButtonsFlickable
				clip:				true
				contentWidth:		dataTabButtons.width
				contentHeight:		dataTabButtons.height
					
	
				anchors
				{
					top:		parent.top
					left:		parent.left
					right:		parent.right
					bottom:		parent.bottom
					topMargin:	jaspTheme.generalAnchorMargin
				}
				
				RowLayout
				{
					id:		dataTabButtons
					
					Repeater
					{
						model:			dataSetPackage.workspace
						
						DataSetTabButton
						{
							required property string	name
							required property string	title
							required property string	description
							required property bool		columnIsComputed
							
							dataSetName:		name
							description:		description
							text:				title
							isComputed:			columnIsComputed
							//buttonActive:		dataSetPackage.workspace.shownDataSet && dataSetPackage.workspace.shownDataSet.name === name
							//showTextField:		buttonActive
							onClicked:			dataSetPackage.workspace.setShownDataSet(name)
						}
					
					}
					
					JaspControls.MenuButton
					{
						id:						addDataSetButtonEasy
						iconSource:				jaspTheme.iconPath + "/round_addition.png"
						onClicked:				mainWindow.addNewDataSet()
						radius:					height
					}
				}
			}
		}
		
		ComputeDataSetPanel
		{
			id:						computeDataSetPanel
			anchors.left:			parent.left
			anchors.right:			parent.right
			anchors.bottom:			dataSelectionBar.top
			visible:				dataSetPackage.workspace.shownDataSet && dataSetPackage.workspace.shownDataSet.codeType === computedColumnTypeRCode
		}
	}
}
