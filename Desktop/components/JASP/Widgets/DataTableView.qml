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
	property real calculatedMinimumHeight:	200 * jaspTheme.uiScale

	//Find bar: opened with Ctrl+F, searched through the view's find machinery so it walks exactly
	//the shown cells the user sees. F3/Shift+F3 repeat the last search; while the grid itself has
	//focus those keys are handled by DataSetViewBase (its ShortcutOverride suppresses these).
	//Ctrl+F itself lives in MainPage.qml: the results page wants the same key for "Search in results",
	//and two enabled shortcuts on one key cancel each other out, so that single shortcut decides which
	//one opens and calls openFind() (through DataPanel.openDataFind) for the data.
	function openFind() { dataFindBar.openFind() }
	
	//Fired when the focus is anywhere outside the grid (there the grid's own key handling owns F3).
	//The search itself goes through the find content's one funnel, which remembers the text first
	//so the grid's own F3 (which reads the remembered search) is never behind the field. NB: the
	//ids of the find controls live in DataTableViewFind.qml and are NOT visible from here - going
	//through dataFindContent is also what keeps these handlers resolving at all.
	Shortcut
	{
		sequence:		"F3"
		enabled:		findShortcutsEnabled
		onActivated:	dataFindContent.searchNow(true)
	}

	Shortcut
	{
		sequence:		"Shift+F3"
		enabled:		findShortcutsEnabled
		onActivated:	dataFindContent.searchNow(false)
	}

	//The data side owns F3/Shift+F3 only while the focus is somewhere inside the data panel (the
	//grid handles it itself when IT has the focus; the find bar and the variables/filter windows
	//are the "outside the grid" cases these Shortcuts exist for). On the results page the focus is
	//outside, and there the results search owns the key - mirroring MainPage.qml's single Ctrl+F
	//decision that keeps two shortcuts on one key from cancelling each other out. DataPanel binds
	//this, since the panel is the scope that can see both sides.
	property bool findShortcutsEnabled: true
	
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

			//The toast is purely visual, so carry its text to screen readers as an alert
			Accessible.role:	Accessible.AlertMessage
			Accessible.name:	changeModeNotifierText.text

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
			anchors.bottom:			dataFindBar.visible ? dataFindBar.top : parent.bottom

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
					{ text: qsTr("Clear cells"),	shortcut: qsTr("Del"),														func: function() { dataTableView.view.cellsClear(point); },		icon: "menu-cells-clear",	enabled: !isVirtual				},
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
							{ text: qsTr("Sort ascending"),		func: function() { dataSetModel.sortColumn(columnIndex, true) },		iconSource: state === 1 ? check : ""	},
							{ text: qsTr("Sort descending"),	func: function() { dataSetModel.sortColumn(columnIndex, false) },		iconSource: state === 2 ? check : ""	},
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
				id:					statusBarFlickable
				
				
				contentWidth:		rowLayoutStatusBar.width
				contentHeight:		rowLayoutStatusBar.height
	
				anchors.fill:		parent
				anchors.margins:	jaspTheme.generalAnchorMargin
				
				
				RowLayout
				{
					id:				rowLayoutStatusBar
					//The layout would otherwise shrink to its implicit width: make it at least
					//as wide as the status bar so the spacer below can push the selection stats
					//to the right edge (same pattern as tabsRow in DataPanel.qml).
					width:			Math.max(implicitWidth, statusBarFlickable.width)
					height:			24 * jaspTheme.uiScale
					
					Repeater
					{
						model: dataSetModel.currentTypeIcons
						
						JaspControls.RoundedButton
						{
							activeFocusOnTab:	true
							//Icon-only toggles for which column types are shown: the tooltip is
							//also what screen readers announce (the base button's Accessible.name
							//falls back to it when text is empty). The names must stay in the
							//same order as the types in DataSetTableModel::_colTypesShown.
							toolTip:			qsTr("Show or hide %1 columns").arg(["Scale", "Ordinal", "Nominal", "Date", "Date/Time", "Currency"][index])
							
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
						placeholderText:		qsTr("Show columns")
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
					//in the current column, any other text to the column by name/title. While a column query
					//is typed a suggestion list opens under the field (dataSetModel.columnNames()), the matched
					//characters highlighted; Enter or a click jumps to the picked column and Escape closes it.
					//Unknown input briefly marks the field and reverts it.
					TextField
					{
						id:						goToInput
						placeholderText:		"🔍 " + qsTr("Go to...")
						font:					jaspTheme.font
						color:					jaspTheme.textEnabled
						height:					rowLayoutStatusBar.height
						width:					150 * jaspTheme.uiScale
						padding:				0
						
						hoverEnabled:				true
						ToolTip.visible:			hovered
						ToolTip.text:				qsTr("Type a row number or a column name and press Enter to go there (%1)").arg(MACOS ? qsTr("Cmd+G") : qsTr("Ctrl+G"))
						
						property bool notFound:	false
						property var  matches:	[]		//the current column suggestions, with the matched character indices
						property int  matchIndex: -1	//the suggestion Enter accepts / the keyboard highlight

						//A bare integer (or #N) is a row jump, anything else may name a column - the same split goTo() makes. Only column queries get a suggestion list.
						function refreshColumnMatches()
						{
							var query = text.trim()

							if(query === "" || /^#?\d+$/.test(query))
							{
								matches		= []
								matchIndex	= -1
								goToPopup.close()
								return
							}

							//The one shared matcher (Common/fuzzysearch.h), exposed to QML as qmlUtils.fuzzyMatches.
							matches		= qmlUtils.fuzzyMatches(dataSetModel.columnNames(), query, 50)
							matchIndex	= matches.length > 0 ? 0 : -1

							if(matches.length > 0)
							{
								if(activeFocus)
								{
									if(!goToPopup.visible)
										goToPopup.open()
									goToMatchList.positionViewAtIndex(0, ListView.Beginning)
								}
								else
									goToPopup.close()
							}
							else
								goToPopup.close()
						}

						//Up/Down move the keyboard highlight through the suggestions, wrapping at the ends.
						function moveSelection(delta)
						{
							if(matches.length === 0)
								return

							matchIndex = (matchIndex + delta + matches.length) % matches.length
							goToMatchList.positionViewAtIndex(matchIndex, ListView.Contain)
						}

						//Jump to a suggestion: move to the column (one cell selected) and highlight its header.
						function acceptSuggestion(index)
						{
							if(index < 0 || index >= matches.length)
								return false

							var chosen = matches[index]

							matches = []
							goToPopup.close()
							text		= ""

							dataTableView.view.setCurrentCell(Math.max(dataTableView.view.currentRow, 0), chosen.index, false)
							dataTableView.gotoColumn = chosen.index
							notFound = false
							dataTableView.view.forceActiveFocus()

							return true
						}

						//A single StyledText line with the matched characters bold. Everything else is
						//escaped, because column names are user data and StyledText parses HTML.
						function styledColumnName(name, positions)
						{
							var bold = ""
							var last		= 0

							for(var i = 0; i < positions.length; i++)
							{
								var position = positions[i]

								if(position < last || position >= name.length)
									continue

								if(position > last)
									bold += Qt.escapeHtml(name.substring(last, position))

								bold += "<b>" + Qt.escapeHtml(name.charAt(position)) + "</b>"
								last = position + 1
							}

							return bold + Qt.escapeHtml(name.substring(last))
						}

						background:				Rectangle
						{
							color:				jaspTheme.controlBackgroundColor
							border.color:		goToInput.notFound ? jaspTheme.red : jaspTheme.buttonBorderColor
							border.width:		1
							radius:				jaspTheme.borderRadius
							implicitWidth:		100 * jaspTheme.uiScale
							implicitHeight:		rowLayoutStatusBar.height
						}
						
						//Arrow keys move the highlight, Enter accepts it, Escape just closes the list.
						Keys.onDownPressed:		(event) => { if(goToPopup.visible) { moveSelection( 1); event.accepted = true } }
						Keys.onUpPressed:		(event) => { if(goToPopup.visible) { moveSelection(-1); event.accepted = true } }
						Keys.onReturnPressed:	(event) => { if(goToPopup.visible && acceptSuggestion(matchIndex)) event.accepted = true }
						Keys.onEnterPressed:	(event) => { if(goToPopup.visible && acceptSuggestion(matchIndex)) event.accepted = true }
						Keys.onEscapePressed:	(event) => { if(goToPopup.visible) { goToPopup.close(); event.accepted = true } }

						onTextChanged: { notFound = false; refreshColumnMatches() }
						onActiveFocusChanged: if(!activeFocus) goToPopup.close()

						Connections
						{
							target: dataSetModel
							function onModelReset()        { dataTableView.gotoColumn = -1; goToInput.refreshColumnMatches() }
							function onLayoutChanged()     { dataTableView.gotoColumn = -1; goToInput.refreshColumnMatches() }
							function onColumnsInserted()   { dataTableView.gotoColumn = -1; goToInput.refreshColumnMatches() }
							function onColumnsRemoved()    { dataTableView.gotoColumn = -1; goToInput.refreshColumnMatches() }
							function onHeaderDataChanged() { goToInput.refreshColumnMatches() }
						}

						//Navigate away from the Go-to column (arrow keys) and its header highlight goes too.
						Connections
						{
							target: dataTableView.view
							function onCurrentCellChanged()
							{
								if(dataTableView.gotoColumn >= 0 && dataTableView.view.currentCol !== dataTableView.gotoColumn)
									dataTableView.gotoColumn = -1
							}
						}

						onAccepted:
						{
							if(goToPopup.visible && acceptSuggestion(matchIndex))
								return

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

						//The suggestion list under the Go-to input: a non-modal popup so the field keeps
						//the keyboard (focus: false); Enter and Escape are handled by the field above.
						Popup
						{
							id:					goToPopup
							parent:				goToInput
							y:					goToInput.height + 2
							width:				Math.max(goToInput.width, 220 * jaspTheme.uiScale)
							height:				Math.min(Math.max(goToInput.matches.length, 1), 10) * 22 * jaspTheme.uiScale + 2
							padding:			0
							focus:				false
							modal:				false
							closePolicy:		Popup.CloseOnPressOutside

							background: Rectangle
							{
								color:			jaspTheme.controlBackgroundColor
								border.color:	jaspTheme.buttonBorderColor
								border.width:	1
								radius:			jaspTheme.borderRadius
							}

							contentItem: ListView
							{
								id:						goToMatchList
								clip:					true
								model:					goToInput.matches

								delegate: Rectangle
								{
									width:				goToMatchList.width
									height:				22 * jaspTheme.uiScale
									color:				index === goToInput.matchIndex ? jaspTheme.itemSelectedColor : (goToMatchMouse.containsMouse ? jaspTheme.itemHoverColor : "transparent")

									Text
									{
										id:					goToMatchText
										anchors.fill:			parent
										anchors.margins:		4 * jaspTheme.uiScale
										verticalAlignment:		Text.AlignVCenter
										text:					goToInput.styledColumnName(modelData.text, modelData.positions)
										textFormat:				Text.StyledText
										elide:					Text.ElideRight
										font:					jaspTheme.font
										color:					index === goToInput.matchIndex ? jaspTheme.white : jaspTheme.textEnabled
									}

									MouseArea
									{
										id:					goToMatchMouse
										hoverEnabled:		true
										anchors.fill:		parent
										onClicked:			goToInput.acceptSuggestion(index)

										ToolTip.visible:	containsMouse && goToMatchText.truncated
										ToolTip.text:		modelData.text
									}
								}
							}
						}
					}
					
					//Spacer that pushes the selection stats to the right edge of the status bar
					Item
					{
						Layout.fillWidth:	true
					}
					
					Text
					{
						id:						selectionStatsText
						text:					dataTableView.view.selectionStats
						visible:				text !== ""
						font:					jaspTheme.font
						color:					jaspTheme.textEnabled

						MouseArea
						{
							anchors.fill:		parent
							acceptedButtons:	Qt.NoButton
							hoverEnabled:		true

							//Only when the stats do not fit the status bar row: no tooltip for the common case.
							ToolTip.visible:		containsMouse
												&& selectionStatsText.mapToItem(dataStatusBar, 0, 0).x + selectionStatsText.width
												   > dataStatusBar.width - jaspTheme.generalAnchorMargin
							ToolTip.text:		selectionStatsText.text
						}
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
		
		//The Find bar: a strip directly under the grid, hidden until Ctrl+F (or the find shortcut)
		//opens it; the grid gets shorter while it is shown. Typing here never reaches the grid's
		//typing-to-edit. Escape or its close button hides it again: the find-match color goes and the
		//grid gets the focus back.
		Rectangle
		{
			id:				dataFindBar
			objectName:		"dataFindBar"
			visible:		false
			color:			jaspTheme.grayMuchLighter	//like the status bar above the grid
			border.color:	jaspTheme.grayLighter
			border.width:	1
			height:			dataFindContent.implicitHeight
			
			anchors
			{
				left:		parent.left
				right:		parent.right
				bottom:		parent.bottom
			}
			
			property bool showReplace:	false
			
			//Replacing writes cells, and cells are only editable in the data (editing) mode
			onShowReplaceChanged: if(showReplace && !ribbonModel.dataMode) ribbonModel.dataMode = true
			
			//The find logic lives in DataTableViewFind.qml: this bar only hosts it and owns what
			//the rest of the window (and the tests) see - visibility, showReplace and the two entry points.
			function openFind()	{ dataFindContent.openFind() }	//Ctrl+F (MainPage) and DataPanel.openDataFind come in here
			function closeFind()	{ dataFindContent.closeFind() }	//the close button and Escape call this inside the content
			
			DataTableViewFind
			{
				id:				dataFindContent
				anchors.fill:	parent
				dataFindBar:	dataFindBar
				dataTableView:	dataTableView
			}
		}
		
	}
}