import QtQuick.Controls
import QtQuick.Layouts
import QtQuick
import JASP.Controls	as JaspControls


Rectangle
{
	id:				rootDataset

	Accessible.role:	Accessible.Pane
	Accessible.name:	qsTr("Data Panel")

	function focusDataTableView()
	{
		dataTableView.focusAndEdit();
	}

	function openDataFind()
	{
		dataTableView.openFind();
	}

	//The "new dataset" menu: import (exactly the Ctrl/Cmd+O route), an empty dataset, or one of
	//the computed dataset types. The labels deliberately match Workspace::dataSetTypeOptions().
	//Built as the parallel arrays CustomMenu.show expects - the same pattern DataTableView's
	//showMenu uses - with the separators' empty functions and icons.
	function showNewDataSetMenu()
	{
		var newDataSetMenuEntries =
		[
			{ text: qsTr("Import dataset…"),	func: function() { mainWindow.openKeyPressed()																		} },
			{ text: "---"																																							},
			{ text: qsTr("Empty dataset"),		func: function() { mainWindow.addNewDataSet()																		} },
			{ text: qsTr("R code"),				func: function() { mainWindow.addNewComputedDataSet(computedDataSetTypeRCode)										} },
			{ text: qsTr("Constructor"),		func: function() { mainWindow.addNewComputedDataSet(computedDataSetTypeConstructorCode)								} },
			{ text: qsTr("Long to wide"),		func: function() { mainWindow.addNewComputedDataSet(computedDataSetTypeLongToWide)									} },
			{ text: qsTr("Wide to long"),		func: function() { mainWindow.addNewComputedDataSet(computedDataSetTypeWideToLong)									} },
			{ text: qsTr("Merge datasets"),		func: function() { mainWindow.addNewComputedDataSet(computedDataSetTypeMerge)										} }
		]

		var menuText		= []
		var menuFunctions	= []
		var menuIcons		= []
		var menuShortcuts	= []
		var menuEnabled		= []

		for (var i = 0; i < newDataSetMenuEntries.length; i++)
		{
			menuText		.push(newDataSetMenuEntries[i]["text"])
			menuFunctions	.push(newDataSetMenuEntries[i].hasOwnProperty("func") ? newDataSetMenuEntries[i]["func"] : function() {})
			menuIcons		.push("")
			menuShortcuts	.push("")
			menuEnabled		.push(true)
		}

		customMenu.show(addDataSetButtonTop,
		{
			"hasIcons":		true,
			"menuTitle":	qsTr("New dataset"),
			"model":		menuText,
			"icons":		menuIcons,
			"shortcut":		menuShortcuts,
			"enabled":		menuEnabled,
			"functionCall": function (index)
			{
				menuFunctions[index]();
				customMenu.hideMenus()
			}
		}, 0, 0);
	}

	color:			jaspTheme.uiBackground

	property int leftHandSpace: 0 //Used to allow splithandler to move out of the screen on the left a bit.

	// FilterWindow, VariablesWindow and DataSetWindow are mutually exclusive: opening one
	// closes the others through their usual close route. The confirm dialogs are modal
	// (blocking), so the outcome is known as soon as requestClose() returns: if closing one
	// was cancelled we also abort the open of the window we just triggered, so they are never
	// both visible. DataSetWindow closes plainly (it is apply-driven, nothing to save), so
	// opening Filter/Variables only closes it - it can never cancel them.
	Connections
	{
		target: filterModel
		function onFilterVisibleChanged()
		{
			if(!filterModel.filterVisible)
				return
			mainWindow.dataSetWindowVisible = false	// plain close, cannot be cancelled
			if(columnModel.visible && variablesWindow && !variablesWindow.requestClose())
				filterModel.filterVisible = false	// the user cancelled, so abort opening the FilterWindow
		}
	}

	Connections
	{
		target: columnModel
		function onVisibleChanged()
		{
			if(!columnModel.visible)
				return
			mainWindow.dataSetWindowVisible = false	// plain close, cannot be cancelled
			if(filterModel.filterVisible && filterLoader.item)
			{
				filterLoader.item.requestClose()
				if(filterModel.filterVisible)			// still open => the user cancelled
					columnModel.visible = false			// so abort opening the VariablesWindow
			}
		}
	}

	Connections
	{
		target: mainWindow
		function onDataSetWindowVisibleChanged()
		{
			if(!mainWindow.dataSetWindowVisible)
				return
			// DataSetWindow itself closes plainly; only a cancelled close of one of the
			// other two can abort opening it.
			if(columnModel.visible && variablesWindow && !variablesWindow.requestClose())
			{
				mainWindow.dataSetWindowVisible = false	// the user cancelled, so abort opening the DataSetWindow
				return
			}
			
			if(filterModel.filterVisible && filterLoader.item)
			{
				filterLoader.item.requestClose()
				if(filterModel.filterVisible)			// still open => the user cancelled
					mainWindow.dataSetWindowVisible = false
			}
		}
	}

	//The always-visible tab bar: every dataset appears as a group tab (it opens/closes the
	//DataSetWindow and switches the shown dataset) that CONTAINS its filters as chips (they
	//open/close the FilterWindow). The windows themselves show underneath, in the SplitView.
	Rectangle
	{
		id:					tabsBackground
		anchors
		{
			top:			parent.top
			left:			parent.left
			right:			parent.right
			leftMargin:		rootDataset.leftHandSpace
		}
		color:				jaspTheme.uiBackground
		border.width:		1
		border.color:		jaspTheme.buttonBorderColor
		height:				tabsFlickable.height + jaspTheme.generalAnchorMargin + 1 //+1 for line on the bottom
		z:					1
		clip:				true

		Flickable
		{
			id:				tabsFlickable
			anchors
			{
				top:			tabsBackground.top
				left:			tabsBackground.left
				right:			tabsBackground.right
				margins:		jaspTheme.generalAnchorMargin
			}
			implicitHeight:	tabsRow.height
			height:			tabsRow.height
			contentHeight:	tabsRow.height
			contentWidth:	tabsRow.width

			RowLayout
			{
				id:		tabsRow
				z:		2
				width:	Math.max(implicitWidth, tabsFlickable.width)

				Repeater
				{
					model:	filterModel.dataSetTabList

					DataSetTabButton
					{
						property string entryDataSetName:	modelData["dataSetName"]

						dataSetName:			entryDataSetName
						dataSetTitle:			modelData["dataSetTitle"]
						dataSetId:				modelData["dataSetId"]
						isShown:				modelData["isShown"]
						isComputing:			modelData["isComputing"]
						filters:				modelData["filters"]
						currentFilterId:		filterModel.currentFilterId
						filterVisible:			filterModel.filterVisible
						dataSetWindowVisible:	mainWindow.dataSetWindowVisible

						onDataSetClicked:
						{
							//The dataset tab opens/closes the DataSetWindow; an inactive dataset's
							//tab also switches to it first. While the FilterWindow is open the shown
							//dataset's tab counts as inactive (the old header's active state was
							//false then): the filter window closes, the switch itself is a no-op,
							//and the DataSetWindow force-opens if the variables window is up.
							if(isShown && !filterModel.filterVisible)
								mainWindow.dataSetWindowVisible = !mainWindow.dataSetWindowVisible
							else
							{
								filterModel.filterVisible		= false
								if(!isShown)
									dataSetPackage.workspace.setShownDataSet(entryDataSetName)
								
								if(columnModel.visible)
									mainWindow.dataSetWindowVisible = true
							}
						}

						onFilterClicked: (filterValue, wasActive) =>
						{
							//A filter tab switches to that filter and opens the window; the
							//active tab closes it again. Unapplied constructor edits get the
							//usual save/discard/cancel route (which can cancel the switch).
							var switchOrClose = function()
							{
								if(wasActive)
									filterModel.filterVisible = !filterModel.filterVisible
								else
								{
									mainWindow.dataSetWindowVisible	= false;
									filterModel.currentFilterId		= filterValue
									filterModel.filterVisible		= true
								}
							}

							if(filterLoader.item)
								filterLoader.item.askIfChanged(switchOrClose)
							else
								switchOrClose()
						}

						onAddFilterClicked:			filterModel.addFilter(dataSetId)

						onDeleteClicked:
						{
							if (messages.showYesNoQML(
								qsTr("Delete dataset"),
								qsTr("Are you sure you want to delete the dataset '%1'? This cannot be undone.").arg(entryDataSetName),
								qsTr("Delete"),
								qsTr("Cancel")))
							{
								//Deleting a non-shown dataset switches to it first, because only
								//the shown one can be deleted.
								if(!isShown)
									dataSetPackage.workspace.setShownDataSet(entryDataSetName)

								dataSetPackage.workspace.deleteShownDataSet()
							}
						}

						onRenameCommitted: (newName) =>
						{
							var obj = dataSetPackage.workspace.dataSetByNameQ(entryDataSetName)
							if(obj)
								obj.title = newName
						}
					}
				}

				Item
				{
					Layout.fillWidth: true
				}

				//all the way on the right: opens the "new dataset" menu, next to it there is
				//always a filter "+" as well, and two adjacent "+"-buttons read as one
				JaspControls.MenuButton
				{
					id:					addDataSetButtonTop
					Layout.alignment:	Qt.AlignVCenter
					iconSource:			jaspTheme.iconPath + "/round_dataset_menu.svg"
					onClicked:			showNewDataSetMenu()
					radius:				height
					toolTip:			qsTr("New dataset")
				}
			}
		}
	}

    SplitView
    {
		id:					splitViewData
		anchors
		{
			top:			tabsBackground.bottom
			left:			parent.left
			right:			parent.right
			bottom:			parent.bottom
			leftMargin:		rootDataset.leftHandSpace
		}
		orientation:		Qt.Vertical
		
		Loader
		{
			id:							filterLoader
			SplitView.minimumHeight:	preferencesModel.uiScale * 200
			SplitView.preferredHeight:	Screen.desktopAvailableHeight / 3
			SplitView.maximumHeight:	splitViewData.height
			
			sourceComponent:			filterComponent
			active:						filterModel.filterVisible
			visible:					filterModel.filterVisible
		}
		
		Component
		{
			id:	filterComponent
			
			FilterWindow
			{
				id:							filterWindow
				objectName:					"filterWindow"
	
			}
		}

		Loader
		{
			id:							dataSetLoader
			//No declarative preferredHeight: the DataSetWindow sizes itself to its content
			//(implicitHeight, which SplitView uses while preferredHeight is unset) and pins the
			//pane's height itself on open and on type switches (DataSetWindow::resizeToContent).
			//A manual drag writes an explicit preferredHeight, which the window respects until
			//the next re-fit. The minimum lets the user shrink the pane all the way down to the
			//window's header strip.
			SplitView.minimumHeight:	dataSetLoader.item ? dataSetLoader.item.collapsedHeight : preferencesModel.uiScale * 100
			SplitView.maximumHeight:	splitViewData.height
			
			sourceComponent:			dataSetComponent
			active:						mainWindow.dataSetWindowVisible
			visible:					mainWindow.dataSetWindowVisible
		}
		
		Component
		{
			id:	dataSetComponent
			
			DataSetWindow
			{
				id:							dataSetWindow
				objectName:					"dataSetWindow"
			}
		}

		VariablesWindow
		{
			id:							variablesWindow
			SplitView.minimumHeight:	calculatedMinimumHeight
			SplitView.preferredHeight:	calculatedPreferredHeight
			SplitView.maximumHeight:	splitViewData.height
		}

		DataTableView
		{
			id:							dataTableView
			objectName:					"dataSetTableView"
			SplitView.fillHeight:		true
			onDoubleClicked:			ribbonModel.showData()
			isMainDataViewer:			true
			SplitView.minimumHeight:	calculatedMinimumHeight

			//The data side owns F3/Shift+F3 while the focus is inside this panel; on the results
			//page (focus outside) the results search owns the key - the same split MainPage.qml's
			//Ctrl+F decision makes. The panel is the scope that can see both sides, hence the gate
			//lives here and not in DataTableView.
			findShortcutsEnabled:
			{
				for(var it = dataTableView.Window.activeFocusItem; it; it = it.parentItem)
					if(it === rootDataset)
						return true;
				return false;
			}
        }

		handle: Rectangle
		{
			implicitHeight:	jaspTheme.splitHandleWidth * 0.8;
			color:			SplitHandle.hovered || SplitHandle.pressed ? jaspTheme.grayLighter : jaspTheme.uiBackground

			Item
			{
				id:							threeDots
				width:						height * 4
				height:						jaspTheme.splitHandleWidth * 0.3
				anchors.centerIn:			parent
				property color	kleur:		jaspTheme.grayDarker

				Rectangle
				{
					color:		threeDots.kleur
					width:		height
					radius:		width

					anchors
					{
						top:	parent.top
						left:	parent.left
						bottom:	parent.bottom
					}
				}

				Rectangle
				{
					color:		threeDots.kleur
					width:		height
					radius:		width
					anchors
					{
						top:				parent.top
						bottom:				parent.bottom
						horizontalCenter:	parent.horizontalCenter
					}
				}

				Rectangle
				{
					color:		threeDots.kleur
					width:		height
					radius:		width

					anchors
					{
						top:	parent.top
						right:	parent.right
						bottom:	parent.bottom
					}
				}
			}
		}
	}
}
