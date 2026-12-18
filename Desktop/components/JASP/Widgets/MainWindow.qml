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
import QtQuick.Window
import JASP
import QtQuick.Controls

Window
{
    id:					mainWindowRoot
    
    
    title:				mainWindow.windowTitle
	visible:			!mainWindow.startedForBatch
	width:				1280
	height:				720
	flags:				Qt.Window | Qt.WindowFullscreenButtonHint
	color:				mainWindow.hadFatalError ? jaspTheme.red : jaspTheme.white
	minimumWidth:		jaspTheme.formWidth + 2 * jaspTheme.splitHandleWidth + jaspTheme.scrollbarBoxWidthBig + 3
	minimumHeight:		400 * jaspTheme.uiScale
	visibility:			mainWindow.startedForBatch ? Window.Hidden : (!preferencesModel.startMaximized ? Window.Windowed : Window.Maximized)

	//Keep unattended workers hidden on the normal platform: the minimal platform used by --hide
	//does not support the results view on all operating systems.

	onVisibleChanged:
		if(!visible)
		{
			helpModel.visible  = false;
			aboutModel.visible = false;
		}

	property real devicePixelRatio: Screen.devicePixelRatio

	readonly property string personaAvatar: preferencesModel.aiPersonaModel.activePersonaAvatar

	onDevicePixelRatioChanged: if(devicePixelRatio > 0) mainWindow.screenPPI = devicePixelRatio * 96

	onClosing: (close)=>
	{
		close.accepted = mainWindow.checkPackageModifiedBeforeClosing();

		if(close.accepted)
			mainWindow.closeWindows();
	}

	function startTutorial()
	{
		onboardingOverlay.start(preferencesModel.onboardingStep)
	}

	function installDefaultModules(names)
	{
		modulesMenu.opened = true;
		modulesMenu.installDefaultModules(names);
	}

	function toggleFullScreen()
	{
		mainWindowRoot.visibility = mainWindowRoot.visibility === Window.FullScreen ? Window.Windowed : Window.FullScreen;
	}

	function changeFocusToRibbon()
	{
		ribbon.focus = true;
 		ribbon.focusOnRibbonMenu();
	}

	function showWorkspaceMenu()
	{
		ribbonModel.showData()
		fileMenuModel.visible = false
		modulesMenu.opened	= true
	}

	//The "new dataset" menu: import (the Ctrl/Cmd+O open route), an empty dataset, or one of
	//the computed dataset types. The labels deliberately match Workspace::dataSetTypeOptions().
	//Built as the parallel arrays CustomMenu.show expects - the same pattern DataTableView's
	//showMenu uses - with the separators' empty functions and icons. Shared by the data panel's
	//tab-row button and the ribbon's "Data-New-Insert" button, anchored to whichever called it.
	function showNewDataSetMenu(anchorItem)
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

		for (let i = 0; i < newDataSetMenuEntries.length; i++)
		{
			menuText		.push(newDataSetMenuEntries[i]["text"])
			menuFunctions	.push(newDataSetMenuEntries[i].hasOwnProperty("func") ? newDataSetMenuEntries[i]["func"] : function() {})
			menuIcons		.push("")
			menuShortcuts	.push("")
			menuEnabled		.push(true)
		}

		customMenu.show(anchorItem,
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

	function changeFocusToModulesMenu()
	{
		ribbon.focusModulesMenuButton();
	}

	function changeFocusToFileMenu()
	{
		ribbon.focusFileMenuButton();
	}

	function changeFocusToDataViewer()
	{
		mainpage.changeFocusToDataViewer();
	}

	function mod (a, n)
	{
		return (a + n) % n;
	}

	//This DropArea must stay a plain sibling *before* the contents below, at the default z.
	//Qt hands a drag to the topmost DropArea that accepts it, and this one accepts anything
	//(it sets no keys), so as soon as it sits on top it swallows every drag inside the app as well
	//- the drag & drop of a variable from one VariablesList to another included. Being declared
	//first and at z 0 makes it the bottom-most one, so it only gets the drags nothing else wants.
	DropArea
	{
		id:				drop
		enabled:		true
		anchors.fill:	parent

		onDropped: (drop) =>
		{
			if (mainWindow.openURLFile(drop.text))
				drop.accepted = true
			warningRect.droppingText = false
		}

		onExited:	warningRect.droppingText = false
		onEntered:	(drag) => warningRect.droppingText = drag.hasText
	}

	Item
	{
		anchors.fill:	parent
		
		Rectangle
		{
			id:				warningRect
			z:				1
			color:			"transparent"
			opacity:		0.75
			anchors.fill:	parent

			//Both colours this rectangle can take are states, so a drop can never strand it on the wrong
			//one: the state is a binding, and dropping simply clears droppingText again.
			property bool droppingText: false

			state: droppingText ? "droppingData" : (mainWindow.hadFatalError ? "fatalError" : "")

			states: [
					State {
						name: "droppingData"
						PropertyChanges {
							warningRect {
								color: jaspTheme.blueLighter
							}
						}
					},
					State {
						name: "fatalError"
						PropertyChanges {
							warningRect {
								color: jaspTheme.red
							}
						}
					}
				]

			transitions: [
					Transition {
						ColorAnimation { properties: "color"; duration: 150; easing.type: Easing.InOutQuad }
					}
				]
		}

		Shortcut { onActivated: mainWindow.showEnginesWindow();					sequences: ["Ctrl+Alt+Shift+E"];							context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: mainWindow.saveKeyPressed();					sequences: ["Ctrl+S", "Save"];								context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: mainWindow.saveAsKeyPressed();					sequences: ["Ctrl+Shift+S"];								context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: { ribbon.showFileMenuPressed(); mainWindow.openKeyPressed();}
																				sequences: ["Ctrl+O"];										context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: mainWindow.syncKeyPressed();					sequences: [fileMenuModel.syncShortcut];											context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: mainWindow.zoomInKeyPressed();					sequences: ["Zoom In", "Ctrl+\+", "Ctrl+\="];	context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: mainWindow.zoomOutKeyPressed();					sequences: ["Zoom Out", "Ctrl+\-"];			context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: mainWindow.zoomResetKeyPressed();				sequences: ["Ctrl+0", "Zoom"];								context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: mainWindow.refreshKeyPressed();					sequences: ["Ctrl+R", "Refresh"];							context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: mainWindowRoot.close();							sequences: ["Ctrl+Q", "Close"];								context: Qt.WindowShortcut; }
		Shortcut { onActivated: fileMenuModel.close();							sequences: ["Ctrl+W"];											}
		Shortcut { onActivated: mainWindow.toggleChat();						sequences: ["Ctrl+J"];										enabled: preferencesModel.aiEnabled }
		Shortcut { onActivated: mainWindowRoot.toggleFullScreen();				sequences: ["Ctrl+M", "F11"];								context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: mainWindowRoot.changeFocusToFileMenu();			sequences: ["Home", "Menu"];				}
		Shortcut { onActivated: mainWindow.undo();								sequences: ["Ctrl+Z", "Undo"];								context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: mainWindow.redo();								sequences: ["Ctrl+Shift+Z", "Ctrl+Y", "Redo"];				context: Qt.ApplicationShortcut; }

		Shortcut { onActivated: { dynamicModules.refreshDeveloperModule(false, true);}  sequences: ["Ctrl+Shift+U"];						context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: { dynamicModules.refreshDeveloperModule(true, false);}  sequences: ["Ctrl+Shift+R"];						context: Qt.ApplicationShortcut; }
		Shortcut { onActivated: { dynamicModules.refreshDeveloperModule(true, true);}   sequences: ["Ctrl+Shift+D"];						context: Qt.ApplicationShortcut; }


		RibbonBar
		{
			id:		ribbon
			z:		6
			focus:	true

			anchors
			{
				top:	parent.top
				left:	parent.left
				right:	parent.right
			}
		}

		CustomMenu
		{
			id:			customMenu
			z:			5
			
			function hideMenus() 
			{
				customMenu.hide();
				customSubMenu.hide();
			}
		}
		CustomMenu
		{
			id:			customSubMenu
			z:			6
			isSubMenu:	true
		}

		FileMenu
		{
			id:			filemenu
			z:			3

			anchors
			{
				top:	ribbon.bottom
				left:	parent.left
				bottom:	parent.bottom
			}

		}

		WelcomePage
		{
			id:			welcomePage
			z:			0
			visible:	mainWindow.welcomePageVisible

			anchors
			{
				top:	ribbon.bottom
				left:	parent.left
				right:	parent.right
				bottom:	parent.bottom
			}
		}


		MainPage
		{
			id:			mainpage
			z:			0
			visible:	!mainWindow.welcomePageVisible

			anchors
			{
				top:	ribbon.bottom
				left:	parent.left
				right:	parent.right
				bottom:	parent.bottom
			}
		}



		MouseArea
		{
			//visible:					enabled
			enabled: 					fileMenuModel.visible || modulesMenu.opened || customMenu.visible
			z:							enabled ? 1 : -5
			hoverEnabled:				true
			onContainsMouseChanged:		if(containsMouse) ribbonModel.highlightedModuleIndex = -1
			anchors.fill:				parent
			propagateComposedEvents:	true

			Rectangle
			{
				id:				darkeningBackgroundRect;
				color:			jaspTheme.darkeningColour
				anchors.fill:	parent;
				opacity:		visible ? 0.4 : 0.0
				visible:		fileMenuModel.visible || modulesMenu.opened

				Behavior on opacity
				{
					enabled:		preferencesModel.animationsOn

					PropertyAnimation
					{
						id:				darkeningBackgroundRectDarkening
						duration:		jaspTheme.fileMenuSlideDuration
						easing.type:	Easing.OutCubic
					}
				}
			}

			onPressed: (mouse)=>
			{
				if(customMenu.visible)
				{
					customMenu.hideMenus()
					mouse.accepted = false;
				}

				fileMenuModel.visible	= false
				modulesMenu.opened		= false
				ribbon.focusOutRibbonBar();
			}
		}

		ModulesMenu
		{
			id:			modulesMenu
			z:			2

			anchors
			{
				top:	ribbon.bottom
				right:	parent.right
				bottom:	parent.bottom
			}
		}

		CreateComputeColumnDialog	{ id: createComputeDialog	}
		ModuleInstaller				{ id: moduleInstallerDialog	}
		ResizeDataDialog			{ id: resizeDataDialog		}
		PlotEditor					{ id: plotEditingDialog		}

		/*MessageBox
		{
			id:	msgBox
			z:	2

			Connections
			{
				target:			mainWindow
				onShowWarning:	msgBox.showWarning(title, message)
			}
		}*/
	}

	UIScaleNotifier { anchors.centerIn:	parent }

	ProgressBarHolder
	{
		visible:			mainWindow.progressBarVisible && !csvPreviewModel.visible
		z:					10
		anchors.fill:		parent
	}
	
	Rectangle
	{
		z:				11
		visible:		csvPreviewModel.visible
		color:			"#000000"
		opacity:		0.25
		anchors.fill:	parent
	}


	Image
	{
		id:					chatToggleButton
		z:					99
		visible:			preferencesModel.aiEnabled
		activeFocusOnTab:	preferencesModel.aiEnabled
		// How many welcome-page footer rows stack below this corner:
		// "Visit the website" (needs external links allowed), "Ask a question"
		// (needs external links — or a PRO build — and a non-empty questionsUrl),
		// "Enterprise Support" (follows externalLinksEnabled and hides when its
		// URL is blank), and the optional "How to Use" row (exempt from the
		// switch, shown only while its URL setting is non-empty). Drives the
		// bottom clearance below.
		property int footerRows:	(mainWindow.externalLinksEnabled ? 1 : 0)
						+	(((mainWindow.externalLinksEnabled || PRO) && mainWindow.questionsUrl !== "") ? 1 : 0)
						+	(mainWindow.externalLinksEnabled && mainWindow.enterpriseSupportUrl !== "" ? 1 : 0)
						+	(mainWindow.howToUseUrl !== "" ? 1 : 0)

		width:				45 * preferencesModel.uiScale
		height:				45 * preferencesModel.uiScale
		opacity:			mainWindow.aiChatVisible && mainWindow.chatWindowActive ? 1.0 : 0.55
		source:				personaAvatar ? personaAvatar : jaspTheme.iconPath + "jaspAI.png"
		sourceSize.width:	width
		sourceSize.height:	height
		fillMode:			Image.PreserveAspectFit

		ToolTip.visible:	chatMouseArea.containsMouse
		ToolTip.text:		qsTr("Toggle AI Chat (Ctrl+J)")
		ToolTip.delay:		500

		anchors
		{
			right:			parent.right
			bottom:			parent.bottom
			rightMargin:	jaspTheme.scrollbarBoxWidthBig + 15 * preferencesModel.uiScale
			// clears the enabled footer rows: 24 base headroom + ~21 per row
			// (17px text + 4px gap; one row = 45, two = 66, three = 87)
			bottomMargin:	mainWindow.welcomePageVisible
						? (24 + 21 * footerRows) * preferencesModel.uiScale
						: jaspTheme.scrollbarBoxWidthBig + 3 * preferencesModel.uiScale
		}

		MouseArea
		{
			id:				chatMouseArea
			anchors.fill:	parent
			cursorShape:	Qt.PointingHandCursor
			hoverEnabled:	true
			onClicked:		mainWindow.toggleChat()
		}

		Keys.onReturnPressed:	(event)=>	mainWindow.toggleChat()
		Keys.onEnterPressed:	mainWindow.toggleChat()
		Keys.onSpacePressed:	mainWindow.toggleChat()

		Accessible.role:			Accessible.Button
		Accessible.name:			qsTr("Toggle AI Chat")
		Accessible.description:		qsTr("Toggle AI Chat (Ctrl+J)")
		Accessible.onPressAction:	mainWindow.toggleChat()
	}
	
	Tutorial
	{
		id: 	onboardingOverlay
		z: 		1000

		steps:
		[
			{
				target:		ribbon,
				title:		qsTr("Data and Analysis Section"),
				text:		qsTr("This is the main entry point for the Data and Analysis menu."),
				placement:	"bottom"
			},
			{
				target:		filemenu,
				title:		qsTr("File Menu and Preferences"),
				text:		qsTr("Clicking the hamburger button in the upper left corner opens/closes this file menu and preferences interface, used to open and save files, and to configure JASP global preferences."),
				placement:	"right",
				onEnter:	function() { fileMenuModel.visible = true;  },
				onExit:		function() { fileMenuModel.visible = false; }
			},
			{
				target:		modulesMenu,
				title:		qsTr("Modules Library"),
				text:		qsTr("This is where you can manage analytics modules. In the list on the far right of this area, you can enable/disable installed modules, and you can also manage all available modules from the online modules store on the left."),
				placement:	"left",
				onEnter:	function() { modulesMenu.opened = true;  },
				onExit:		function() { modulesMenu.opened = false; }
			}
		//The AI assistant step only makes sense when the chat toggle is actually visible.
		].concat(preferencesModel.aiEnabled ? [{
				target:		chatToggleButton,
				title:		qsTr("AI Assistant"),
				text:		qsTr("Click the robot icon here or press Ctrl+J to bring up the AI chat panel.Detailed AI settings can be found in the preferences menu."),
				placement:	"top"
			}] : [])
	}
	
	Component.onCompleted:
		if (!preferencesModel.onboardingCompleted)
			startTutorial()

}
