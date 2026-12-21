import QtQuick
import QtQuick.Controls
import QtQuick.Layouts
import JASP.Widgets
import JASP.Controls
import JASP
import FileOperation

FocusScope
{
	id: fileMenu

	Accessible.role:	Accessible.Pane
	Accessible.name:	qsTr("File menu")

	Keys.onEscapePressed:
	{
		ribbon.isFileMenuPressed = true;  // Close FileMenu but show the button as pressed
		fileMenuModel.visible	= false;
		ribbon.focusFileMenuButton();     // hand focus back to the anchor button
	}
	Keys.onDownPressed:		{ fileMenuModel.actionButtons.selectButtonDown(); focusSelectedActionButton(); }
	Keys.onUpPressed:
	{
		// Up from the top-most action button leaves the menu to the Main menu
		// button (the anchor it dropped down from).
		if (fileMenuModel.actionButtons.selectedAction === FileOperation.New)
			ribbon.focusFileMenuButton();
		else
		{
			fileMenuModel.actionButtons.selectButtonUp();
			focusSelectedActionButton();
		}
	}
	Keys.onTabPressed:		{ fileMenuModel.actionButtons.selectButtonDown(); focusSelectedActionButton(); }
	Keys.onBacktabPressed:  { fileMenuModel.actionButtons.selectButtonUp();   focusSelectedActionButton(); }

	function showToolSeperator(typeRole)
	{
		return typeRole === FileOperation.Close || typeRole === FileOperation.Preferences || typeRole === FileOperation.About
	}

	// Keyboard focus must sit on the selected MenuButton, never on the Flickables:
	// a focused Flickable consumes the arrow keys to scroll (so Down/Up never reach
	// the buttons) and forceActiveFocus() on it breaks the buttons' focus handling.
	function focusSelectedActionButton()
	{
		for(let i = 0; i < actionRepeaterId.count; ++i)
		{
			const item = actionRepeaterId.itemAt(i);
			if (item && item.isSelected) { item.focusButton(); return; }
		}
	}

	function focusSelectedResourceButton()
	{
		for(let i = 0; i < resourceRepeaterId.count; ++i)
		{
			const item = resourceRepeaterId.itemAt(i);
			if (item && item.isSelected) { item.focusButton(); return; }
		}
	}

	width:		slidePart.width
	height:		600
	z:			1
	visible:	fileMenuAnimation.running ? actionMenu.x + actionMenu.width > 0 : fileMenuModel.visible

	property int  actionButtionHeight:		35 * preferencesModel.uiScale
	property int  resourceButtonHeight:		1.5 * actionButtionHeight


	Connections
	{
		target:				fileMenuModel
		function onVisibleChanged()
		{
			if (fileMenuModel.visible)
			{
				// Open with focus on the (first) action button so arrow-key
				// navigation works right away and screen readers announce it.
				fileMenuModel.actionButtons.selectFirstButtonIfNoneSelected();
				focusSelectedActionButton();
			}
		}
	}

	Item
	{
		id:		slidePart

		property real desiredX: !fileMenuModel.visible ? -(resourceScreen.otherColumnsWidth + resourceScreen.width) : 0

		x:		desiredX
		width:	(actionMenu.width + resourceMenu.width ) + (resourceScreen.aButtonVisible ? resourceScreen.width : 0)
		height: fileMenu.height

		Behavior on x
		{
			enabled:		preferencesModel.animationsOn

			PropertyAnimation
			{
				id:				fileMenuAnimation
				duration:		jaspTheme.fileMenuSlideDuration
				easing.type:	Easing.OutCubic
			}
		}

		Rectangle
		{
			z:				3
			color:			jaspTheme.fileMenuColorBackground
			border.width:	1
			border.color:	jaspTheme.uiBorder
			anchors.fill:	actionMenu
		}
		
		ScrollMoreIndicator
		{
			anchors
			{
				top:		parent.top
				left:		actionMenu.left
				right:		actionMenu.right
			}
			
			upsideDown:	true
			extraSpace:	actionMenu.contentY
		}
		
		ScrollMoreIndicator
		{
			anchors
			{
				left:		actionMenu.left
				right:		actionMenu.right
				bottom:		parent.bottom
			}
			
			upsideDown:	false
			extraSpace:	actionMenu.contentHeight - (actionMenu.contentY + actionMenu.height)
		}

		Flickable
		{
			id:				actionMenu
			anchors.left:	parent.left
			width:			fileMenuModel.actionButtons.width + jaspTheme.subMenuIconHeight + jaspTheme.generalAnchorMargin * 5
			height:			parent.height
			z:				4
			contentWidth:	width
			contentHeight:	fileAction.implicitHeight

			ALTNavigation.enabled:		true
			ALTNavigation.parent:		ribbon.fileMenuButton
			ALTNavigation.scopeOnly:	true
			ALTNavigation.foreground:	fileMenuModel.visible

			Column
			{
				id:			fileAction
				spacing:	jaspTheme.menuSpacing

				anchors
				{
					fill:		parent
					margins:	jaspTheme.generalAnchorMargin
				}

				Repeater
				{
					id:		actionRepeaterId
					model:	fileMenuModel.actionButtons

					Item
					{
						id:				itemActionMenu
						width:			fileMenuModel.actionButtons.width + jaspTheme.subMenuIconHeight + jaspTheme.generalAnchorMargin + jaspTheme.generalAnchorMargin
						anchors.left:	parent.left
						height:			actionButtionHeight + actionToolSeperator.height
						enabled:		enabledRole

						property bool isSelected: selectedRole
						function focusButton() { actionMenuButton.forceActiveFocus(); }

						MenuButton
						{
							id:					actionMenuButton
							hasSubMenu:			hasSubMenuRole
							width:				parent.width
							height:				actionButtionHeight
							text:				nameRole
							selected:			selectedRole

							ALTNavigation.enabled:		true
							ALTNavigation.x:			width * 0.9
							ALTNavigation.onTagMatch:	{ clicked(); }

							Keys.onLeftPressed:
							{
								fileMenuModel.visible    = false;
								ribbon.isFileMenuPressed = true;
								ribbon.focusFileMenuButton();
							}
							Keys.onRightPressed:	if(hasSubMenuRole) { fileMenuModel.resourceButtons.selectFirstButtonIfNoneSelected(); focusSelectedResourceButton(); }
							Keys.onDownPressed:		{ fileMenuModel.actionButtons.selectButtonDown(); focusSelectedActionButton(); }
							// Up from the top-most action button leaves the menu to the
							// Main menu button (the anchor it dropped down from).
							Keys.onUpPressed:
							{
								if (index === 0 && selectedRole)
									ribbon.focusFileMenuButton();
								else
								{
									fileMenuModel.actionButtons.selectButtonUp();
									focusSelectedActionButton();
								}
							}
							onHoverClicked:
							{
								actionMenuButton.forceActiveFocus();
								fileMenuModel.actionButtons.buttonClicked(typeRole);
							}

							onClicked:
							{
								hoverClicked();
								if(hasSubMenuRole)
								{
									fileMenuModel.resourceButtons.selectFirstButtonIfNoneSelected();
									focusSelectedResourceButton();
								}
							}
						}

						ToolSeparator
						{
							id:					actionToolSeperator
							anchors
							{
								top:			actionMenuButton.bottom
								topMargin:		(showToolSeperator(typeRole) ? 3 : 0)  * preferencesModel.uiScale
								left:			parent.left
								right:			parent.right
								leftMargin:		-jaspTheme.generalAnchorMargin
								rightMargin:	-jaspTheme.generalAnchorMargin
							}

							orientation:		Qt.Horizontal
							visible:			showToolSeperator(typeRole)
						}
					}
				}
			}
		}

		Rectangle
		{
			z:				1
			color:			jaspTheme.fileMenuColorBackground
			border.width:	1
			border.color:	jaspTheme.uiBorder
			anchors.fill:	resourceMenu
		}
		
		ScrollMoreIndicator
		{
			anchors
			{
				top:		parent.top
				left:		resourceMenu.left
				right:		resourceMenu.right
			}
			
			upsideDown:	true
			extraSpace:	resourceMenu.contentY
		}
		
		ScrollMoreIndicator
		{
			anchors
			{
				left:		resourceMenu.left
				right:		resourceMenu.right
				bottom:		parent.bottom
			}
			
			upsideDown:	false
			extraSpace:	resourceMenu.contentHeight - (resourceMenu.contentY + resourceMenu.height)
		}


		Flickable
		{
			id:					resourceMenu

			width:				!hasButtons ? 0 : fileMenuModel.resourceButtons.width + jaspTheme.subMenuIconHeight + jaspTheme.generalAnchorMargin * 5
			height:				parent.height
			anchors.left:		actionMenu.right
			anchors.leftMargin: hasButtons ? 0 : -width
			z:					2
			contentWidth:		width
			contentHeight:		resourceLocation.implicitHeight

			onFocusChanged:		if(focus) fileMenuModel.resourceButtons.selectFirstButtonIfNoneSelected();

			Keys.onLeftPressed:		focusSelectedActionButton();
			Keys.onEscapePressed:	focusSelectedActionButton();
			
			
			
			property bool hasButtons: resourceRepeaterId.count > 0

			visible: hasButtons

			Behavior on anchors.leftMargin
			{
				enabled:		preferencesModel.animationsOn

				PropertyAnimation
				{
					id:				resourceMenuAnimation
					duration:		jaspTheme.fileMenuSlideDuration
					easing.type:	Easing.OutCubic
				}
			}

			Column
			{
				id:							resourceLocation

				anchors
				{
					fill:		parent
					margins:	jaspTheme.generalAnchorMargin
				}
				

				spacing:					6 * preferencesModel.uiScale

				Repeater
				{
					id:		resourceRepeaterId
					model:	fileMenuModel.resourceButtonsVisible

					Item
					{

						id:					itemResourceMenu
						width:				parent.width
						height:				resourceButtonHeight
						enabled:			enabledRole

						property bool isSelected: selectedRole
						function focusButton() { resourceButton.forceActiveFocus(); }

						MenuButton
						{
							id:						resourceButton
							hasSubMenu:				true
							width:					parent.width
							height:					parent.height
							anchors.left:			parent.left
							enabled:				!resourceMenuAnimation.running

							text:					nameRole
							selected:				selectedRole

							Keys.onLeftPressed:		focusSelectedActionButton();
							Keys.onRightPressed:	showSelectedSubScreen.forceActiveFocus()
							Keys.onDownPressed:		{ fileMenuModel.resourceButtons.selectButtonDown(); focusSelectedResourceButton(); }
							Keys.onUpPressed:		{ fileMenuModel.resourceButtons.selectButtonUp();   focusSelectedResourceButton(); }
							Keys.onTabPressed:		{ fileMenuModel.resourceButtons.selectButtonDown(); focusSelectedResourceButton(); }
							Keys.onBacktabPressed: 	{ fileMenuModel.resourceButtons.selectButtonUp();   focusSelectedResourceButton(); }
							onHoverClicked:			fileMenuModel.resourceButtons.selectedButton = typeRole
							onClicked:
							{
								hoverClicked();
								showSelectedSubScreen.forceActiveFocus();
							}
						}

					}
				}
			}
		}

		Item
		{
			id:			dropShadow

			y:			0
			x:			resourceScreen.x + resourceScreen.width
			height:		resourceScreen.height
			width:		jaspTheme.shadowRadius

			visible:	resourceScreen.visible
			z:			-3

			Rectangle
			{
				anchors.centerIn:	parent
				height:				dropShadow.width
				width:				dropShadow.height

				rotation: -90
				gradient: Gradient
				{
					GradientStop	{ position: 0.0; color: jaspTheme.shadow; }
					GradientStop	{ position: 1.0; color: "transparent" }
				}
			}
		}

		Rectangle
		{
			property real otherColumnsWidth:	actionMenu.width + resourceMenu.width
			property bool aButtonVisible:		resourceRepeaterId.count > 0 && fileMenuModel.resourceButtons.currentQML !== ''

			property real desiredWidth:			Math.min(mainWindowRoot.width - otherColumnsWidth, Math.max(showSelectedSubScreen.item ? showSelectedSubScreen.item.implicitWidth : 0, 600 * preferencesModel.uiScale))
			property real desiredX:				otherColumnsWidth - (aButtonVisible ? 0 : desiredWidth)

			property string previousQML: ""
			property string currentQML: ""

			id:				resourceScreen

			x:				desiredX
			width:			desiredWidth
			height:			parent.height

			border.width:	1
			border.color:	jaspTheme.grayDarker
			color:			jaspTheme.fileMenuColorBackground
			z:				-2

			Behavior on x
			{
				enabled:		preferencesModel.animationsOn

				PropertyAnimation
				{
					id:				fileMenuResourceLoaderAnimation
					duration:		jaspTheme.fileMenuSlideDuration
					easing.type:	Easing.OutCubic
				}
			}

			onXChanged:
				if(resourceScreen.x === resourceScreen.desiredX && resourceScreen.currentQML === "" && resourceScreen.previousQML !== "")
					resourceScreen.previousQML = "";

			Connections
			{
				target:	fileMenuModel.resourceButtons
				function onCurrentQMLChanged(currentQML)
				{
					resourceScreen.previousQML = resourceScreen.currentQML
					resourceScreen.currentQML  = currentQML
				}
			}

			Loader
			{
				id:						showSelectedSubScreen
				anchors.fill:			parent
				anchors.margins:		parent.border.width
				source:					resourceScreen.currentQML === "" && resourceScreen.x > resourceScreen.desiredX ? resourceScreen.previousQML : resourceScreen.currentQML
				Keys.onLeftPressed:		focusSelectedResourceButton()
				Keys.onEscapePressed:	focusSelectedResourceButton()
				clip:					true
			}
		}

		MouseArea
		{
			id:					gottaCatchEmAll //Clicks that is
			anchors.fill:		parent
			z:					-6
			onWheel:			(wheel)=>{ wheel.accepted = true; }
		}
	}
}
