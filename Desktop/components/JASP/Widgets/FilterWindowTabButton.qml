import QtQuick
import QtQuick.Controls
import JASP.Controls	as JaspControls
import JASP
import QtQuick.Layouts

//A filter chip inside a DataSetTabButton: it switches to that filter and opens/closes the
//FilterWindow (the click logic lives in DataPanel). When it is the current filter it shows
//the rename field with the delete button. The dataset machinery (rename, delete, the
//computing spinner) moved into DataSetTabButton.
Item
{
	id:					root
	implicitHeight:		theButton.implicitHeight
	implicitWidth:		theButton.width
	height:				implicitHeight
	width:				implicitWidth

	property alias	text:			theButton.text
	property alias	iconSource:		theButton.iconSource
	property bool	buttonActive:	false
	property bool	showTextField:	false
	property alias	theButton:		theButton

	signal clicked();
	signal doubleClicked();

	MouseArea
	{
		cursorShape:			showTextField ? Qt.IBeamCursor : Qt.PointingHandCursor
		anchors.fill:			textFieldLoader
		acceptedButtons:		Qt.NoButton
		z:						1000
		enabled:				showTextField
	}

	Loader
	{
		id:					textFieldLoader
		sourceComponent:	showTextField ? filterTextField : undefined
		anchors.centerIn:	theButton
		z:					10

	}

	JaspControls.RoundedButton
	{
		activeFocusOnTab:	true
		id:			theButton
		height:		implicitHeight + offset
		width:		showTextField ? Math.max(implicitWidth, textFieldLoader.width + jaspTheme.generalAnchorMargin) : implicitWidth

		property real offset: 4 * jaspTheme.uiScale

		onClicked:			parent.clicked()
		onDoubleClicked:	parent.doubleClicked()
		//The active tab stays clickable too: it closes the window again (the rename/delete
		//overlay consumes its own clicks).
		color:				buttonActive ? jaspTheme.white : jaspTheme.buttonColor
		textColor:			!showTextField ? jaspTheme.textEnabled : theButton.color;
		buttonPadding:		10 * jaspTheme.uiScale

		Rectangle
		{
			id:				disabledTabButtonLineBottom
			color:			parent.border.color
			height:			1
			visible:		!buttonActive
			anchors
			{
				left:			parent.left
				right:			parent.right
				top:			parent.top
				topMargin:		parent.implicitHeight
			}
		}
	}

	Component
	{
		id:	filterTextField

		RowLayout
		{

			TextInput
			{
				id:		textInput
				font:	jaspTheme.font
				color:	jaspTheme.textEnabled
				text:	theButton.text

				onEditingFinished:		filterModel.renameCurrentFilter(text)

			}

			JaspControls.MenuButton
			{
				id:					deleteButton
				height:				textInput.height
				width:				height
				radius:				height
				iconSource:			jaspTheme.iconPath + "close-button.png"
				onClicked:			filterModel.deleteCurrentFilter()
				toolTip:			qsTr("Delete filter")
			}
		}
	}
}
