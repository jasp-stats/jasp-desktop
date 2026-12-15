import QtQuick
import QtQuick.Controls
import JASP.Controls	as JaspControls
import JASP
import QtQuick.Layouts

Item
{
	id:					root
	implicitHeight:		theButton.implicitHeight
	implicitWidth:		theButton.width + (dataSetComputing ? spinnerSpace : 0)
	height:				implicitHeight
	width:				implicitWidth

	property alias	text:			theButton.text
	property alias	iconSource:		theButton.iconSource
	property bool	buttonActive:	false
	property bool	showTextField:	false
	property alias	theButton:		theButton
	property bool	doSeparator:	false
	property bool	hideButtoness:	false
	property color	hideButtonCol:	jaspTheme.textDisabled

	//Dataset-header mode: the "*" / "-" entries are the DATASET tabs. They open/close the
	//DataSetWindow (and switch the shown dataset), carry rename + delete when active, and show
	//the computing spinner while their dataset is computed and still invalidated.
	property bool	isDataSetHeader:	false
	property string	dataSetName:		""
	property var	dataSetObject:		isDataSetHeader && dataSetPackage && dataSetPackage.workspace ? dataSetPackage.workspace.dataSetByNameQ(dataSetName) : null
	property bool	dataSetComputing:	!!(isDataSetHeader && dataSetObject && dataSetObject.isComputed && dataSetObject.invalidated)
	property real	spinnerSpace:		20 * jaspTheme.uiScale

	signal clicked();
	signal doubleClicked();

	LoadingIndicator
	{
		id:						dataSetComputingIndicator
		width:					16 * jaspTheme.uiScale
		height:					width
		visible:				root.dataSetComputing
		anchors.verticalCenter:	theButton.verticalCenter
		x:						(root.spinnerSpace - width) / 2
	}
	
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
		sourceComponent:	doSeparator ? addFilterButton : showTextField ? (isDataSetHeader ? dataSetTextField : filterTextField) : undefined
		anchors.centerIn:	theButton
		z:					10

	}

	JaspControls.RoundedButton
	{
		activeFocusOnTab:	true
		id:			theButton
		height:		implicitHeight + offset
		width:		doSeparator ? height : (buttonActive && showTextField ? 12 * jaspTheme.uiScale : 0 ) + showTextField ? Math.max(implicitWidth, textFieldLoader.width + jaspTheme.generalAnchorMargin) : implicitWidth
 
		border.width:	doSeparator ? 0 : 1

		property real offset: 4 * jaspTheme.uiScale

		onClicked:			parent.clicked()
		onDoubleClicked:	parent.doubleClicked()
		//The active tabs stay clickable too: a filter tab closes the window again, a dataset
		//tab toggles the DataSetWindow (the rename/delete overlays consume their own clicks).
		color:				doSeparator ? jaspTheme.uiBackground : buttonActive ? jaspTheme.white : jaspTheme.buttonColor
		enabled:			!hideButtoness && !doSeparator
		textColor:			hideButtoness ? hideButtonCol : !showTextField ? jaspTheme.textEnabled : theButton.color;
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

	Component
	{
		id:	dataSetTextField

		RowLayout
		{
			TextInput
			{
				id:		dataSetTextInput
				font:	jaspTheme.font
				color:	jaspTheme.textEnabled
				text:	theButton.text

				//the header label carries a trailing ":" (it is a group marker) - never let it
				//become part of the dataset title
				onEditingFinished:	if(root.dataSetObject) root.dataSetObject.title = text.replace(/:\s*$/, "")
			}

			JaspControls.MenuButton
			{
				id:					dataSetDeleteButton
				height:				dataSetTextInput.height
				width:				height
				radius:				height
				iconSource:			jaspTheme.iconPath + "close-button.png"
				onClicked:
				{
					if (messages.showYesNoQML(
						qsTr("Delete dataset"),
						qsTr("Are you sure you want to delete the dataset '%1'? This cannot be undone.").arg(root.dataSetName),
						qsTr("Delete"),
						qsTr("Cancel")))
						dataSetPackage.workspace.deleteShownDataSet()
				}
				toolTip:			qsTr("Delete dataset")
			}
		}
	}

	Component
	{
		id:	addFilterButton


		JaspControls.MenuButton
		{
			id:					addButton
			width:				height
			radius:				height
			iconSource:			jaspTheme.iconPath + "/round_addition.png"
			onClicked:			filterModel.addFilter(labelText)
			toolTip:			qsTr("Add filter")
		}
	}
}
