import QtQuick
import JASP.Controls	as JaspControls

//A dataset group tab: the dataset's name on top (it opens/closes the DataSetWindow and
//switches the shown dataset) with its filters as FilterWindowTabButton chips underneath
//(they open/close the FilterWindow). The computing spinner and the delete cross live on
//the name row; the add-filter "+" ends the filter row. The tab only emits signals - all the
//click logic (switching, confirming, deleting, renaming) stays in DataPanel.
Item
{
	id:					root

	property string	dataSetName:			""
	property string	dataSetTitle:			""
	property int	dataSetId:				-1
	property bool	isShown:				false
	property var	filters:				[]
	property int	currentFilterId:		-1
	property bool	filterVisible:			false
	property bool	dataSetWindowVisible:	false

	signal dataSetClicked()
	signal filterClicked(string filterValue, bool wasActive)
	signal addFilterClicked()
	signal deleteClicked()
	signal renameCommitted(string newName)

	//The model's dataSetTitle is a snapshot that only refreshes when the tab list rebuilds,
	//while the title and the invalidation can change in between (a rename, a compute
	//(un)success). Binding through the live dataset object keeps the tab exact - the old header
	//tab had exactly these two live bindings. The model's isComputing field is deliberately not
	//read here: it can go stale for the same reason, so the spinner derives the state live too.
	property var	dataSetObject:			dataSetPackage && dataSetPackage.workspace ? dataSetPackage.workspace.dataSetByNameQ(dataSetName) : null
	property bool	dataSetComputing:		!!(dataSetObject && dataSetObject.isComputed && dataSetObject.invalidated)
	property string	dataSetDisplayName:		dataSetObject ? dataSetObject.title : dataSetTitle

	//Only the shown dataset's tab can be renamed (like the old header tab): its name becomes a
	//TextInput while the DataSetWindow is open.
	readonly property bool	nameEditable:	isShown && dataSetWindowVisible

	readonly property real	innerPadding:	jaspTheme.generalAnchorMargin * 0.5
	readonly property real	rowSpacing:		jaspTheme.generalAnchorMargin * 0.5

	//Everything right of the name text on the top row: the spinner and/or the delete-cross.
	readonly property real	extrasWidth:	(dataSetComputing ? dataSetComputingIndicator.width + rowSpacing : 0) + (isShown ? deleteDataSetButton.width : 0)
	//The top row's intrinsic width, used for the group's implicit size (the laid-out row itself
	//stretches to the group width so the cross ends up right-aligned).
	readonly property real	nameIntrinsicWidth:	Math.max(nameButton.implicitWidth, nameEditable ? nameTextFieldLoader.width + 2 * nameButton.buttonPadding : 0) + extrasWidth + (extrasWidth > 0 ? rowSpacing : 0)

	implicitWidth:	Math.max(nameIntrinsicWidth, filterRow.width) + 2 * innerPadding
	implicitHeight:	nameRow.height + filterRow.height + rowSpacing + 2 * innerPadding

	//The visible group rectangle deliberately overflows its slot by offset px at the bottom
	//(the old tab chips did exactly the same): tabsBackground has clip: true and cuts the
	//rounded bottom off at its own bottom border line, so the tab reads as connected to the
	//bar's bottom edge instead of floating rounded above it. The root's implicitHeight still
	//reports the full content height - it sizes the row and the tab bar.
	readonly property real	offset:	4 * jaspTheme.uiScale

	Rectangle
	{
		id:				groupBackground
		width:			root.width
		height:			root.height + root.offset
		color:			root.isShown ? jaspTheme.white : jaspTheme.uiBackground	//the shown dataset echoes the old active-tab white
		border.width:	1
		border.color:	jaspTheme.buttonBorderColor
		radius:			jaspTheme.borderRadius
	}

	Item
	{
		id:			nameRow
		x:			root.innerPadding
		y:			root.innerPadding
		width:		root.width - 2 * root.innerPadding
		height:		nameButton.height

		JaspControls.MenuButton
		{
			id:						nameButton
			anchors.left:			parent.left
			anchors.verticalCenter:	parent.verticalCenter
			//stretch over the row (minus the spinner/cross extras) so the whole top row reads -
			//and clicks - as the dataset tab, and grow for the rename field while editing
			width:					Math.max(implicitWidth,
											 parent.width - root.extrasWidth - (root.extrasWidth > 0 ? root.rowSpacing : 0),
											 root.nameEditable ? nameTextFieldLoader.width + 2 * buttonPadding : 0)
			text:					root.nameEditable ? "" : root.dataSetDisplayName
			font:					jaspTheme.font
			defaultColor:			root.isShown ? jaspTheme.white : "transparent"
			onClicked:				root.dataSetClicked()
		}

		//The rename field overlays the name button (the same edit-in-place the old header tab
		//had): commit on editingFinished; there is no group-marker suffix to strip anymore.
		Loader
		{
			id:						nameTextFieldLoader
			active:					root.nameEditable
			visible:				active
			x:						nameButton.buttonPadding
			anchors.verticalCenter:	nameButton.verticalCenter
			z:						10
			sourceComponent:		dataSetTextField
		}

		MouseArea
		{
			cursorShape:			Qt.IBeamCursor
			anchors.fill:			nameTextFieldLoader
			acceptedButtons:		Qt.NoButton
			z:						1000
			enabled:				nameTextFieldLoader.visible
		}

		Component
		{
			id:	dataSetTextField

			TextInput
			{
				id:		dataSetTextInput
				font:	jaspTheme.font
				color:	jaspTheme.textEnabled
				text:	root.dataSetDisplayName

				onEditingFinished:	root.renameCommitted(text)
			}
		}

		LoadingIndicator
		{
			id:						dataSetComputingIndicator
			width:					16 * jaspTheme.uiScale
			height:					width
			visible:				root.dataSetComputing
			anchors.verticalCenter:	parent.verticalCenter
			anchors.right:			deleteDataSetButton.visible ? deleteDataSetButton.left : parent.right
			anchors.rightMargin:	root.rowSpacing
		}

		JaspControls.MenuButton
		{
			id:						deleteDataSetButton
			visible:				root.isShown
			//height:					nameButton.height - 2 * jaspTheme.generalAnchorMargin
			width:					height
			radius:					height
			anchors.right:			parent.right
			anchors.verticalCenter:	parent.verticalCenter
			//the same round red cross-negative icon the filter tab's delete button uses
			iconSource:				jaspTheme.iconPath + "close-button.png"
			onClicked:				root.deleteClicked()
			toolTip:				qsTr("Delete dataset")
		}
	}

	Row
	{
		id:			filterRow
		x:			root.innerPadding
		y:			nameRow.y + nameRow.height + root.rowSpacing + root.offset
		spacing:	root.rowSpacing

		Repeater
		{
			model:	root.filters

			FilterWindowTabButton
			{
				property string valueText:	modelData["value"]

				text:			modelData["label"]
				buttonActive:	root.filterVisible && root.currentFilterId == valueText
				showTextField:	buttonActive && filterModel.currentFilter != "DEFAULT_FILTER"
				onClicked:		root.filterClicked(valueText, buttonActive)
			}
		}

		//the "+" and the red cross are active-dataset indicators: shown dataset only
		JaspControls.MenuButton
		{
			id:				addFilterButton
			visible:		root.isShown
			width:			height
			radius:			height
			iconSource:		jaspTheme.iconPath + "/round_addition.png"
			onClicked:		root.addFilterClicked()
			toolTip:		qsTr("Add filter")
		}
	}
}
