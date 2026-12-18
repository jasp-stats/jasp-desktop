import QtQuick
import QtQuick.Controls

FocusScope
{
	id: rectTitleAndDescripton

	width:			300 //Should be set from ListView
	height:			rectTitle.height + rectDescription.height + 3

	// Keyboard focus lands on this root (the ListView hands activeFocus to the
	// current delegate), so it must carry the accessible identity itself or
	// screen readers announce nothing for the entry.
	Accessible.role:			Accessible.Button
	Accessible.name:			(model.type == folderModelType ? qsTr("Folder %1") : qsTr("File %1")).arg(model.name)
	Accessible.description:		model.displayedpath
	Accessible.onPressAction:	openStuff(model)

	readonly property int folderModelType:		3

	property alias color:  rectTitleBackground.color
	property alias border: rectTitleBackground.border
	property var datafile: rectTitleAndDataFile.hasDatafile ? rectTitleAndDataFile : null

	Rectangle
	{
		id:				rectTitleBackground
		border.width:	1
		border.color:	allHovered || rectTitleAndDescripton.activeFocus ? jaspTheme.buttonBorderColorHovered : jaspTheme.buttonBorderColor
		color:			rectTitle.color
		z:				-1
		anchors.fill:	parent
		radius:			jaspTheme.borderRadius
	}

	property var cppModel:			undefined

	property bool mainHovered:		descriptionMouseArea.containsMouse || fileEntryMouseArea.containsMouse
	property bool allHovered:		(mainHovered || firstFileOrFolderMouseArea.containsMouse) || datafileMouseArea.containsMouse
	property bool mainPressed:		descriptionMouseArea.pressed || fileEntryMouseArea.pressed
	property bool allPressed:		mainPressed || firstFileOrFolderMouseArea.pressed || datafileMouseArea.pressed
	property bool hasBreadCrumbs:	false
	///An entry of the Data Library (a folder or a file) shows its description in small letters under its name, beside its icon,
	///also when it takes several lines, instead of in a box below the icon.
	property bool compact:			hasBreadCrumbs && model.description !== ""
	///The height of a row without a description: the icon keeps this size, also when the description makes the row higher.
	readonly property real rowHeight:	40 * preferencesModel.uiScale
	///A compact entry with an associated data file keeps its data file button (with its icon and the name) at full row height, the description goes below it.
	///Without a data file the name takes just one line of text, with the description right under it.
	readonly property bool compactTitleRow:	compact && model.associated_datafile === ""

	onAllHoveredChanged:	if(allHovered) { ListView.currentIndex = index; forceActiveFocus(); }

	Keys.onEnterPressed:												openStuff(model);
	Keys.onReturnPressed:												openStuff(model);
	Keys.onSpacePressed:												openStuff(model);
	Keys.onRightPressed:
	{
		if(model.type === folderModelType)	openStuff(model); //Folders open on Right, like a tree view
		else if(datafile)					datafile.forceActiveFocus(); //JASP file with an associated CSV: Right drills into it
	}
	

	function openStuff(model)
	{
		if (!rectTitleAndDescripton.cppModel.mayOpen())	return;

		if (model.type === folderModelType)	rectTitleAndDescripton.cppModel.changePath(model.name, model.path); //Folder type
		else								rectTitleAndDescripton.cppModel.openFile(model.path)
	}

	Rectangle
	{
		id:					rectTitle
		height:				!compact ? rowHeight : Math.max(rowHeight, rectTitleAndDataFile.height + compactDescription.anchors.topMargin + compactDescription.contentHeight + 8 * preferencesModel.uiScale)
		width:				parent.width
		anchors.left:		parent.left
		anchors.right:		parent.right
		anchors.top:		parent.top
		anchors.margins:	1
		radius:				jaspTheme.borderRadius

		Accessible.role:			Accessible.Button
		Accessible.name:			(model.type == folderModelType ? qsTr("Folder %1") : qsTr("File %1")).arg(model.name)
		Accessible.description:		Accessible.name
		Accessible.onPressAction:	openStuff(model)

		color:				rectTitleAndDescripton.allPressed || (rectTitleAndDescripton.activeFocus && !datafileMouseArea.containsMouse && !rectTitleAndDataFile.activeFocus) ?
								jaspTheme.buttonColorPressed :
								rectTitleAndDescripton.allHovered
								? jaspTheme.buttonColorHovered : jaspTheme.buttonColor

		Image
		{
			id :				firstFileOrFolderImage

			height:					model.type==folderModelType ? 0.75 * rowHeight : 0.95 * rowHeight  //Tune folder image to file image (with topmargin in svg)
			width:					height
			anchors.left:			rectTitle.left
			anchors.top:			parent.top
			anchors.topMargin:		(rowHeight - height) / 2 //Centered in the first row: a long description grows the entry downwards, beside the icon
			anchors.leftMargin:		model.type==folderModelType ? 5 * preferencesModel.uiScale : 0

			fillMode:	Image.PreserveAspectFit
			source:		model.iconsource
			mipmap:		true

			sourceSize
			{
				width:	firstFileOrFolderImage.width * 2
				height:	firstFileOrFolderImage.height * 2
			}

			MouseArea
			{
				id:					firstFileOrFolderMouseArea
				z:					-2
				anchors.fill:		parent
				hoverEnabled:		true
				cursorShape:		Qt.PointingHandCursor
				onClicked:			rectTitleAndDescripton.openStuff(model)
				onDoubleClicked:	{}
			}

			ToolTip
			{
				id:			firstFileOrFolderTooltip
				delay:		500
				text:		commonToolTip.text
				visible:	firstFileOrFolderMouseArea.containsMouse
				font:		jaspTheme.font
				background:		Rectangle { color: jaspTheme.tooltipBackgroundColor; radius: jaspTheme.borderRadius }
			}
		}

		Rectangle
		{
			id:				rectTitleAndDataFile
			height:			textTitle.height
			color:			!hasDatafile ? "transparent" :
										   datafileMouseArea.pressed || (rectTitleAndDescripton.activeFocus && (datafileMouseArea.containsMouse || rectTitleAndDataFile.activeFocus)) ?
											   jaspTheme.buttonColorPressed :
											   datafileMouseArea.containsMouse || rectTitleAndDescripton.activeFocus ?
												   jaspTheme.buttonColorHovered : jaspTheme.buttonColor
			border.color:	jaspTheme.uiBorder
			border.width:	hasDatafile ? 1 : 0
			radius:			jaspTheme.borderRadius

			property bool hasDatafile: model.associated_datafile !== ""

			Keys.onEnterPressed: (event) => { openDataFile(event); }
			Keys.onReturnPressed: (event) => { openDataFile(event); }
			Keys.onSpacePressed: (event) => { openDataFile(event); }

			onActiveFocusChanged: if (!activeFocus) focus = false;
			
			Accessible.role:			Accessible.Button
			Accessible.name:			qsTr("Datafile %1").arg(model.name)
			Accessible.description:		qsTr("Datafile %1").arg(model.name)
			Accessible.onPressAction:	if(hasDatafile) openDataFile();
			Accessible.ignored:			!hasDatafile
			

			function openDataFile(event)
			{
				if (hasDatafile)
					rectTitleAndDescripton.cppModel.openFile(model.dirpath + model.associated_datafile);
				else
					event.accepted = false;
			}

			anchors
			{
				left:		firstFileOrFolderImage.right
				top:		parent.top
				right:		parent.right
				margins:	1
			}

			Image
			{
				id :			associatedDatafileImage

				height:			hasBreadCrumbs ? firstFileOrFolderImage.height : 0.95 * parent.height //In the Data Library as big as the icon of the JASP file
				width:			model.associated_datafile === "" ? 0 : height
				anchors.left:	parent.left
				anchors.verticalCenter:	parent.verticalCenter


				fillMode:		Image.PreserveAspectFit
				source:			model.dataiconsource
				visible :		rectTitleAndDataFile.hasDatafile
				mipmap:			true


				sourceSize
				{
					width:	associatedDatafileImage.width * 2
					height:	associatedDatafileImage.height * 2
				}
			}

			MouseArea
			{
				id:				datafileMouseArea
				z:				-2
				anchors.fill:	rectTitleAndDataFile.hasDatafile ? parent : undefined
				hoverEnabled:	true

				onClicked:		(event) => { rectTitleAndDataFile.openDataFile(event); }
				cursorShape:	Qt.PointingHandCursor
			}

			ToolTip
			{
				id:			datafileToolTip
				delay:		500
				text:		toolTipText(model.action, model.type, model.associated_datafile, "datafileMouseArea")
				visible:	datafileMouseArea.containsMouse
				font:		jaspTheme.font
				background:		Rectangle { color: jaspTheme.tooltipBackgroundColor; radius: jaspTheme.borderRadius }
			}

			Text
			{
				id:					textTitle

				height:				compactTitleRow ? implicitHeight + 6 * preferencesModel.uiScale : compact ? rowHeight - 2 : hasBreadCrumbs ?  rectTitle.height : rectTitle.height / 2
				anchors.top:		parent.top
				anchors.left:		associatedDatafileImage.right
				anchors.right:		parent.right
				anchors.leftMargin:	10 * preferencesModel.uiScale

				text:					model.name
				color:					jaspTheme.textEnabled
				font:					jaspTheme.font
				horizontalAlignment:	Text.AlignLeft
				verticalAlignment:		compactTitleRow ? Text.AlignBottom : Text.AlignVCenter
				elide:					Text.ElideMiddle
			}
		}

		Text
		{
			id:						compactDescription
			visible:				compact

			anchors.top:			rectTitleAndDataFile.bottom
			anchors.topMargin:		compactTitleRow ? 0 : 4 * preferencesModel.uiScale
			anchors.left:			rectTitleAndDataFile.left
			anchors.right:			parent.right
			anchors.leftMargin:		10 * preferencesModel.uiScale
			anchors.rightMargin:	10 * preferencesModel.uiScale

			text:					compact ? model.description : ""
			color:					jaspTheme.textEnabled
			font.family:			jaspTheme.font.family
			font.pixelSize:			Math.round(jaspTheme.font.pixelSize * 0.85)
			font.italic:			true
			textFormat:				Text.StyledText
			wrapMode:				Text.WordWrap
			horizontalAlignment:	Text.AlignLeft
		}

		Text
		{
			id:						textFolder
			visible:				!hasBreadCrumbs

			height:					hasBreadCrumbs ?  parent.height :parent.height / 2
			anchors.top:			rectTitleAndDataFile.bottom
			anchors.left:			rectTitleAndDataFile.left
			anchors.right:			parent.right
			anchors.leftMargin:		(10 * preferencesModel.uiScale) + associatedDatafileImage.width
			text:					model.displayedpath
			color:					jaspTheme.textEnabled
			horizontalAlignment:	Text.AlignLeft
			verticalAlignment:		Text.AlignVCenter
			font:					jaspTheme.font
			elide:					Text.ElideMiddle
		}

		MouseArea
		{
			z:					-1
			id:					fileEntryMouseArea
			anchors.fill:		parent
			hoverEnabled:		true
			cursorShape:		Qt.PointingHandCursor
			onClicked:			rectTitleAndDescripton.openStuff(model)
			onDoubleClicked:	{}
		}

		ToolTip
		{
			id:			commonToolTip
			delay:		500
			text:		toolTipText(model.action, model.type, model.associated_datafile, "commonMouseArea")
			visible:	rectTitleAndDescripton.mainHovered
			font:		jaspTheme.font
			background:		Rectangle { color: jaspTheme.tooltipBackgroundColor; radius: jaspTheme.borderRadius }
		}

	}

	Rectangle
	{
		id: rectDescription

		height:				visible ? Math.max(40,textDescription.contentHeight) + 30 : 1
		anchors.left:		parent.left
		anchors.right:		parent.right
		anchors.top:		rectTitle.bottom
		anchors.margins:	visible ? 1 : 0
		radius:				jaspTheme.borderRadius

		color:				rectTitleAndDescripton.color//allHovered ? jaspTheme.buttonColorHovered : jaspTheme.buttonColor
		visible:			model.description !== "" && !compact

		Text
		{
			id:	textDescription

			anchors
			{
				left:			parent.left
				right:			parent.right
				top:			parent.top
				leftMargin:		10 * preferencesModel.uiScale
				rightMargin:	10 * preferencesModel.uiScale
				topMargin:		10 * preferencesModel.uiScale
			}

			horizontalAlignment:	Text.AlignJustify
			wrapMode:				Text.WordWrap
			font:					jaspTheme.font
			color:					jaspTheme.textEnabled
			textFormat:				Text.StyledText
			text:					model.description
		}

		MouseArea
		{
			id:					descriptionMouseArea
			anchors.fill:		parent
			hoverEnabled:		true
			onClicked:			rectTitleAndDescripton.openStuff(model)
			onDoubleClicked:	{}
			cursorShape:		Qt.PointingHandCursor
		}
	}

	function toolTipText(action, type, associated_datafile, mousearea)
	{
		if (action === "sync")
			return qsTr("Synchronize with this Data File");

		//model type: JASP = 0, CSV = 1, SPSS = 2, Folder = 3, Other = 4, NoOfTypes = 5

		if (type === 3)
			return qsTr("Navigate to folder")

		if ( (associated_datafile === "" && type === 0) || (associated_datafile !== "" && mousearea === "commonMouseArea") )
			return qsTr("Open JASP file")

		return qsTr("Open data file")

	}
}
