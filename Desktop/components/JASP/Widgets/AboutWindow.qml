import QtQuick
import QtQuick.Window
import JASP.Widgets
import JASP.Controls
import QtQuick.Controls as QC

WavyWindow
{
	id:				aboutWindow

	visible:				aboutModel.visible
	onVisibleChanged:		
	{
		if(visible)
			_info = "-------- Application Info --------\n"		+
					"JASP Version: "	+ aboutModel.version	+ "\n" +
					"Build Branch: "	+ aboutModel.branch		+ "\n" +
					"Build Date: "		+ aboutModel.buildDate	+ "\n" +
					"Last Commit: "		+ aboutModel.commit		+ "\n\n" +
					aboutModel.systemInfo
		
		aboutModel.visible = visible
		
	}
	onCloseModel:
	{
		aboutModel.visible = false
		aboutWindow.close()
	}

	title:					qsTr("About JASP")
	width:					Math.min(600 * preferencesModel.uiScale, Screen.desktopAvailableWidth)
	height:					Math.min(600 * preferencesModel.uiScale, Screen.desktopAvailableHeight) //If bigger than screenheight weird jumping behaviour observed by Rens
	property string _info:	"Only look this up when visible!"


	property int labelwidth:	10 + Math.max(	jaspVersionLabel.implicitWidth,
												buildDateLabel	.implicitWidth,
												sourceLabel		.implicitWidth,
												downloadLabel	.implicitWidth,
												citationLabel	.implicitWidth)

	Column
	{
		spacing:					10 * preferencesModel.uiScale
		anchors.horizontalCenter:	parent.horizontalCenter
		width:						labelwidth * 5
		
		Text 
		{ 
			text:					aboutModel.copyrightMessage
			color:					jaspTheme.textEnabled
			font:					jaspTheme.fontGroupTitle
		//	font.bold:				true
		//	font.pixelSize:			jaspTheme.fontGroupTitle.pixelSize
			width:					parent.width
			horizontalAlignment:	Text.AlignHCenter	
		}
		
		Column
		{
			spacing:					5 * preferencesModel.uiScale
			anchors.horizontalCenter:	parent.horizontalCenter
			width:						labelwidth * 4
	
			Row
			{
				Label { text: "<b>" + qsTr("Version:") + "</b>";		color: labelcolor; width: aboutWindow.labelwidth; id: jaspVersionLabel }
				Text	 { text: aboutModel.version;	color: jaspTheme.textEnabled											}
			}
		
			Row
			{
				Label { text: "<b>" + qsTr("Built on:") + "</b>";		color: labelcolor; width: aboutWindow.labelwidth; id: buildDateLabel	}
				Text	 { text: aboutModel.buildDate;	color: jaspTheme.textEnabled											}
			}
		
			Row
			{
				visible:				mainWindow.externalLinksEnabled
				Label { text: "<b>" + qsTr("Source:") + "</b>";		color: labelcolor; width: aboutWindow.labelwidth; id: sourceLabel		}
				Text
				{
					text:		"<u>" + qsTr("Access the sources here") + "</u>"
					color:		jaspTheme.blue
					activeFocusOnTab:	visible

					Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(aboutModel.commitUrl)
					Keys.onEnterPressed:		Qt.openUrlExternally(aboutModel.commitUrl)
					Keys.onSpacePressed:		Qt.openUrlExternally(aboutModel.commitUrl)

					Accessible.role:			Accessible.Link
					Accessible.name:			qsTr("Access the sources here")
					Accessible.onPressAction:	Qt.openUrlExternally(aboutModel.commitUrl)

					MouseArea
					{
						id:				mouseAreaSources
						anchors.fill:	parent
						onClicked:		Qt.openUrlExternally(aboutModel.commitUrl)
						cursorShape:	Qt.PointingHandCursor
					}
				}
			}
		
			Row
			{
				visible:				!PRO && mainWindow.externalLinksEnabled
				Label { text: "<b>" + qsTr("Download:") + "</b>";	color:	labelcolor; width: aboutWindow.labelwidth; id:	downloadLabel	}
				Text
				{
					text:			"<u>" + aboutModel.downloadUrl + "</u>"
					color:			jaspTheme.blue
					activeFocusOnTab:	visible

					Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(aboutModel.downloadUrl)
					Keys.onEnterPressed:		Qt.openUrlExternally(aboutModel.downloadUrl)
					Keys.onSpacePressed:		Qt.openUrlExternally(aboutModel.downloadUrl)

					Accessible.role:			Accessible.Link
					Accessible.name:			aboutModel.downloadUrl
					Accessible.onPressAction:	Qt.openUrlExternally(aboutModel.downloadUrl)

					MouseArea
					{
						id:				mouseAreaDownload
						anchors.fill:	parent
						onClicked:		Qt.openUrlExternally(aboutModel.downloadUrl)
						cursorShape:	Qt.PointingHandCursor
		
					}
				}
			}
		
			Row
			{
				width:				parent.width
		
				Label
				{
					id:				citationLabel
					width:			aboutWindow.labelwidth
					text:			"<b>" + qsTr("Citation:") + "</b>"
					color:			labelcolor
				}
		
				Column
				{
					width:			parent.width - x
		
					QC.TextArea
					{
						id:				citationText
						textFormat:		Text.StyledText
						text:			aboutModel.citation
						color:			jaspTheme.textEnabled
						leftPadding:	0
						topPadding:		0
						bottomPadding:	0
						wrapMode:		TextEdit.Wrap
						font:			jaspTheme.fontCode
						width:			parent.width
						
						selectByMouse:	true
						readOnly:		true
						
						onPressed:		(event)=>{ if (event.button === Qt.RightButton)	contextMenu.popup() }
		
					
						QC.Menu
						{
							id:		contextMenu
							width:	120
		
							QC.Action { text: qsTr("Select All");		onTriggered: citationText.selectAll();	}
							QC.Action { text: qsTr("Copy Selection");	onTriggered: citationText.copy();		} //citationText.deselect(); is not really necessary right?
						}
					}
		
					Text
					{
						visible:			!PRO && mainWindow.externalLinksEnabled
						text:			"<u>" + qsTr("BibTeX") + "</u>"
						color:			jaspTheme.blue
						activeFocusOnTab:	visible

						Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(aboutModel.citationUrl)
						Keys.onEnterPressed:		Qt.openUrlExternally(aboutModel.citationUrl)
						Keys.onSpacePressed:		Qt.openUrlExternally(aboutModel.citationUrl)

						Accessible.role:			Accessible.Link
						Accessible.name:			qsTr("BibTeX")
						Accessible.onPressAction:	Qt.openUrlExternally(aboutModel.citationUrl)

						MouseArea
						{
							id:				mouseAreaBibTex
							anchors.fill:	parent
							onClicked:		Qt.openUrlExternally(aboutModel.citationUrl)
							cursorShape:	Qt.PointingHandCursor
						}
					}
				}
			}

			Row
			{
				width:                      parent.width
				anchors.horizontalCenter:   parent.horizontalCenter

				Rectangle
				{
					id:					debugInfoButton
					z:                  15
					color:				closebuttoncolor
					radius:				5 * preferencesModel.uiScale
					height:				25 * preferencesModel.uiScale
					width:				parent.width
					activeFocusOnTab:	true

					function copyDebugInfo()
					{
						resultsJsInterface.pushToClipboard("text/plain", _info, "")
						debugInfoButton.color = jaspTheme.grayDarker
						copyInfoText.clicked = true
						changeButtonColorTimer.start()
					}

					Keys.onReturnPressed:	(event)=>	debugInfoButton.copyDebugInfo()
					Keys.onEnterPressed:	debugInfoButton.copyDebugInfo()
					Keys.onSpacePressed:	debugInfoButton.copyDebugInfo()

					Accessible.role:			Accessible.Button
					Accessible.name:			copyInfoText.text
					Accessible.onPressAction:	debugInfoButton.copyDebugInfo()

					Text
					{
						id:                     copyInfoText
						anchors.centerIn:		parent
						text:					clicked ? qsTr("Copied to clipboard") : qsTr("Copy debug information")
						color:					jaspTheme.white
						horizontalAlignment:	Text.AlignHCenter
						verticalAlignment:		Text.AlignVCenter

						property bool clicked:  false
					}

					MouseArea
					{
						anchors.fill:			parent
						cursorShape:			Qt.PointingHandCursor
						focus:					true

						onClicked:	(event) => debugInfoButton.copyDebugInfo()

						Timer
						{
							id:				changeButtonColorTimer
							interval:		1000
							onTriggered:
							{
								debugInfoButton.color = closebuttoncolor
								copyInfoText.clicked = false
							}
						}
					}
				}
			}
		}

		Text
		{
			id:						warrantyText
			text:					aboutModel.warranty
			textFormat:				Text.StyledText
			opacity:				0.5
			color:					jaspTheme.textEnabled
			wrapMode:				Text.WrapAtWordBoundaryOrAnywhere
			width:					parent.width
			horizontalAlignment:	Text.AlignHCenter
		}

		Text
		{
			id:					openSourceText
			visible:			mainWindow.externalLinksEnabled
			text:				"<u>" + qsTr("Open Source Components") + "</u>"
			color:					jaspTheme.blue
			wrapMode:				Text.WrapAtWordBoundaryOrAnywhere
			width:					parent.width
			horizontalAlignment:	Text.AlignHCenter
			activeFocusOnTab:		visible

			Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(aboutModel.openSourceUrl)
			Keys.onEnterPressed:		Qt.openUrlExternally(aboutModel.openSourceUrl)
			Keys.onSpacePressed:		Qt.openUrlExternally(aboutModel.openSourceUrl)

			Accessible.role:			Accessible.Link
			Accessible.name:			qsTr("Open Source Components")
			Accessible.onPressAction:	Qt.openUrlExternally(aboutModel.openSourceUrl)

			MouseArea
			{
				id:				mouseAreaOpenSource
				anchors.fill:	parent
				onClicked:		Qt.openUrlExternally(aboutModel.openSourceUrl)
				cursorShape:	Qt.PointingHandCursor
			}
		}
	}
}

