import QtQuick
import QtQuick.Window
import QtQuick.Controls
import QtWebEngine
import JASP.Widgets
import JASP.Controls

Window
{
	id:					enginesWindow

	Accessible.name:	title

	width:				400 * jaspTheme.uiScale
	height:				Screen.height
	minimumWidth:		200 * preferencesModel.uiScale
	minimumHeight:		minimumWidth
	title:				qsTr("Engines Overview")
	color:				jaspTheme.uiBackground
	visible:			true
	x:					0
	y:					0

	Shortcut { onActivated: enginesWindow.close();				sequences: ["Ctrl+W", Qt.Key_Close];							}


	Connections
	{
		target:			mainWindow
		function		onCloseWindows() { enginesWindow.close(); }
	}


	ListView
	{
		anchors.fill:	parent
		model:			engineSync


		delegate:	Item
		{

			height:			engineState !== "loadingData" ? 150 * jaspTheme.uiScale : 170 * jaspTheme.uiScale
			width:			ListView.view.width

			Rectangle
			{
				color:					jaspTheme.uiBackground
				border.color:			jaspTheme.uiBorder
				border.width:			1
				radius:					jaspTheme.borderRadius * 2

				anchors.fill:			parent
				anchors.margins:		jaspTheme.generalAnchorMargin

				Text
				{
					text:				model.display + "\nState: " + model.engineState + "\nModule: " + model.module + (model.analysisStatus === "NA" ? "" : "\nAnalysis Status: " + model.analysisStatus)
					font.pixelSize:		20 * jaspTheme.uiScale
					font.bold:			true
					anchors
					{
						left:			parent.left
						leftMargin:		jaspTheme.generalAnchorMargin
						verticalCenter: parent.verticalCenter
					}
				}

				ProgressBar
				{
					visible:			model.engineState === "loadingData"
					from:				0
					to:					1
					value:				model.loadingProgress
					height:				jaspTheme.uiScale * 12
					anchors
					{
						left:			parent.left
						right:			parent.right
						bottom:			parent.bottom
						leftMargin:		jaspTheme.generalAnchorMargin
						rightMargin:	jaspTheme.generalAnchorMargin
						bottomMargin:	jaspTheme.generalAnchorMargin
					}
				}

				Rectangle
				{
					height: parent.height * 0.4
					width:	height
					radius: height

					border.color:		jaspTheme.black
					border.width:		6 * jaspTheme.uiScale
					color:				model.idle ? jaspTheme.green : model.analysisStatus !== "NA" ? jaspTheme.jaspBlue : model.idleSoon ? jaspTheme.controlWarningBackgroundColor : jaspTheme.controlWarningTextColor

					anchors
					{
						right:			parent.right
						rightMargin:	jaspTheme.generalAnchorMargin
						verticalCenter:	parent.verticalCenter
					}
			}

			JASPMouseAreaToolTipped
			{
				acceptedButtons:	Qt.MiddleButton | Qt.RightButton

				toolTipText:		qsTr("Right and middle mouse button to kill an engine.")
				anchors.fill:		parent


				onClicked: (mouse) =>
				{
					messages.log("engine pressed " + model.engineState + " #" + model.channel);
					if(mouse.button == Qt.MiddleButton || mouse.button == Qt.RightButton)
					{
						//messages.log("killing!");
						engineSync.stopOrKillEngine(model.channel);
					}
				}
			}

		}
	}
}
}
