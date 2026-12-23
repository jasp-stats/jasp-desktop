import QtQuick
import QtQuick.Window
import JASP.Widgets
import JASP.Controls
import QtQuick.Controls as QC

WavyWindow
{
	id:						communityWindow
	title:					qsTr("JASP Community")
	width:					Math.min(1200 * preferencesModel.uiScale, Screen.desktopAvailableWidth)
	height:					Math.min(1200 * preferencesModel.uiScale, Screen.desktopAvailableHeight) //If bigger than screenheight weird jumping behaviour observed by Rens

	visible:				mainWindow.communityVisible
	onVisibleChanged:		mainWindow.communityVisible = visible
	onCloseModel:
	{
		mainWindow.communityVisible = false
		communityWindow.close()
	}
	
	


	Text
	{
		id:				communityText
		textFormat:		Text.RichText
		text:
			qsTr("<h3>Community</h3>
The institutions of higher learning that participate in the JASP community jointly support the maintenance and further development of JASP, therefore providing an invaluable educational service to their own students and to those of other institutions worldwide.

If your institution is not yet part of the JASP community, you can <a href=\"%1\">suggest that they join</a>.
Below the educators that helped make this release possible:

<i><b>Gold Educators:</b></i>
%2
                 
<i><b>Silver Educators:</b></i>
%3

<i><b>Bronze Educators:</b></i>
%4

<a href=\"%6\">Click here for the current list of educators</a>
")
.arg(mainWindow.commHowToSupport)
.arg(mainWindow.commGold)
.arg(mainWindow.commSilver)
.arg(mainWindow.commBronze)
.arg(mainWindow.commUrlMembers)
.replace(/&/g, "&amp;").replace(/\n/g, "<br>")
        
		color:					jaspTheme.textEnabled
		linkColor:				jaspTheme.jaspBlue
		leftPadding:			0
		topPadding:				0
		bottomPadding:			0
		wrapMode:				TextEdit.Wrap
		font.family:			jaspTheme.font
		font.pixelSize:			16 * jaspTheme.uiScale
		width:					parent.width
		horizontalAlignment:	Qt.AlignHCenter

		//selectByMouse:	true
		//readOnly:		true

		onLinkActivated:	(link)=> Qt.openUrlExternally(link)

		//The text itself handles link activation through onLinkActivated above: a covering MouseArea
		//would steal hover/clicks from the Text (and linkHovered is a signal, always truthy).

		MouseArea
		{
			id:					cursorShower
			acceptedButtons:	Qt.NoButton
			hoverEnabled:		true
			anchors.fill:		parent

			cursorShape:		!containsMouse || communityText.linkAt(mouseX, mouseY) === "" ? Qt.ArrowCursor : Qt.PointingHandCursor
		}
	}

}

