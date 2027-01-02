import QtQuick
import QtQuick.Controls
import JASP.Controls		as JaspControls
import QtQml.Models

Image
{
	id:			colIsComputed
	objectName:	"computedColumnIcon"

	width:		columnIsComputed ? headerRoot.__iconDim : 0
	height:		headerRoot.__iconDim
	visible:	columnIsComputed

	source:		columnError.length > 0 ? jaspTheme.iconPath + "/error.png" : columnIsInvalidated ? "" : jaspTheme.iconPath + "/computed.png"
	sourceSize {	width:	headerRoot.__iconDim * 2
					height:	headerRoot.__iconDim * 2 }
	
	
	LoadingIndicator
	{
		id:				colIsInvalidated
		objectName:		"computedColumnSpinner"
		anchors.fill:	parent
		visible:		columnIsInvalidated && columnError.length === 0 // It stays invalidated after an error
	}
}
