import QtQuick
import QtQuick.Window
import QtQuick.Controls

import JASP.Controls
import JASP

FocusScope
{
	id: __JASPDataViewRoot

	//The column a Go-to just jumped to; its header stays highlighted until the next navigation
	property int gotoColumn: -1
				property alias view:					theView
				property alias model:					theView.model
				property alias selection:				theView.selection
				property string toolTip:				""
				property alias cursorShape:				wheelCatcher.cursorShape
				property alias mouseArea:				wheelCatcher
				property alias isMainDataViewer:		theView.mainData
	readonly	property alias editCoordinates:			theView.editCoordinates

				property alias itemDelegate:			theView.itemDelegate
				property alias rowNumberDelegate:		theView.rowNumberDelegate
				property alias columnHeaderDelegate:	theView.columnHeaderDelegate
				property alias leftTopCornerItem:		theView.leftTopCornerItem
				property alias extraColumnItem:			theView.extraColumnItem
				property alias editDelegate:			theView.editDelegate
				property alias cacheItems:				theView.cacheItems
				property alias maxColWidth:				theView.maxColWidth
				property alias expandDataSet:			theView.expandDataSet

				property alias itemHorizontalPadding:	theView.itemHorizontalPadding
				property alias itemVerticalPadding:		theView.itemVerticalPadding
	readonly	property alias rowNumberWidth:			theView.rowNumberWidth
	readonly	property alias headerHeight:			theView.headerHeight

				property alias contentX:				myFlickable.contentX
				property alias contentY:				myFlickable.contentY
	readonly	property alias contentWidth:			myFlickable.contentWidth
	readonly	property alias contentHeight:			myFlickable.contentHeight
	readonly	property alias contentX0:				myFlickable.contentX
	readonly	property alias contentY0:				myFlickable.contentY
	readonly	property real  contentX1:				contentX + myFlickable.width
	readonly	property real  contentY1:				contentY + myFlickable.height

	readonly	property alias verticalScrollWidth:		vertiScroller.width
	readonly	property alias horizontalScrollHeight:	horiScroller.height
	
				property alias horiScroller:			horiScroller
				property alias vertiScroller:			vertiScroller

	readonly	property real  flickableWidth:			myFlickable.width
	readonly	property real  flickableHeight:			myFlickable.height

				property real  contentFlickSize:		100


    signal doubleClicked()
	
	function budgeUp()		{ if(myFlickable.contentY0 > 0)							myFlickable.contentY = Math.max(0,												myFlickable.contentY - contentFlickSize) }
	function budgeDown()	{ if(myFlickable.contentY1 < myFlickable.contentHeight)	myFlickable.contentY = Math.min(myFlickable.contentHeight - myFlickable.height,	myFlickable.contentY + contentFlickSize) }
	function budgeLeft()	{ if(myFlickable.contentX0 > 0)							myFlickable.contentX = Math.max(0,												myFlickable.contentX - contentFlickSize) }
	function budgeRight()	{ if(myFlickable.contentX1 < myFlickable.contentWidth)	myFlickable.contentX = Math.min(myFlickable.contentWidth  - myFlickable.width,	myFlickable.contentX + contentFlickSize) }
	
	
	function budgePageUp()		{ if(myFlickable.contentY0 > 0)							myFlickable.contentY = Math.max(0,												myFlickable.contentY0 - myFlickable.height) }
	function budgePageDown()	{ if(myFlickable.contentY1 < myFlickable.contentHeight)	myFlickable.contentY = Math.min(myFlickable.contentHeight - myFlickable.height,	myFlickable.contentY0 + myFlickable.height) }

	//Scrolls so that the rect (in content coordinates) is fully visible, keeping the row/column headers clear.
	//The DataSetView emits this after keyboard navigation and when the in-cell editor opens.
	function ensureRectVisible(x, y, w, h)
	{
		var x0 = x,
			x1 = x + w,
			y0 = y,
			y1 = y + h;

		if		( x1 > contentX1 )					myFlickable.contentX = Math.max(rowNumberWidth, x1 - myFlickable.width);
		else if	( x0 < contentX0 + rowNumberWidth)	myFlickable.contentX = Math.max(0,				x0 - rowNumberWidth);
		if		( y1 > contentY1)					myFlickable.contentY = Math.max(headerHeight,	y1 - myFlickable.height);
		else if	( y0 < contentY0 + headerHeight)	myFlickable.contentY = Math.max(0,				y0 - headerHeight);
	}
	
	Flickable
	{
		id:					myFlickable
		z:					-1
		clip:				true

		anchors.top:		parent.top
		anchors.left:		parent.left
		anchors.right:		vertiScroller.left
		anchors.bottom:		horiScroller.top
		
		contentHeight:		theView.height
		contentWidth:		theView.width
		
		onFlickStarted:		if(!theView.activeFocus)
								theView.forceActiveFocus()


		DataSetView
		{
			z:			-10
			id:			theView
			model:		null
			focus:		true //the view owns the keyboard: all navigation/editing keys are handled in C++ (DataSetViewBase)

			/* voor Item
			x:			-myFlickable.contentX
			y:			-myFlickable.contentY
			viewportX:	 myFlickable.contentX
			viewportY:	 myFlickable.contentY
			viewportW:	 myFlickable.width	//myFlickable.visibleArea.widthRatio  * width
			viewportH:	 myFlickable.height	//myFlickable.visibleArea.heightRatio * height
			*/

			viewportX:	myFlickable.contentX
			viewportY:	myFlickable.contentY
			viewportW:	Math.min(myFlickable.width,		myFlickable.visibleArea.widthRatio  * width	)
			viewportH:	Math.min(myFlickable.height,	myFlickable.visibleArea.heightRatio * height)

			onSelectionBudgesUp:	__JASPDataViewRoot.budgeUp()
			onSelectionBudgesDown:	__JASPDataViewRoot.budgeDown()
			onSelectionBudgesLeft:	__JASPDataViewRoot.budgeLeft()
			onSelectionBudgesRight:	__JASPDataViewRoot.budgeRight()
			onEnsureRectVisible:	(x, y, w, h) => __JASPDataViewRoot.ensureRectVisible(x, y, w, h)
		}
	}

	MouseArea
	{
		id:					wheelCatcher
		anchors.fill:		myFlickable
        acceptedButtons:	Qt.LeftButton
		cursorShape:		Qt.PointingHandCursor
        z:					-1000
        onDoubleClicked:    __JASPDataViewRoot.doubleClicked()
		onPressed:			(event) => {
			theView.forceActiveFocus()
			event.accepted = false;
		} 
	}

	JASPScrollBar
	{
		id:				vertiScroller;
		flickable:		myFlickable
		anchors.top:	parent.top
		anchors.right:	parent.right
		anchors.bottom: horiScroller.top
		bigBar:			true
	}

	JASPScrollBar
	{
		id:				horiScroller;
		flickable:		myFlickable
		vertical:		false
		anchors.left:	parent.left
		anchors.right:	vertiScroller.left
		anchors.bottom: parent.bottom
		bigBar:			true
	}
}
