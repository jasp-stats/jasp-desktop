import QtQuick
import QtQuick.Controls
import QtQuick.Layouts
import JASP.Controls		as JaspControls

//The content of the Find bar (DataTableView.qml): one row with the find controls, the replace
//controls to their right (while shown), and the two window buttons pinned all the way to the
//right. It does not know where the bar sits; everything that touches the bar itself (its
//visibility, showReplace) or the grid goes through the dataFindBar / dataTableView properties.
Item
{
	id:					dataFindContent

	property var		dataFindBar			///< the Rectangle hosting this content: visibility and showReplace live there
	property var		dataTableView		///< the DataSetView item: every search and replace goes through its view

	implicitWidth:		dataFindRows.implicitWidth	+ 2 * jaspTheme.generalAnchorMargin
	implicitHeight:		dataFindRows.implicitHeight	+ 2 * jaspTheme.generalAnchorMargin

	focus:				true
	Keys.onEscapePressed: (event) => { dataFindBar.closeFind(); event.accepted = true }

	function openFind()
	{
		dataFindBar.visible = true
		dataFindInput.forceActiveFocus()
		dataFindInput.deselect()								//the previous search text is not selected,
		dataFindInput.cursorPosition = dataFindInput.length		//the cursor waits at its end
		updateMatchCount() //a text that was already there gets its counter back
	}

	function closeFind()
	{
		dataFindBar.visible = false
		dataTableView.view.clearFindMatch()
		dataTableView.view.forceActiveFocus()
	}

	//Debounced on typing: remember the search (for F3/Shift+F3 in the grid) and jump to the
	//first match from the current cell. The counter refreshes through findStateChanged.
	function applySearch()
	{
		dataTableView.view.rememberSearch(dataFindInput.text, dataFindCase.checked, dataFindWholeWords.checked)

		if(dataFindInput.text !== "")
			dataTableView.view.findNext(dataFindInput.text, dataFindCase.checked, dataFindWholeWords.checked)
		else
			updateMatchCount()
	}

	function updateMatchCount()
	{
		if(!dataFindBar.visible)
			return

		var info = dataTableView.view.matchInfo(dataFindInput.text, dataFindCase.checked, dataFindWholeWords.checked)

		if(dataFindInput.text === "")	matchCountText.text = ""
		else if(info.total === 0)		matchCountText.text = qsTr("Not found")
		else if(info.total < 0)			matchCountText.text = qsTr("Too many to count")
		else if(info.current > 0)		matchCountText.text = qsTr("%1 of %2").arg(info.current).arg(info.total)
		else							matchCountText.text = qsTr("%1 matches").arg(info.total)

		matchCountText.notFound = info.total === 0
	}

	Timer
	{
		id:				dataFindDebounce
		interval:		300
		onTriggered:	dataFindContent.applySearch()
	}

	Connections
	{
		target: dataTableView.view

		function onFindStateChanged() { dataFindContent.updateMatchCount() }
	}

	RowLayout
	{
		id:					dataFindRows
		anchors.left:		parent.left
		anchors.top:		parent.top
		anchors.margins:	jaspTheme.generalAnchorMargin
		spacing:			jaspTheme.itemPadding

		TextField
		{
			id:					dataFindInput
			placeholderText:	qsTr("Find")
			font:				jaspTheme.font
			color:				jaspTheme.textEnabled
			padding:			0

			background: Rectangle
			{
				color:				jaspTheme.controlBackgroundColor
				border.color:		jaspTheme.buttonBorderColor
				border.width:		1
				radius:				jaspTheme.borderRadius
				implicitWidth:		180 * jaspTheme.uiScale
				implicitHeight:		24 * jaspTheme.uiScale
			}

			onTextChanged:
			{
				replaceReportText.text = ""
				dataFindDebounce.restart()
			}

			//Enter searches immediately (no debounce) and remembers the text, so the grid's F3
			//picks up exactly what was just searched.
			Keys.onReturnPressed:	(event) => { if(text !== "") { dataTableView.view.rememberSearch(text, dataFindCase.checked, dataFindWholeWords.checked); dataTableView.view.findNext(text, dataFindCase.checked, dataFindWholeWords.checked); } event.accepted = true }
			Keys.onEnterPressed:	(event) => { if(text !== "") { dataTableView.view.rememberSearch(text, dataFindCase.checked, dataFindWholeWords.checked); dataTableView.view.findNext(text, dataFindCase.checked, dataFindWholeWords.checked); } event.accepted = true }
		}

		Text
		{
			id:					matchCountText
			property bool notFound: false

			text:		""
			font:		jaspTheme.font
			color:		notFound ? jaspTheme.red : jaspTheme.textEnabled
			visible:	text !== ""
		}

		JaspControls.RectangularButton
		{
			iconSource:	jaspTheme.currentIconPath() + "arrow-up.png"
			toolTip:	qsTr("Find previous (Shift+F3)")
			onClicked:	dataTableView.view.findPrev(dataFindInput.text, dataFindCase.checked, dataFindWholeWords.checked)
		}

		JaspControls.RectangularButton
		{
			iconSource:	jaspTheme.currentIconPath() + "arrow-down.png"
			toolTip:	qsTr("Find next (F3)")
			onClicked:	dataTableView.view.findNext(dataFindInput.text, dataFindCase.checked, dataFindWholeWords.checked)
		}

		JaspControls.CheckBox
		{
			id:					dataFindCase
			text:				qsTr("Match case")

			onCheckedChanged:
			{
				replaceReportText.text = ""
				dataFindDebounce.restart()
			}
		}

		JaspControls.CheckBox
		{
			id:					dataFindWholeWords
			text:				qsTr("Whole words only")

			onCheckedChanged:
			{
				replaceReportText.text = ""
				dataFindDebounce.restart()
			}
		}

		//The replace controls sit to the RIGHT of the find controls, on the same line, so showing
		//them does not cost the grid another strip of height.
		TextField
		{
			id:					dataReplaceInput
			visible:			dataFindBar.showReplace
			placeholderText:	qsTr("Replace with")
			font:				jaspTheme.font
			color:				jaspTheme.textEnabled
			padding:			0

			background: Rectangle
			{
				color:				jaspTheme.controlBackgroundColor
				border.color:		jaspTheme.buttonBorderColor
				border.width:		1
				radius:				jaspTheme.borderRadius
				implicitWidth:		180 * jaspTheme.uiScale
				implicitHeight:		24 * jaspTheme.uiScale
			}

			Keys.onReturnPressed:	(event) => { dataTableView.view.replaceCurrent(dataFindInput.text, text, dataFindCase.checked, dataFindWholeWords.checked); event.accepted = true }
			Keys.onEnterPressed:	(event) => { dataTableView.view.replaceCurrent(dataFindInput.text, text, dataFindCase.checked, dataFindWholeWords.checked); event.accepted = true }
		}

		JaspControls.RectangularButton
		{
			id:			dataFindReplaceButton
			visible:	dataFindBar.showReplace
			text:		qsTr("Replace")
			toolTip:	qsTr("Replace in the current cell and find the next match")
			onClicked:	dataTableView.view.replaceCurrent(dataFindInput.text, dataReplaceInput.text, dataFindCase.checked, dataFindWholeWords.checked)
		}

		JaspControls.RectangularButton
		{
			id:			dataFindReplaceAllButton
			visible:	dataFindBar.showReplace
			text:		qsTr("Replace All")
			toolTip:	qsTr("Replace every match in the shown data as one undoable step")
			onClicked:
			{
				var replaced = dataTableView.view.replaceAll(dataFindInput.text, dataReplaceInput.text, dataFindCase.checked, dataFindWholeWords.checked)
				replaceReportText.text = replaced > 0 ? qsTr("Replaced %1").arg(replaced) : qsTr("Nothing replaced")
			}
		}

		Text
		{
			id:			replaceReportText
			visible:	dataFindBar.showReplace && text !== ""
			text:		""
			font:		jaspTheme.font
			color:		jaspTheme.textEnabled
		}

		//Keeps the two window buttons pinned to the far right, whatever the find and replace
		//controls around them are doing
		Item { Layout.fillWidth: true }

		JaspControls.RectangularButton
		{
			id:			dataFindReplaceToggle
			objectName:	"dataFindReplaceToggle"
			iconSource:	jaspTheme.iconPath + "replace.png" // Icon made by Valueinvestor from https://www.flaticon.com/free-icon/replace_5953676
			toolTip:	dataFindBar.showReplace ? qsTr("Hide replace") : qsTr("Show replace (switches to the data editing mode)")
			onClicked:	dataFindBar.showReplace = !dataFindBar.showReplace
		}

		//Closes the bar: the variables window's collapse chevron, flipped over because the bar
		//hangs UNDER the grid (at 0 degrees the chevron reads "expand", see ComputeDataSetPanel)
		JaspControls.MenuButton
		{
			id:			dataFindClose
			objectName:	"dataFindClose"
			height:		dataFindReplaceToggle.height
			width:		height
			radius:		height
			rotation:	180
			iconSource:	jaspTheme.iconPath + "collapse.png"
			toolTip:	qsTr("Close (Escape)")
			onClicked:	dataFindContent.closeFind()
		}
	}
}
