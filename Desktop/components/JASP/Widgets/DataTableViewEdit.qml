import QtQuick
import QtQuick.Controls
import JASP.Controls		as JaspControls
import QtQml.Models


Item
{
	id:							editItemRoot
	z:							10
	onVisibleChanged:			{ isEditing = false; keyPressed = false }
	property bool isEditing:	false
	property bool keyPressed:	false
	property alias text:		editItem.text
	property alias cursorPosition: editItem.cursorPosition

	function focusEditor() { editItem.forceActiveFocus() }

	Accessible.role:		Accessible.Cell
	Accessible.name:		qsTr("Row %1, Col %2: %3 (editing)")
								.arg(rowIndex + 1)
								.arg(columnName || columnIndex + 1)
								.arg(itemTextEdit || "")
	Accessible.description:	qsTr("Editing data cell at row %1, column %2")
								.arg(rowIndex + 1)
								.arg(columnName || columnIndex + 1)

	TextInput
	{
		id:						editItem
		text:					itemTextEdit
		color:					itemActive ? jaspTheme.textEnabled : jaspTheme.textDisabled
		font:					jaspTheme.font
		clip:					true
		verticalAlignment:		Text.AlignVCenter
		onEditingFinished:		dataviewer.commitEdit(rowIndex, columnIndex, editItem.text);
		readOnly:				!itemEditable
		onTextChanged:			isEditing = keyPressed // The text is changed when the edit item is made visible, so we have to wait that a key is pressed before setting the isEditing to true

		anchors.fill:			parent
		z:						10

		Accessible.role:		Accessible.EditableText
		Accessible.focusable:	true
		Accessible.name:		qsTr("Edit cell value")

		//While editing, the cell editor owns these keys: application-wide shortcuts (Ctrl+Z, Home -> file menu, ...)
		//must not fire on top of the text editing. Everything not listed here (Ctrl+S, Ctrl+O, ...) stays with the app.
		//This list is the editor-side half of DataSetViewBase::acceptsKey (QMLComponents/datasetviewbase.cpp):
		//the grid claims the same keys while IT has focus, so keep the two lists in sync when moving keys.
		Keys.onShortcutOverride: (event) =>
		{
			switch(event.key)
			{
			case Qt.Key_Z:
			case Qt.Key_Y:
			case Qt.Key_Up:
			case Qt.Key_Down:
			case Qt.Key_Left:
			case Qt.Key_Right:
			case Qt.Key_Return:
			case Qt.Key_Enter:
			case Qt.Key_Tab:
			case Qt.Key_Backtab:
			case Qt.Key_Escape:
			case Qt.Key_F2:
			case Qt.Key_F3:	//find next/prev belongs to the grid and the find bar, never under the open editor
			case Qt.Key_PageUp:
			case Qt.Key_PageDown:
			case Qt.Key_Home:
			case Qt.Key_End:
			case Qt.Key_Delete:		//while editing these edit the text: no app shortcut (like clear-cells) may take them
			case Qt.Key_Backspace:
				event.accepted = true;
				break;
			}
		}

		Keys.onPressed: (event) =>
		{
			keyPressed = true

			var controlPressed	= Boolean(event.modifiers & Qt.ControlModifier);
			var shiftPressed	= Boolean(event.modifiers & Qt.ShiftModifier  );

			switch(event.key)
			{
			case Qt.Key_C:
				if(controlPressed)
				{
					if(editItem.activeFocus && editItem.selectedText !== "")
						editItem.copy();
					else
						dataviewer.copy(Qt.point(columnIndex, rowIndex));
					event.accepted = true;
				}
				break;

			case Qt.Key_X:
				if(controlPressed)
				{
					if(editItem.activeFocus && editItem.selectedText !== "")
						editItem.cut();
					else
						dataviewer.cut(Qt.point(columnIndex, rowIndex));
					event.accepted = true;
				}
				break;

			case Qt.Key_V:
				if(controlPressed)
				{
					if(editItem.activeFocus && !dataviewer.clipBoardPasteIsCells())
						editItem.paste();
					else
						dataviewer.paste(Qt.point(columnIndex, rowIndex));
					event.accepted = true;
				}
				break;

			case Qt.Key_A:
				if(controlPressed)
				{
					if(editItem.selectedText !== editItem.text)
						editItem.selectAll();
					else
						dataviewer.selectAll();
					event.accepted = true;
				}
				break;

			case Qt.Key_Z:
				if(controlPressed)
				{
					event.accepted = true;
					if(shiftPressed)
					{
						if(editItem.activeFocus && editItem.canRedo)	editItem.redo();
						else											dataviewer.redo();
					}
					else
					{
						if(editItem.activeFocus && editItem.canUndo)	editItem.undo();
						else											dataviewer.undo();
					}
				}
				break;

			case Qt.Key_Y:
				if(controlPressed && !shiftPressed)
				{
					if(editItem.activeFocus && editItem.canRedo)	editItem.redo();
					else											dataviewer.redo();
					event.accepted = true;
				}
				break;

			//Navigation keys are handled centrally in C++ (DataSetViewBase::handleEditKey):
			//boundary-aware caret movement, commit-and-move, wrap-around, cancel, page moves.
			case Qt.Key_Up:
			case Qt.Key_Down:
			case Qt.Key_Left:
			case Qt.Key_Right:
			case Qt.Key_Return:
			case Qt.Key_Enter:
			case Qt.Key_Tab:
			case Qt.Key_Backtab:
			case Qt.Key_Escape:
			case Qt.Key_F2:
			case Qt.Key_PageUp:
			case Qt.Key_PageDown:
				dataviewer.handleEditKey(event.key, event.modifiers);
				event.accepted = true;
				break;
			}
		}
	}

	Component.onCompleted:	{ focusTimer.start(); }
	Timer
	{
		id:					focusTimer
		interval:			10
		repeat:				false
		onTriggered:
		{
			editItem.forceActiveFocus()
		}
	}

	Rectangle
	{
		id:					highlighter
		objectName:			"editHighlighter"
		color:				jaspTheme.itemHighlight
		z:					-1
		visible:			ribbonModel.dataMode && editItemRoot.isEditing
		border.width:		2
		border.color:		jaspTheme.itemHighlight
		anchors
		{
			fill:			 parent
			topMargin:		-dataTableView.itemVerticalPadding
			leftMargin:		-dataTableView.itemHorizontalPadding
			rightMargin:	-dataTableView.itemHorizontalPadding
			bottomMargin:	-dataTableView.itemVerticalPadding
		}

		MouseArea
		{
			z:					1234
			anchors.fill:		parent
			acceptedButtons:	Qt.RightButton

            onClicked: (mouse) =>
			{
				if(mouse.button === Qt.RightButton)
					dataTableView.showPopupMenu(editItemRoot, mapToGlobal(mouse.x, mouse.y), rowIndex, columnIndex);
			}
		}
	}
}
