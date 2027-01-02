import QtQuick
import QtTest
import JASP.Controls

TestCase
{
	name:		"TestTextfield"
	when:		windowShown

	property alias form: jaspForm

	Form
	{
		id: jaspForm

		TextField
		{
			id:						textField
		}

		TextField
		{
			id:						unboundField	//As in the windows of JASP itself
			isBound:				false
			moveFocusOnEdit:		false
		}

		TextField
		{
			id:						plainField
			isBound:				false
			moveFocusOnEdit:		false
			inputType:				"text"
		}
	}

	function test_displayValue()
	{
		textField.value =					"Hallo wereld!"
		compare(textField.boundJson(),	"Hallo wereld!");
	}

	function test_otherValue()
	{
		textField.value =				"Iets anders!";
		compare(textField.boundJson(),  "Iets anders!");
	}

	function test_enterInUnboundField()
	{
		unboundField.value = "before"
		unboundField.control.forceActiveFocus()
		unboundField.control.text = "after"
		keyClick(Qt.Key_Return)
		compare(unboundField.value, "after")
	}

	function test_textKeepsNumberAsTyped()
	{
		for(const typed of [".05", "0.050", "1e5", "007"])
		{
			plainField.control.forceActiveFocus()
			plainField.control.text = typed
			keyClick(Qt.Key_Return)
			compare(plainField.displayValue, typed)
			compare(plainField.value, typed)
		}
	}
}
