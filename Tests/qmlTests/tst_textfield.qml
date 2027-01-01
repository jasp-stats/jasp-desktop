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
}
