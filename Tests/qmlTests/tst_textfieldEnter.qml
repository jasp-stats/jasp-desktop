import QtQuick
import QtTest
import JASP.Controls
import JASP

TestCase
{
	name:			"TestTextfieldEnter"
	when:			windowShown

	property alias form: jaspForm

	SignalSpy { id: formSpy;		target: jaspForm;		signalName: "formCompletedSignal" }
	SignalSpy { id: textSpy;		target: textField;		signalName: "editingFinished" }

	property int acceptedCount:			0
	property int noMoveAcceptedCount:	0
	SignalSpy { id: noMoveSpy;		target: noMoveField;	signalName: "editingFinished" }
	SignalSpy { id: percentSpy;		target: percentField;	signalName: "editingFinished" }
	SignalSpy { id: unboundSpy;		target: unboundDouble;	signalName: "editingFinished" }

	Form
	{
		id: jaspForm

		TextField
		{
			id:				textField
			label:			"Text"
		}

		TextField
		{
			id:				noMoveField
			label:			"No move"
			moveFocusOnEdit: false
		}

		PercentField
		{
			id:				percentField
			name:			"percentField"
			defaultValue:	95
		}

		PercentField
		{
			id:				nextField
			name:			"nextField"
			defaultValue:	50
		}
	}

	//Outside the Form: isBound() is false, but the validator still rejects the value.
	DoubleField
	{
		id:				unboundDouble
		min:			0
		max:			1
		defaultValue:	0.5
	}

	Component.onCompleted:
	{
		textField.control.accepted.connect(function() { acceptedCount++ })
		noMoveField.control.accepted.connect(function() { noMoveAcceptedCount++ })
	}

	function initTestCase()
	{
		formSpy.wait(3000)
		compare(formSpy.count, 1, "the form should have completed")
	}

	//Type like a user so the validator sees the intermediate input too.
	function typeIn(field, text)
	{
		field.control.forceActiveFocus()
		field.control.selectAll()

		for (var i = 0; i < text.length; i++)
			keyClick(text[i])
	}

	function init()
	{
		textSpy.clear()
		acceptedCount = 0
		noMoveAcceptedCount = 0
		noMoveSpy.clear()
		percentSpy.clear()
		unboundSpy.clear()
	}

	function test_1_plainTextFieldEnterFinishes()
	{
		typeIn(textField, "hello")
		compare(textField.displayValue, "hello")

		keyClick(Qt.Key_Return)

		compare(textSpy.count, 1, "Enter must finish a plain/unbound TextField")
		compare(acceptedCount, 1, "Enter must still emit the inner QTC.TextField's accepted() signal")
	}

	function test_2_plainTextFieldEnterFinishesWithoutMovingFocus()
	{
		typeIn(noMoveField, "abc")
		compare(noMoveField.displayValue, "abc")

		keyClick(Qt.Key_Return)

		compare(noMoveSpy.count, 1, "Enter must finish even when moveFocusOnEdit is false")
		compare(noMoveField.control.activeFocus, true, "the field keeps the focus in that case")
		compare(noMoveAcceptedCount, 1, "accepted() must still be emitted when focus does not move")
	}

	function test_3_boundValidEnterFinishesAndCommits()
	{
		typeIn(percentField, "42")
		compare(percentField.control.acceptableInput, true)

		keyClick(Qt.Key_Return)

		compare(percentSpy.count, 1, "Enter must finish a valid bound field")
		compare(percentField.hasError, false)
		compare(percentField.boundJson(), 0.42, "the valid value must be committed")
	}

	function test_4_boundInvalidEnterShowsErrorAndKeepsFocus()
	{
		//Establish a known last valid value first.
		typeIn(percentField, "42")
		keyClick(Qt.Key_Return)
		compare(percentField.boundJson(), 0.42)

		percentSpy.clear()

		typeIn(percentField, "999")
		compare(percentField.control.acceptableInput, false)

		keyClick(Qt.Key_Return)

		compare(percentField.hasError, true, "Enter must check an invalid value and show the error")
		compare(percentField.control.activeFocus, true, "an invalid value keeps the focus")
		compare(percentField.boundJson(), 0.42, "an invalid value must not be committed")
		compare(percentSpy.count, 0, "editingFinished must not be emitted for an invalid value")

		//Leaving the field afterwards restores the last valid value (existing behaviour).
		nextField.control.forceActiveFocus()
		compare(percentField.boundJson(), 0.42, "blur restores the last valid value")
	}

	function test_5_unboundInvalidEnterDoesNotFinishOrMoveFocus()
	{
		typeIn(unboundDouble, "5")
		compare(unboundDouble.control.acceptableInput, false)

		keyClick(Qt.Key_Return)

		compare(unboundSpy.count, 0, "an invalid unbound value must not finish editing")
		compare(unboundDouble.control.activeFocus, true, "an invalid unbound value keeps the focus")
		compare(unboundDouble.displayValue, "5", "an invalid unbound value must not be rewritten")
	}
}
