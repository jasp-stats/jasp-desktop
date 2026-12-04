import QtTest
import QtQuick
import JASP.Controls

// The ColorPicker is a bound control: its color is the value of its option.
//   . without a loaded value the option is its default: JASP blue, or its defaultValue, or the value set in QML
//   . a loaded value (a reopened JASP file, R syntax, jaspTools) is shown by the control
//   . a color typed by the user, or picked with the color dialog (both set the value of its TextField), is the value of the option
Item
{
	width:	1000
	height:	600

	property alias form: jaspForm

	Form
	{
		id:		jaspForm
		width:	800 // The theme of the QML test engine has no form width

		ColorPicker { id: blueCP;		name: "blueCP" }
		ColorPicker { id: defaultCP;	name: "defaultCP";	defaultValue: "#00ff00" }
		ColorPicker { id: valueCP;		name: "valueCP";	value: "red" }
	}

	TestCase
	{
		name: "TestColorPicker"

		SignalSpy
		{
			id:			spyLoader
			target:		jaspForm
			signalName:	"formCompletedSignal"
		}

		SignalSpy
		{
			id:			spyChanged
			target:		blueCP
			signalName:	"boundValueChanged"
		}

		function initTestCase()
		{
			spyLoader.wait(3000)
			compare(spyLoader.count, 1, "The form should have completed")
		}

		// QML test functions run alphabetically and share this form: every test starts from the defaults
		function resetForm()
		{
			jaspForm.setOptions({ blueCP: "#14a1e3", defaultCP: "#00ff00", valueCP: "red" })
			wait(50)
		}

		function options()
		{
			wait(50) // let queued writes settle
			return JSON.parse(jaspForm.createOptionsJsonAsJson(0))
		}

		function test_defaults()
		{
			resetForm()
			let opts = options()
			compare(opts.blueCP,	"#14a1e3",	"without a value the color is JASP blue, whatever the theme")
			compare(opts.defaultCP,	"#00ff00",	"the defaultValue is the value")
			compare(opts.valueCP,	"red",		"the value set in QML is the value")
		}

		function test_loadedValueIsShown()
		{
			resetForm()
			jaspForm.setOptions({ valueCP: "blue", defaultCP: "#123456" })
			wait(50)
			compare(valueCP.value,				"blue",		"the control shows the loaded value")
			compare(valueCP.textField.value,	"blue",		"so does its text field")
			compare(defaultCP.value,			"#123456",	"also when it has a defaultValue")
			let opts = options()
			compare(opts.valueCP,	"blue",		"the option keeps the loaded value")
			compare(opts.defaultCP,	"#123456",	"the option keeps the loaded value")
		}

		function test_userColorIsTheOption()
		{
			resetForm()
			spyChanged.clear()
			blueCP.textField.value = "purple" // what typing a color, or accepting the color dialog, does
			compare(spyChanged.count,	1,			"a new color is a change of the option: the analysis is run again")
			compare(blueCP.boundJson(),	"purple",	"the bound value follows the color")
			compare(options().blueCP,	"purple",	"the option is the chosen color")
		}
	}
}
