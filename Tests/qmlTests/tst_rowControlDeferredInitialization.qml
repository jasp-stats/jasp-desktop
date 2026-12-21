import QtTest
import QtQuick
import JASP.Controls

// A row control whose sources are not initialized yet when the form is set up waits for them (JASPControl::setInitialized
// connects to initializedChanged of its dependencies). That waiting initialization must be dropped once the control
// gets a value: otherwise, when the options are parsed (R syntax, jaspSyntax), the sources that are bound after the
// TabView emit initializedChanged again, and the old request rebinds the DropDown with its default, losing the value
// that was just parsed (jaspJags customInference: parameter "mu" became "").
// The layout is that of the JAGS form: the DropDown takes its values from an assigned list, whose available list
// takes the parameters of a JAGS model.
Item
{
	width:	1000
	height:	800

	property alias form: jaspForm

	Form
	{
		id:		jaspForm
		width:	800

		TabView
		{
			id:				tabs
			name:			"customPlots"
			newItemName:	"Plot 1"
			optionKey:		"name"

			content: Group
			{
				DropDown
				{
					name:			"parameter"
					label:			"Parameter"
					source:			["shownParameters"]
					addEmptyValue:	true
				}
			}
		}

		JAGSTextArea { name: "model"; text: "model{\n\n}" }

		VariablesForm
		{
			AvailableVariablesList	{ name: "allParameters"; source: [{ name: "model" }] }
			AssignedVariablesList	{ name: "shownParameters" }
		}
	}

	TestCase
	{
		name:	"TestRowControlDeferredInitialization"

		SignalSpy { id: spyLoader; target: jaspForm; signalName: "formCompletedSignal" }

		function initTestCase()
		{
			spyLoader.wait(3000)
			compare(spyLoader.count, 1, "The form should have completed")
		}

		function test_parsedRowValueSurvivesTheLaterBindOfItsSource()
		{
			// The first parse is the one that matters: later parses find the values of the previous one already in place.
			var result = JSON.parse(jaspForm.parseOptionsToJson(JSON.stringify({
				model:				{ model: "model{\n mu ~ dnorm(0, 1)\n tau ~ dgamma(1, 1)\n}", modelOriginal: "model{\n mu ~ dnorm(0, 1)\n tau ~ dgamma(1, 1)\n}", columns: [], parameters: ["mu", "tau"] },
				shownParameters:	["mu", "tau"],
				customPlots:		[{ name: "Plot 1", parameter: "tau" }]
			})))

			verify(result.ok, "the options must parse: " + result.error)
			compare(result.options.customPlots.length,				1)
			compare(String(result.options.customPlots[0].parameter),	"tau",	"the row DropDown keeps the parsed value, it is not reset by the initialization that waited for its source")
		}
	}
}
