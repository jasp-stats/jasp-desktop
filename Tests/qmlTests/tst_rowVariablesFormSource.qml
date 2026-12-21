import QtTest
import QtQuick
import JASP
import JASP.Controls

// A VariablesForm inside a TabView row whose available list takes its variables from lists of the main form
// (jaspProcess' Hayes configuration: InputModelNumber.qml). When the options are parsed (R syntax, jaspSyntax/jaspTools),
// the assigned lists of the row must keep their parsed variables, also when the lists of the main form are bound after
// the TabView (INTERNAL-jasp#3501: modelNumberIndependent came back "" and modelNumberMediators empty).
//
// Fixture (Tests/testqml.cpp): TestInts (ordinal), TestLetters (nominal), TestDoubles (scale), TestNominal (nominal).
Item
{
	width:	1000
	height:	1200

	property alias form: rowSourceForm

	Form
	{
		id:		rowSourceForm
		width:	800

		VariablesForm
		{
			AvailableVariablesList	{ name: "allVariables" }
			AssignedVariablesList	{ name: "covariates";	allowedColumns: ["scale", "ordinal"] }
			AssignedVariablesList	{ name: "factors";		allowedColumns: ["nominal"] }
		}

		TabView
		{
			name:			"processModels"
			newItemName:	"Model 1"
			optionKey:		"name"

			content: Group
			{
				VariablesForm
				{
					AvailableVariablesList	{ name: "allAssignedVars";			source: ["covariates", "factors"] }
					AssignedVariablesList	{ name: "modelNumberIndependent";	singleVariable: true }
					AssignedVariablesList	{ name: "modelNumberMediators";		allowedColumns: ["scale"] }
				}
			}
		}
	}

	TestCase
	{
		name: "TestRowVariablesFormSource"

		SignalSpy { id: spyLoader; target: rowSourceForm; signalName: "formCompletedSignal" }

		function initTestCase()
		{
			spyLoader.wait(3000)
			compare(spyLoader.count, 1, "The form should have completed")
		}

		function test_parsedRowVariablesSurviveTheirSource()
		{
			var result = JSON.parse(rowSourceForm.parseOptionsToJson(JSON.stringify({
				covariates:		["TestInts", "TestDoubles"],
				factors:		["TestLetters"],
				processModels:	[{ name: "Model 1", modelNumberIndependent: "TestInts", modelNumberMediators: ["TestDoubles"] }]
			})))

			verify(result.ok, "the options must parse: " + result.error)
			compare(result.options.processModels.length, 1)
			const model = result.options.processModels[0]
			verify(String(JSON.stringify(model.modelNumberIndependent)).indexOf("TestInts") >= 0,		"the independent keeps its parsed variable: " + JSON.stringify(model.modelNumberIndependent))
			verify(String(JSON.stringify(model.modelNumberMediators)).indexOf("TestDoubles") >= 0,		"the mediators keep their parsed variable: " + JSON.stringify(model.modelNumberMediators))
		}
	}
}
