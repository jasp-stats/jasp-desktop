import QtTest
import QtQuick
import JASP.Controls

// A list with several columns (the pairs of a paired samples t-test) keeps its terms flattened, but its R syntax
// gives one vector per row: pairs = list(c("TestInts", "TestDoubles"), c("TestDoubles", "TestNominal")),
// never list("TestInts", "TestDoubles", "TestDoubles", "TestNominal"), which R would read as other pairs.
// Fixture (Tests/testqml.cpp): TestInts (ordinal), TestLetters (nominal), TestDoubles (scale), TestNominal (nominal).
Item
{
	width:	1000
	height:	800

	property alias form: jaspForm

	Form
	{
		id:		jaspForm
		width:	800 // The theme of the QML test engine has no form width

		VariablesForm
		{
			AvailableVariablesList		{ name: "allVariablesPairs" }
			AssignedPairsVariablesList	{ id: pairs; name: "pairs" }
		}
	}

	TestCase
	{
		id:		testCase
		name:	"TestRSyntaxPairs"

		SignalSpy
		{
			id:				spyLoader
			target:			jaspForm
			signalName:		"formCompletedSignal"
		}

		function initTestCase()
		{
			spyLoader.wait(3000)
			compare(spyLoader.count, 1, "The form should have completed")
		}

		function test_each_pair_is_one_vector()
		{
			try
			{
				jaspForm.setOptions({ pairs: { value: [["TestInts", "TestDoubles"], ["TestDoubles", "TestNominal"]],
											   types: [["ordinal", "scale"], ["scale", "nominal"]] } })
				wait(50)

				var syntax = jaspForm.rSyntaxText
				verify(syntax.indexOf('pairs = list(c("TestInts", "TestDoubles"), c("TestDoubles", "TestNominal"))') !== -1,
					   "one vector per pair, got: " + syntax)
			}
			finally
			{
				jaspForm.setOptions({ pairs: [] })
				wait(20)
			}
		}
	}
}
