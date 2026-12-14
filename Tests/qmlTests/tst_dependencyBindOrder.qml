import QtTest
import QtQuick
import JASP.Controls

// A control is bound after the controls it depends on (AnalysisForm::sortControls). When the form is set up this
// was also ensured by JASPControl::setInitialized, which waits for dependencies that are not initialized yet. But a
// form that is already set up is bound again (R syntax, every parse of jaspSyntax) with all its dependencies
// initialized: then only the order of sortControls counts.
// sortControls recorded the explicit dependencies (`depends:`) of a control in the same loop that computed the
// closures: a control coming earlier in the list (the controls are ordered by name) got the closure of a dependency
// that did not have its own explicit dependencies yet, and could be sorted before it.
// jaspSurvival: the modifier rows (`depends: models`) were bound before the model terms (themselves `depends:` on the
// advanced specification check box) that give their predictors, so the predictors had no variables source, were not
// encoded, and a covariate transformation got lost in R (jasp-issues#4753). Up to #6460, a stale deferred
// initialization rebound the modifiers once more after the model terms, which hid this.
//
// Fixture (Tests/testqml.cpp): TestInts (ordinal), TestLetters (nominal), TestDoubles (scale), TestNominal (nominal).
Item
{
	width:	1000
	height:	1200

	property alias form: dependencyOrderForm
	property var bindOrder: []

	Form
	{
		id:		dependencyOrderForm
		width:	800 // The theme of the QML test engine has no form width

		// The names sort the dependent control before the one it depends on, which itself depends on two others.
		CheckBox { name: "aDependentDO";	depends: "bSourceDO";				onCheckedChanged: bindOrder.push(name) }
		CheckBox { name: "bSourceDO";		depends: ["cFirstDO", "dSecondDO"];	onCheckedChanged: bindOrder.push(name) }
		CheckBox { name: "cFirstDO" }
		CheckBox { name: "dSecondDO" }

		// The layout of jaspSurvival's parametric model and its advanced specification.
		VariablesForm
		{
			AvailableVariablesList	{ name: "allVarsDO" }
			AssignedVariablesList	{ name: "covariatesDO"; allowedColumns: ["scale"] }
		}

		CheckBox { id: advancedDO; name: "advancedDO" }

		FactorsForm
		{
			id:								modelTermsDO
			name:							"modelTermsDO"
			depends:						advancedDO
			nested:							!advancedDO.checked
			keepAvailableVariables:			advancedDO.checked
			allowInteraction:				true
			initNumberFactors:				1
			baseName:						"model"
			baseTitle:						"Model"
			startIndex:						1
			availableVariablesList.source:	["covariatesDO"]
			availableVariablesListName:		"availableTermsDO"
			allowedColumns:					[]
		}

		ComponentsList
		{
			name:				"advancedTermsDO"
			depends:			modelTermsDO
			source:				[{ values: modelTermsDO.factorsTitles }]
			optionKey:			"model"
			addItemManually:	false

			rowComponent: ComponentsList
			{
				name:				"predictorsDO"
				source:				[{ name: rowValue, use: "noInteraction" }]
				optionKey:			"variable"
				addItemManually:	false
				rowComponent:		CheckBox { name: "reciprocalDO" }
			}
		}
	}

	TestCase
	{
		name:	"TestDependencyBindOrder"

		SignalSpy { id: spyLoader; target: dependencyOrderForm; signalName: "formCompletedSignal" }

		function initTestCase()
		{
			spyLoader.wait(3000)
			compare(spyLoader.count, 1, "The form should have completed")
		}

		function test_aControlIsBoundAfterItsDependencyOnAParse()
		{
			bindOrder = []

			var result = JSON.parse(dependencyOrderForm.parseOptionsToJson(JSON.stringify({ aDependentDO: true, bSourceDO: true })))
			verify(result.ok, "the options must parse: " + result.error)

			const sourceIndex		= bindOrder.indexOf("bSourceDO"),
				  dependentIndex	= bindOrder.indexOf("aDependentDO")

			verify(sourceIndex >= 0 && dependentIndex >= 0, "both check boxes are bound: " + JSON.stringify(bindOrder))
			verify(sourceIndex < dependentIndex, "bSourceDO is bound before aDependentDO, which depends on it: " + JSON.stringify(bindOrder))
		}

		function test_rowPredictorsOfAModelAreEncodedOnAParse()
		{
			// The form is already set up: the parse binds it again, as the syntax bridge does.
			var result = JSON.parse(dependencyOrderForm.parseOptionsToJson(JSON.stringify({
				advancedDO:			true,
				covariatesDO:		{ value: ["TestDoubles"], types: ["scale"] },
				modelTermsDO:		[{ name: "model1", title: "Model 1", components: { value: [["TestDoubles"]], types: ["scale"] } }],
				advancedTermsDO:	[{ model: ["model1"], predictorsDO: [{ variable: { value: ["TestDoubles"], types: ["scale"] }, reciprocalDO: true }] }]
			})))
			verify(result.ok, "the options must parse: " + result.error)

			const options	= JSON.parse(dependencyOrderForm.createOptionsJsonAsJson(0))
			const meta		= options[".meta"] || {}

			compare(options.advancedTermsDO.length, 1, "One model row: " + JSON.stringify(options.advancedTermsDO))
			compare(options.advancedTermsDO[0].predictorsDO.length, 1, "The model row has its predictor: " + JSON.stringify(options.advancedTermsDO))
			compare(options.advancedTermsDO[0].predictorsDO[0].reciprocalDO, true, "The predictor keeps its option")
			verify(meta.advancedTermsDO !== undefined && meta.advancedTermsDO.predictorsDO !== undefined, "The predictors of the model rows get their meta: " + JSON.stringify(meta) + " options: " + JSON.stringify(options))
			compare(meta.advancedTermsDO.predictorsDO.shouldEncode, true, "The predictors (the variables of the model) are encoded")
		}
	}
}
