import QtTest
import QtQuick
import JASP.Controls

Item
{
	width: 1000
	height: 800
	property alias form: regressionForm

	Form
	{
		id: regressionForm
		width: 800

		VariablesForm
		{
			AvailableVariablesList { name: "availableVariables" }
			AssignedVariablesList  { name: "covariates" }
		}

		FactorsForm
		{
			id: models
			name: "modelTerms"
			depends: advanced
			nested: !advanced.checked
			keepAvailableVariables: advanced.checked
			baseName: "model"
			initNumberFactors: 1
			startIndex: 1
			allowInteraction: true
			availableVariablesListName: "availableTerms"
			availableVariablesList.source: ["covariates"]
		}

		CheckBox { id: advanced; name: "advanced" }

		ComponentsList
		{
			name: "modelAdvancedSpecificationTerms"
			depends: models
			source: [{values: models.factorsTitles}]
			optionKey: "model"

			rowComponent: ComponentsList
			{
				name: "predictors"
				source: [{name: rowValue, use: "noInteraction"}]
				optionKey: "variable"
				rowComponent: CheckBox { name: "transform" }
			}
		}
	}

	TestCase
	{
		name: "TestFactorListSource"

		SignalSpy { id: completed; target: regressionForm; signalName: "formCompletedSignal" }

		function initTestCase()
		{
			completed.wait(3000)
			compare(completed.count, 1)
		}

		function test_firstParseKeepsTypedPredictorWithItsTransformation()
		{
			// Each model supplies the named source for its own predictor rows, as in jaspSurvival.
			const result = JSON.parse(regressionForm.parseOptionsToJson(JSON.stringify({
				advanced: true,
				covariates: {value: ["TestDoubles"], types: ["scale"]},
				modelTerms: [{name: "model1", title: "Model 1",
							  components: {value: [["TestDoubles"]], types: [["scale"]]}}],
				modelAdvancedSpecificationTerms: [{model: "model1", predictors: [
					{variable: {value: ["TestDoubles"], types: ["scale"]}, transform: true}
				]}]
			})))
			verify(result.ok, result.error)
			const options = result.options
			const meta = options[".meta"].modelAdvancedSpecificationTerms
			verify(meta && meta.predictors && meta.predictors.shouldEncode,
				   "The predictor row must encode its source column")
			const row = options.modelAdvancedSpecificationTerms[0].predictors[0]
			compare(row.variable.value, ["TestDoubles"])
			compare(row.variable.types, ["scale"])
			compare(row.transform, true)
		}
	}
}
