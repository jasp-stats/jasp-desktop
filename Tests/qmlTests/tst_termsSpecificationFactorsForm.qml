import QtTest
import QtQuick
import JASP.Controls

// A FactorsForm with a TermsSpecification (termsSpecification): the terms table replaces its lists (Specify, Back, Reset),
// its terms take the place of the variables of the available list, and the option of the models keeps its plain format.
//  - A model starts with the intercept, and a new variable goes, as its plain term, into the last model; another term of a
//    variable does not.
//  - Reset gives the models the variables of their terms.
//  - Options that do not know the specification (older files, R syntax) keep models of variables.
//
// Fixture (Tests/testqml.cpp): TestInts (ordinal), TestLetters (nominal: A..E), TestDoubles (scale), TestNominal (nominal).
Item
{
	width:	1200
	height:	1400

	property alias form: jaspForm

	Form
	{
		id:		jaspForm
		width:	1100

		VariablesForm
		{
			AvailableVariablesList	{ name: "allVarsFF" }
			AssignedVariablesList	{ name: "covariatesFF"; allowedColumns: ["scale"] }
			AssignedVariablesList	{ name: "factorsFF"; allowedColumns: ["nominal"] }
		}

		FactorsForm
		{
			id:								models
			name:							"modelsFF"
			baseName:						"model"
			baseTitle:						"Model"
			startIndex:						0
			nested:							!models.specified
			allowInteraction:				true
			allowedColumns:					[]
			availableVariablesListName:		"availableTermsFF"
			availableVariablesList.source:	["covariatesFF", "factorsFF"]

			termsSpecification: TermsSpecification
			{
				id:							terms
				name:						"termsFF"
				continuousSpecifications:	["default", "offset"]
				constantSpecifications:		["offsetConstant"]
			}
		}
	}

	TestCase
	{
		name: "TestTermsSpecificationFactorsForm"

		SignalSpy { id: spyLoader; target: jaspForm; signalName: "formCompletedSignal" }

		function initTestCase()
		{
			spyLoader.wait(3000)
		}

		function options()						{ wait(200); return JSON.parse(jaspForm.createOptionsJsonAsJson(0)); }
		function available()					{ wait(200); return JSON.stringify(models.availableVariablesList.columnsNames); }
		function modelValues()					{ return JSON.stringify(options().modelsFF.map(m => m.components.value)); }
		function baseControl(variable, name)	{ return terms.baseList.getRowControl(variable, name); }
		function addedControl(row, name)		{ return terms.addedList.getRowControl(terms.addedList.columnsNames[row], name); }

		function load()
		{
			models.specifying = false
			jaspForm.setOptions({
				covariatesFF:	["TestDoubles"],
				factorsFF:		["TestLetters"],
				termsFFActive:	true,
				termsFF:		[ { value: "TestDoubles", specification: "log" }, { value: "TestLetters", specification: "treatment" } ],
				termsFFAdded:	[ { value: "term", variable: "TestDoubles", specification: "power", power_exponent: "2" } ],
				modelsFF:		[
					{ name: "model0", title: "Model 0", components: ["(Intercept)", "log(TestDoubles)"] },
					{ name: "model1", title: "Model 1", components: ["TestDoubles^2", "TestLetters", ["log(TestDoubles)", "TestLetters"]] }
				]
			})
			wait(200)
		}

		function test_0_newAnalysis()
		{
			verify(models.specified, "a new analysis starts with the specification")
			compare(available(), JSON.stringify(["(Intercept)"]))
			compare(modelValues(), JSON.stringify([[["(Intercept)"]]]), "the model has the intercept")

			const covariates = jaspForm.getControl("covariatesFF"), all = jaspForm.getControl("allVarsFF")
			all.itemsDropped([all.columnsNames.indexOf("TestDoubles")], covariates, -1)
			compare(available(), JSON.stringify(["(Intercept)", "TestDoubles"]))
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["TestDoubles"]]]), "a new variable goes into the last model")

			models.addFactor()
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["TestDoubles"]], [["(Intercept)"]]]), "a new model starts with the intercept")
			models.removeFactor()

			terms.addedList.addItem()
			wait(200)
			addedControl(0, "variable").currentValue = "TestDoubles"
			wait(200)
			addedControl(0, "specification").currentValue = "log"
			compare(available(), JSON.stringify(["(Intercept)", "TestDoubles", "log(TestDoubles)"]))
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["TestDoubles"]]]), "another term of a variable is only offered")
		}

		function test_1_load()
		{
			load()
			verify(models.specified)
			compare(available(), JSON.stringify(["(Intercept)", "log(TestDoubles)", "TestLetters", "TestDoubles^2"]))
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["log(TestDoubles)"]], [["TestDoubles^2"], ["TestLetters"], ["log(TestDoubles)", "TestLetters"]]]))
		}

		function test_2_lists()
		{
			load()
			verify(models.availableVariablesList.visible)
			verify(!terms.visible)
			const height = models.height

			models.specify(true)
			verify(terms.visible, "the table replaces the lists")
			verify(!models.availableVariablesList.visible)
			compare(models.height, height, "and the page does not move")
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["log(TestDoubles)"]], [["TestDoubles^2"], ["TestLetters"], ["log(TestDoubles)", "TestLetters"]]]), "opening it changes no model")

			terms.back()
			verify(!terms.visible)
			verify(models.availableVariablesList.visible)
			verify(models.specified)
		}

		function test_3_reset()
		{
			load()
			models.specify(true)
			terms.reset()
			verify(!models.specified)
			verify(!terms.visible)
			compare(available(), JSON.stringify(["TestDoubles", "TestLetters"]), "the variables are offered again")
			compare(terms.addedList.count, 0)
			compare(baseControl("TestDoubles", "specification").value, "none")
			const o = options()
			compare(JSON.stringify(o.modelsFF[0].components.value), JSON.stringify([["TestDoubles"]]), "the intercept goes, a term gives its variable")
			verify(o.modelsFF[1].components.value.some(t => t.length === 2), "the interaction is one of the variables")
			compare(o.modelsFF[0].components.types[0], "scale", "a variable has its type again")

			models.specify(true)
			verify(models.specified)
			compare(available(), JSON.stringify(["(Intercept)", "TestDoubles", "TestLetters"]))
			verify(JSON.parse(modelValues()).every(m => m[0][0] === "(Intercept)"), "every model gets the intercept")
		}

		function test_4_optionsWithoutSpecification()
		{
			jaspForm.setOptions({
				covariatesFF:	["TestDoubles"],
				factorsFF:		["TestLetters"],
				modelsFF:		[ { name: "model0", title: "Model 0", components: [] }, { name: "model1", title: "Model 1", components: ["TestDoubles", "TestLetters"] } ]
			})
			verify(!models.specified, "models of variables: no specification")
			compare(available(), JSON.stringify(["TestDoubles", "TestLetters"]))
			compare(modelValues(), JSON.stringify([[], [["TestDoubles"], ["TestLetters"]]]))
		}

		function test_5_noInteractionWithInterceptOrOffset()
		{
			load()
			baseControl("TestDoubles", "specification").currentValue = "offset"
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["offset(TestDoubles)"]], [["TestDoubles^2"], ["TestLetters"]]]), "an interaction with an offset is removed")
		}
	}
}
