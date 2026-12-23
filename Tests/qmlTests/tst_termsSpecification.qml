import QtTest
import QtQuick
import JASP.Controls

// TermsSpecification defines model terms (a variable with a specification and its parameters, or a constant) and gives
// them, through its termsSource, to a stock FactorsForm that assigns them to models. Each row computes its term (its
// label) from the catalogue (the default one, extended by the analysis with extraSpecifications).
//  - When the user changes a row, its label changes: that is a rename of the term (ListModel::_sourceRowControlValueChanged),
//    so the models keep it, also inside interactions, instead of dropping it. Not a rename while another row still gives the
//    old label, nor while the form binds options.
//  - Parameter fields are named <specification>_<parameter>: specifications sharing a parameter name keep their own default.
//  - Two rows giving the same term is an error.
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
			AvailableVariablesList	{ name: "allVarsTS" }
			AssignedVariablesList	{ name: "predictorsTS" }
		}

		TermsSpecification
		{
			id:							terms
			name:						"termsTS"
			variables:					"predictorsTS"
			continuousSpecifications:	["default", "rank"]
			constantSpecifications:		["offsetConstant"]
			extraSpecifications:		[ { name: "cube", kind: "continuous", "default": true, title: "Cube", label: "Cube({x})" } ]
		}

		FactorsForm
		{
			id:								models
			name:							"modelsTS"
			allowInteraction:				true
			initNumberFactors:				2
			assignAvailableVariablesToList:	-1
			availableVariablesListName:		"availableTermsTS"
			availableVariablesList.source:	terms.termsSource
			allowedColumns:					[]
		}
	}

	TestCase
	{
		name: "TestTermsSpecification"

		SignalSpy { id: spyLoader; target: jaspForm; signalName: "formCompletedSignal" }

		function initTestCase()
		{
			spyLoader.wait(3000)
		}

		function options()
		{
			wait(150)
			return JSON.parse(jaspForm.createOptionsJsonAsJson(0))
		}

		function available()
		{
			wait(150)
			return models.availableVariablesList.columnsNames
		}

		function modelValues()
		{
			return options().modelsTS.map(m => m.components.value)
		}

		function baseControl(variable, name)	{ return terms.baseList.getRowControl(variable, name) }
		function addedControl(row, name)		{ return terms.addedList.getRowControl(terms.addedList.columnsNames[row], name) }

		function load()
		{
			jaspForm.setOptions({
				predictorsTS:	["TestDoubles", "TestLetters"],
				termsTS:		[ { value: "TestDoubles", specification: "log" }, { value: "TestLetters", specification: "treatment", treatment_referenceLevel: "B" } ],
				termsTSAdded:	[ { value: "term", variable: "TestDoubles", specification: "power", power_exponent: "3" } ],
				modelsTS:		[
					{ name: "Factor1", title: "Model 1", components: ["(Intercept)", "log(TestDoubles)"] },
					{ name: "Factor2", title: "Model 2", components: ["(Intercept)", "TestDoubles^3", ["log(TestDoubles)", "TestLetters (reference B)"]] }
				]
			})
			wait(100) // a row writes its computed label back once the options are bound (these options give no label)
		}

		function test_1_termsAreTheAvailableTerms()
		{
			load()
			compare(JSON.stringify(available()), JSON.stringify(["(Intercept)", "log(TestDoubles)", "TestLetters (reference B)", "TestDoubles^3"]), "the base and added terms, with their parameters")
			compare(JSON.stringify(modelValues()), JSON.stringify([[["(Intercept)"], ["log(TestDoubles)"]], [["(Intercept)"], ["TestDoubles^3"], ["log(TestDoubles)", "TestLetters (reference B)"]]]), "the models keep their terms")

			const o = options()
			compare(o.termsTS[0].label, "log(TestDoubles)", "the label is an option of the row")
			compare(o.termsTSAdded[0].variable.value, "TestDoubles", "the variable of an added row is an encoded column")
			compare(o[".meta"].termsTSAdded.variable.shouldEncode, true)
		}

		function test_2_changedParameterRenamesTheTerm()
		{
			load()
			addedControl(0, "power_exponent").value = "2"
			verify(available().indexOf("TestDoubles^2") >= 0, "the new term is offered")
			compare(JSON.stringify(modelValues()[1]), JSON.stringify([["(Intercept)"], ["TestDoubles^2"], ["log(TestDoubles)", "TestLetters (reference B)"]]), "and keeps its place in the model")
		}

		function test_3_changedSpecificationRenamesInsideInteractions()
		{
			load()
			baseControl("TestDoubles", "specification").currentValue = "scale"
			compare(JSON.stringify(modelValues()), JSON.stringify([[["(Intercept)"], ["Scale(TestDoubles)"]], [["(Intercept)"], ["TestDoubles^3"], ["Scale(TestDoubles)", "TestLetters (reference B)"]]]), "renamed in every model and inside the interaction")
		}

		function test_4_offeredSpecifications()
		{
			load()
			const offered = baseControl("TestDoubles", "specification").values.map(v => v.value)
			verify(offered.indexOf("log") >= 0,				"a default specification is offered")
			verify(offered.indexOf("rank") >= 0,			"an opt-in specification the form lists is offered")
			verify(offered.indexOf("normalScores") < 0,		"one it does not list is not")
			verify(offered.indexOf("cube") >= 0,			"an extra specification is offered")
			verify(offered.indexOf("treatment") < 0,		"a categorical one is not offered for a scale variable")

			baseControl("TestDoubles", "specification").currentValue = "cube"
			verify(available().indexOf("Cube(TestDoubles)") >= 0, "the extra specification gives its term")

			const levels = baseControl("TestLetters", "treatment_referenceLevel").values.map(v => v.value !== undefined ? v.value : v)
			compare(JSON.stringify(levels), JSON.stringify(["A", "B", "C", "D", "E"]), "a reference level is one of the variable's levels")
		}

		function test_5_parametersPerSpecification()
		{
			load()
			const o = options()
			compare(o.termsTS[0].naturalSpline_splineDf, 3, "natural spline: its own df default")
			compare(o.termsTS[0].bSpline_splineDf, 4, "B-spline: its own df default")
		}

		function test_6_constantOffset()
		{
			load()
			terms.addedList.addItem()
			wait(150)
			const row = terms.addedList.count - 1
			addedControl(row, "variable").currentValue = "offsetConstant"
			wait(150)
			compare(addedControl(row, "specification").value, "offsetConstant", "a constant is chosen in place of a variable")
			verify(available().indexOf("") < 0, "no term while the constant has no value")
			addedControl(row, "offsetConstant_value").value = "2"
			verify(available().indexOf("offset(2)") >= 0, "a constant offset is a term")
		}

		function test_7_duplicateTermIsAnError()
		{
			load()
			const specification = addedControl(0, "specification")
			specification.currentValue = "log"	// the base row of TestDoubles gives log(TestDoubles) too
			wait(150)
			compare(JSON.stringify(terms.duplicateLabels), JSON.stringify(["log(TestDoubles)"]), "the duplicate is found")
			verify(specification.hasError, "the row shows an error")
			compare(JSON.stringify(modelValues()[0]), JSON.stringify([["(Intercept)"], ["log(TestDoubles)"]]), "the other row's term is not renamed")

			specification.currentValue = "power"
			wait(150)
			compare(terms.duplicateLabels.length, 0)
			verify(!specification.hasError, "the error goes with the duplicate")
		}

		function test_8_removedRowLeavesTheModels()
		{
			load()
			terms.addedList.removeItem(0)
			verify(available().indexOf("TestDoubles^3") < 0, "the removed term is no longer offered")
			verify(JSON.stringify(modelValues()).indexOf("TestDoubles^3") < 0, "and no model uses it")
		}

		function test_9_bindingOptionsRenamesNothing()
		{
			load()
			const loaded = options()
			jaspForm.setOptions(loaded)
			compare(JSON.stringify(modelValues()), JSON.stringify(loaded.modelsTS.map(m => m.components.value)), "a reload changes nothing")
		}
	}
}
