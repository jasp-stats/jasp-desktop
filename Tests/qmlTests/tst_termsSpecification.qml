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
			AvailableVariablesList	{ id: allVars; name: "allVarsTS" }
			AssignedVariablesList	{ id: predictors; name: "predictorsTS" }
		}

		TermsSpecification
		{
			id:							terms
			name:						"termsTS"
			visible:					true
			variables:					"predictorsTS"
			continuousSpecifications:	["default", "rank"]
			constantSpecifications:		["offsetConstant"]
			extraSpecifications:		[ { name: "cube", kind: "continuous", "default": true, title: "Cube", label: "Cube({x})" },
											  { name: "plus", kind: "continuous", "default": true, title: "Plus", label: "{x} + {n}", parameters: [ { name: "n", type: "number", "default": 0, title: "n" } ] } ]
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

		function baseControl(variable, name)	{ return terms.list.getRowControl(variable, name) }
		function isAdded(key)					{ return key.startsWith("(term) ") }
		function addedCount()					{ return terms.list.columnsNames.filter(isAdded).length }
		function baseRows()						{ return terms.list.count - addedCount() }
		function addedControl(row, name)		{ return terms.list.getRowControl(terms.list.columnsNames[baseRows() + row], name) }

		function load()
		{
			jaspForm.setOptions({
				predictorsTS:	["TestDoubles", "TestLetters"],
				termsTS:		[ { value: "TestDoubles", specification: "log" }, { value: "TestLetters", specification: "treatment", treatment_referenceLevel: "B" },
								  { value: "(term) 1", variable: "TestDoubles", specification: "power", power_exponent: "3" } ],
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
			compare(o.termsTS[2].variable.value, "TestDoubles", "the variable of an added row is an encoded column")
			compare(o[".meta"].termsTS.variable.shouldEncode, true)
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

		function test_4b_aDefaultOfZero()
		{
			load()
			baseControl("TestDoubles", "specification").currentValue = "plus"
			verify(available().indexOf("TestDoubles + 0") >= 0, "0 is a default, not a missing number")
			verify(JSON.stringify(modelValues()).indexOf("TestDoubles + 0") >= 0)
			compare(String(baseControl("TestDoubles", "plus_n").value), "0")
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
			terms.list.addItem()
			wait(150)
			const row = addedCount() - 1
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

		function test_7b_aDuplicateChangesNoModel()
		{
			load()
			const before = JSON.stringify(modelValues()), specification = addedControl(0, "specification")
			specification.currentValue = "log"
			compare(JSON.stringify(modelValues()), before, "the term waits until its name is free")
			specification.currentValue = "scale"
			compare(JSON.stringify(modelValues()), before.replace("TestDoubles^3", "Scale(TestDoubles)"), "and is renamed then")

			load()
			addedControl(0, "specification").currentValue = "log"
			baseControl("TestDoubles", "specification").currentValue = "scale" // the other row solves it
			compare(JSON.stringify(modelValues()), before.replace(/log\(TestDoubles\)/g, "Scale(TestDoubles)").replace("TestDoubles^3", "log(TestDoubles)"))
			compare(terms.duplicateLabels.length, 0)
		}

		function test_7c_rowsExchangeTheirTerms()
		{
			load()
			addedControl(0, "specification").currentValue = "log"
			baseControl("TestDoubles", "power_exponent").value = "3"
			baseControl("TestDoubles", "specification").currentValue = "power"
			compare(JSON.stringify(modelValues()), JSON.stringify([[["(Intercept)"], ["TestDoubles^3"]], [["(Intercept)"], ["log(TestDoubles)"], ["TestDoubles^3", "TestLetters (reference B)"]]]))
			compare(terms.duplicateLabels.length, 0)
		}

		function test_7d_anotherKindOfVariable()
		{
			load()
			predictors.setVariableType(predictors.columnsNames.indexOf("TestDoubles"), 2) // ordinal
			wait(150)
			compare(baseControl("TestDoubles", "specification").value, "treatment", "the first specification of the new kind")

			load()
			addedControl(0, "variable").currentValue = "TestLetters"
			wait(150)
			compare(addedControl(0, "specification").value, "treatment")
			compare(addedControl(0, "treatment_referenceLevel").currentIndex, 0)
		}

		function test_8_removedRowLeavesTheModels()
		{
			load()
			terms.list.removeItem(baseRows())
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

		function keys() { return JSON.stringify(terms.list.columnsNames) }

		function test_a_addedRowsStayWhenTheVariablesChange()
		{
			load()
			compare(keys(), JSON.stringify(["TestDoubles", "TestLetters", "(term) 1"]), "the variables, then the added rows")
			baseControl("TestDoubles", "specification").currentValue = "scale"
			addedControl(0, "power_exponent").value = "2"

			allVars.itemsDropped([0], predictors, -1)
			wait(150)
			verify(predictors.columnsNames.length > 2)
			compare(keys(), JSON.stringify(predictors.columnsNames.concat("(term) 1")), "a new variable comes before the added rows")
			compare(baseControl("TestDoubles", "specification").value, "scale", "the other variables keep what the user chose")
			compare(addedControl(0, "variable").value, "TestDoubles")
			compare(String(addedControl(0, "power_exponent").value), "2", "and so do the added rows")
			compare(JSON.stringify(modelValues()), JSON.stringify([[["(Intercept)"], ["Scale(TestDoubles)"]], [["(Intercept)"], ["TestDoubles^2"], ["Scale(TestDoubles)", "TestLetters (reference B)"]]]), "the models too")

			predictors.itemsDropped([predictors.columnsNames.indexOf("TestLetters")], allVars, -1)
			wait(150)
			verify(predictors.columnsNames.indexOf("TestLetters") < 0)
			compare(keys(), JSON.stringify(predictors.columnsNames.concat("(term) 1")), "the row of a variable goes with it")
			compare(String(addedControl(0, "power_exponent").value), "2")
		}

		function test_b_onlyAddedRowsAreRemoved()
		{
			load()
			terms.list.removeItem(0)
			compare(terms.list.count, 3, "the row of a variable stays")
			terms.list.addItem()
			compare(keys(), JSON.stringify(["TestDoubles", "TestLetters", "(term) 1", "(term) 2"]))
			terms.list.removeItem(2)
			compare(keys(), JSON.stringify(["TestDoubles", "TestLetters", "(term) 2"]))
			verify(terms.list.rowAt(0).isBase)
			verify(!terms.list.rowAt(2).isBase)
		}

		function test_c_reloadKeepsEveryRow()
		{
			load()
			terms.list.addItem()
			wait(150)
			addedControl(1, "variable").currentValue = "offsetConstant"
			wait(150)
			addedControl(1, "offsetConstant_value").value = "2"
			const saved = options()
			jaspForm.setOptions({ predictorsTS: [], termsTS: [], modelsTS: [] })
			wait(150)
			compare(terms.list.count, 0)
			jaspForm.setOptions(saved)
			wait(150)
			compare(JSON.stringify(options().termsTS), JSON.stringify(saved.termsTS))
			compare(JSON.stringify(modelValues()), JSON.stringify(saved.modelsTS.map(m => m.components.value)))
		}

		function test_d_optionsWithoutTheRowOfAVariable()
		{
			jaspForm.setOptions({
				predictorsTS:	["TestDoubles", "TestLetters"],
				termsTS:		[ { value: "(term) 1", variable: "TestDoubles", specification: "power", power_exponent: "3" }, { value: "TestLetters", specification: "treatment" }, { value: "Unknown", specification: "log" } ],
				modelsTS:		[]
			})
			wait(150)
			compare(keys(), JSON.stringify(["TestDoubles", "TestLetters", "(term) 1"]), "every variable has its row, in order; the row of an unknown variable goes")
			compare(String(addedControl(0, "power_exponent").value), "3")
		}

		// R syntax reads the options as soon as they are bound: nothing that comes later can give them their labels
		function test_e_optionsOfRSyntaxHaveTheirLabels()
		{
			const expected	= ["log(TestDoubles)", "TestLetters (reference B)", "TestDoubles^3", "offset(2)"],
				  rows		= [ { value: "TestDoubles", specification: "log" }, { value: "TestLetters", specification: "treatment", treatment_referenceLevel: "B" },
								{ value: "(term) 1", variable: "TestDoubles", specification: "power", power_exponent: "3" },
								{ value: "(term) 2", variable: "offsetConstant", specification: "offsetConstant", offsetConstant_value: "2" } ],
				  labels	= rows => {
					  const parsed = JSON.parse(jaspForm.parseOptionsToJson(JSON.stringify({ predictorsTS: ["TestDoubles", "TestLetters"], termsTS: rows,
						  modelsTS: [ { name: "Factor1", title: "Model 1", components: ["(Intercept)", "log(TestDoubles)", "TestDoubles^3"] } ] })))
					  verify(parsed.ok, parsed.error)
					  return JSON.stringify(parsed.options.termsTS.map(row => row.label))
				  }

			compare(labels(rows), JSON.stringify(expected), "no labels given")
			compare(labels(rows), JSON.stringify(expected), "the same options again")
			compare(labels(rows.map(row => Object.assign({ label: "" }, row))), JSON.stringify(expected), "empty labels")
			compare(labels(rows.map(row => Object.assign({ label: "wrong" }, row))), JSON.stringify(expected), "a label that is not the one of the row")
			compare(labels(rows.map(row => Object.assign({}, row, row.value === "TestDoubles" ? { specification: "none" } : {}))),
					JSON.stringify([""].concat(expected.slice(1))), "a term that is just its variable has no label")
			wait(150)
		}
	}
}
