import QtTest
import QtQuick
import JASP.Controls

// A FactorsForm with a TermsSpecification (termsSpecification): the terms table replaces its lists (Specify, Back, Reset),
// its terms take the place of the variables of the available list, and the option of the models keeps its plain format.
//  - A model starts with the intercept, and a new variable goes, as its plain term, into the last model; another term of a
//    variable does not.
//  - Reset gives the models the plain terms of their variables; the table stays.
//  - Options that do not know the specification (older files, R syntax) keep models of variables.
//
// Fixture (Tests/testqml.cpp): TestInts (ordinal), TestLetters (nominal: A..E), TestDoubles (scale), TestNominal (nominal).
Item
{
	width:	1200
	height:	1400

	property alias form: jaspForm

	// the sizes the lists use: the test runner has no preferences and an empty theme
	property QtObject preferencesModel: QtObject { property real uiScale: 1; property bool animationsOn: false; property bool showRSyntax: false; property bool developerMode: false }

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

			models.specify()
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
			models.specify()
			terms.addedList.addItem()
			wait(200)
			addedControl(1, "variable").currentValue = "offsetConstant"
			wait(200)
			addedControl(1, "offsetConstant_value").value = "2"
			wait(200)

			terms.reset()
			verify(models.specified)
			verify(terms.visible, "the table stays")
			verify(!models.availableVariablesList.visible)
			compare(available(), JSON.stringify(["(Intercept)", "TestDoubles", "TestLetters"]), "every variable is a plain term again")
			compare(terms.addedList.count, 0)
			compare(baseControl("TestDoubles", "specification").value, "none")
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["TestDoubles"]], [["TestDoubles"], ["TestLetters"], ["TestDoubles", "TestLetters"]]]),
					"the models have the plain terms, and an intercept only where they had it")
			compare(options().modelsFF[0].components.types[1], "scale", "a plain term has the type of its variable")

			terms.back()
			verify(!terms.visible)
			verify(models.availableVariablesList.visible)
		}

		function test_3b_specifyModelsOfVariables()
		{
			loadVariables()
			verify(!models.specified)
			models.specify()
			verify(models.specified)
			verify(terms.visible)
			compare(available(), JSON.stringify(["(Intercept)", "TestDoubles", "TestLetters"]))
			compare(modelValues(), JSON.stringify([[["(Intercept)"]], [["(Intercept)"], ["TestDoubles"], ["TestLetters"]]]), "every model gets the intercept")
			terms.back()
		}

		function test_3c_addButton()
		{
			loadVariables()
			models.specify()
			wait(200)
			const button = terms.addedList.addIconItem
			compare(terms.addedList.count, 0)
			verify(button.visible)
			compare(terms.addedList.width, terms.rowsWidth, "the list has the width of the table, also without rows")
			verify(button.mapToItem(terms, 0, 0).x > 0 && button.mapToItem(terms, button.width, 0).x < terms.width, "so its + is in the table")
			button.clicked()
			wait(200)
			compare(terms.addedList.count, 1)
			terms.reset()
			terms.back()
		}

		function loadVariables() // options that do not know the specification
		{
			jaspForm.setOptions({
				covariatesFF:	["TestDoubles"],
				factorsFF:		["TestLetters"],
				modelsFF:		[ { name: "model0", title: "Model 0", components: [] }, { name: "model1", title: "Model 1", components: ["TestDoubles", "TestLetters"] } ]
			})
			wait(200)
		}

		function test_4_optionsWithoutSpecification()
		{
			loadVariables()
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

		function modelList(number, item = models) // the list of a model: it is not bound, so the form does not know it
		{
			if (item.editableTitle === "Model " + number) return item
			for (let i = 0; i < item.children.length; i++)
			{
				const list = modelList(number, item.children[i])
				if (list) return list
			}
			return null
		}

		// Models of the added terms TestDoubles^2, TestDoubles^3, ...
		function loadModels(counts)
		{
			const added = [], label = i => "TestDoubles^" + (i + 2)
			for (let i = 0; i < Math.max(...counts); i++)
				added.push({ value: "term" + i, variable: "TestDoubles", specification: "power", power_exponent: String(i + 2) })
			jaspForm.setOptions({
				covariatesFF: ["TestDoubles"], factorsFF: [], termsFFActive: true,
				termsFF: [ { value: "TestDoubles", specification: "none" } ], termsFFAdded: added,
				modelsFF: counts.map((count, m) => ({ name: "model" + m, title: "Model " + m, components: added.slice(0, count).map((_, i) => label(i)) }))
			})
			wait(400)
		}

		function test_6_listsGrowWithTheirTerms()
		{
			const theme = { form: jaspTheme.defaultVariablesFormHeight, title: jaspTheme.variablesListTitle }
			jaspTheme.defaultVariablesFormHeight	= 350
			jaspTheme.variablesListTitle			= 16
			try
			{
				const bottom = () => { const list = modelList(1); return list.mapToItem(models, 0, list.height).y }

				loadModels([1, 8])
				compare(modelList(1).itemGridView.count, 8)
				compare(modelList(0).height, models.factorListHeight, "a short list keeps its height")
				verify(modelList(1).height > models.factorListHeight, "a long list grows")
				verify(!modelList(1).scrollBar.visible, "it shows all its terms")
				compare(models.height, 350, "the form does not grow")

				loadModels([1, 12])
				verify(modelList(1).scrollBar.visible, "no more room: the list scrolls")
				verify(!modelList(0).scrollBar.visible)
				verify(bottom() <= 350, "and stays in the form")

				loadModels([12, 12])
				fuzzyCompare(modelList(0).height, modelList(1).height, 1, "long lists share the room")
				verify(modelList(0).scrollBar.visible && modelList(1).scrollBar.visible)
				verify(bottom() <= 350)

				loadModels([1, 1])
				compare(modelList(1).height, models.factorListHeight, "and shrink again")
			}
			finally
			{
				jaspTheme.defaultVariablesFormHeight	= theme.form
				jaspTheme.variablesListTitle			= theme.title
			}
		}
	}
}
