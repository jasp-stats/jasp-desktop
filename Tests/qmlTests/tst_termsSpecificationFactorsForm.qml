import QtTest
import QtQuick
import JASP.Controls

// A FactorsForm whose available list has the terms of a TermsSpecification. The FactorsForm does not know the specification:
// the form (here as in the Linear Regression) binds its general properties, and shows the table with a button.
//  - A model starts with the intercept, and a new variable goes, as its plain term, into the model; another term of a
//    variable does not.
//  - The terms are used whether the table is shown or not. Reset makes every variable a plain term again, also in the models.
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

		Button
		{
			id:			specifyButton
			text:		terms.visible ? "Hide specifications" : "Specify variables"
			onClicked:
			{
				if (!terms.active)
				{
					const modelsTerms = models.factorsTerms().map(modelTerms => [[terms.interceptTerm]].concat(modelTerms))
					terms.active = true
					models.setFactorsTerms(modelsTerms)
				}
				terms.visible = !terms.visible
			}
		}

		TermsSpecification
		{
			id:							terms
			name:						"termsFF"
			implicitWidth:				jaspForm.width	// the theme of the test runner has no form width
			variables:					["covariatesFF", "factorsFF"]
			continuousSpecifications:	["default", "offset"]
			constantSpecifications:		["offsetConstant"]
		}

		FactorsForm
		{
			id:								models
			name:							"modelsFF"
			baseName:						"model"
			baseTitle:						"Model"
			startIndex:						0
			nested:							!terms.active
			allowInteraction:				true
			allowedColumns:					[]
			availableVariablesListName:		"availableTermsFF"
			availableVariablesList.source:	terms.termsSource
			initialTerms:					terms.initialTerms
			termsWithoutInteraction:		terms.termsWithoutInteraction
			assignAvailableVariablesToList:	terms.addingTerm ? -1 : 0

			// Options that do not know the specification have models of variables
			onInitializedChanged:
				if (initializedWithValue && terms.active && !terms.initializedWithValue
					&& !factorsTerms().some(modelTerms => modelTerms.some(term => term[0] === terms.interceptTerm)))
					terms.active = false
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
		function baseControl(variable, name)	{ return terms.list.getRowControl(variable, name); }
		function isAdded(key)					{ return key.startsWith("(term) "); }
		function addedCount()					{ return terms.list.columnsNames.filter(isAdded).length; }
		function baseRows()						{ return terms.list.count - addedCount(); }
		function addedControl(row, name)		{ return terms.list.getRowControl(terms.list.columnsNames[baseRows() + row], name); }

		function load()
		{
			terms.visible = false
			jaspForm.setOptions({
				covariatesFF:	["TestDoubles"],
				factorsFF:		["TestLetters"],
				termsFFActive:	true,
				termsFF:		[ { value: "TestDoubles", specification: "log" }, { value: "TestLetters", specification: "treatment" },
								  { value: "(term) 1", variable: "TestDoubles", specification: "power", power_exponent: "2" } ],
				modelsFF:		[
					{ name: "model0", title: "Model 0", components: ["(Intercept)", "log(TestDoubles)"] },
					{ name: "model1", title: "Model 1", components: ["TestDoubles^2", "TestLetters", ["log(TestDoubles)", "TestLetters"]] }
				]
			})
			wait(200)
		}

		function test_0_newAnalysis()
		{
			verify(terms.active, "a new analysis starts with the specification")
			compare(available(), JSON.stringify(["(Intercept)"]))
			compare(modelValues(), JSON.stringify([[["(Intercept)"]]]), "the model has the intercept")

			const covariates = jaspForm.getControl("covariatesFF"), all = jaspForm.getControl("allVarsFF")
			all.itemsDropped([all.columnsNames.indexOf("TestDoubles")], covariates, -1)
			compare(available(), JSON.stringify(["(Intercept)", "TestDoubles"]))
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["TestDoubles"]]]), "a new variable goes into the last model")

			models.addFactor()
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["TestDoubles"]], [["(Intercept)"]]]), "a new model starts with the intercept")
			models.removeFactor()

			terms.list.addItem()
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
			verify(terms.active)
			compare(available(), JSON.stringify(["(Intercept)", "log(TestDoubles)", "TestLetters", "TestDoubles^2"]))
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["log(TestDoubles)"]], [["TestDoubles^2"], ["TestLetters"], ["log(TestDoubles)", "TestLetters"]]]))
		}

		function test_2_showAndHide()
		{
			load()
			const before = modelValues()
			verify(!terms.visible, "the table is hidden")
			compare(specifyButton.text, "Specify variables")

			specifyButton.clicked()
			verify(terms.visible)
			verify(models.visible && models.availableVariablesList.visible, "the models stay")
			compare(specifyButton.text, "Hide specifications")
			tryVerify(() => terms.height > 0 && terms.height >= terms.implicitHeight, 1000, "the table has room for its rows")
			compare(modelValues(), before, "showing it changes no model")

			baseControl("TestDoubles", "specification").currentValue = "scale"
			compare(modelValues(), before.replace(/log\(/g, "Scale("), "the models follow while both are shown")

			specifyButton.clicked()
			verify(!terms.visible)
			compare(modelValues(), before.replace(/log\(/g, "Scale("))
		}

		function test_3_reset()
		{
			load()
			terms.list.addItem()
			wait(200)
			addedControl(1, "variable").currentValue = "offsetConstant"
			wait(200)
			addedControl(1, "offsetConstant_value").value = "2"
			wait(200)

			terms.clear()
			verify(terms.active)
			compare(available(), JSON.stringify(["(Intercept)", "TestDoubles", "TestLetters"]), "every variable is a plain term again")
			compare(addedCount(), 0)
			compare(baseControl("TestDoubles", "specification").value, "none")
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["TestDoubles"]], [["TestLetters"], ["TestDoubles", "TestLetters"]]]),
					"also in the models; an added term goes")
			const types = options().modelsFF.map(m => m.components.types)
			compare(types[0][1], "scale", "a plain term has the type of its variable")
			compare(JSON.stringify(types[1][1]), JSON.stringify(["scale", "nominal"]), "also in an interaction")

			baseControl("TestDoubles", "specification").currentValue = "log"
			compare(options().modelsFF[0].components.types[1], "unknown", "a transformed one is no column")
		}

		function test_3a_resetWithADuplicate()
		{
			load()
			addedControl(0, "specification").currentValue = "log"
			wait(200)
			terms.clear()
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["TestDoubles"]], [["TestLetters"], ["TestDoubles", "TestLetters"]]]))
			terms.visible = false
		}

		function test_3b_specifyModelsOfVariables()
		{
			loadVariables()
			verify(!terms.active)
			specifyButton.clicked()
			verify(terms.active)
			verify(terms.visible)
			compare(available(), JSON.stringify(["(Intercept)", "TestDoubles", "TestLetters"]))
			compare(modelValues(), JSON.stringify([[["(Intercept)"]], [["(Intercept)"], ["TestDoubles"], ["TestLetters"]]]), "every model gets the intercept")
			specifyButton.clicked()
		}

		function test_3c_addButton()
		{
			loadVariables()
			terms.visible = true
			wait(200)
			const button = terms.list.addIconItem
			compare(addedCount(), 0)
			verify(button.visible)
			compare(terms.list.width, terms.rowsWidth, "the list has the width of the table, also without rows")
			verify(button.mapToItem(terms, 0, 0).x > 0 && button.mapToItem(terms, button.width, 0).x < terms.width, "so its + is in the table")
			button.clicked()
			wait(200)
			compare(addedCount(), 1)
			terms.clear()
			terms.visible = false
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
			verify(!terms.active, "models of variables: no specification")
			compare(available(), JSON.stringify(["TestDoubles", "TestLetters"]))
			compare(modelValues(), JSON.stringify([[], [["TestDoubles"], ["TestLetters"]]]))
		}

		function test_4b_optionsWithoutModels()
		{
			load()
			jaspForm.setOptions({ covariatesFF: ["TestDoubles"], factorsFF: [] })
			wait(200)
			verify(terms.active)
			compare(models.model.rowCount(), 1, "the form starts with its initial models")
			compare(modelValues(), JSON.stringify([[["(Intercept)"]]]))
		}

		function test_4c_aVariableThatComesBack()
		{
			jaspForm.setOptions({
				covariatesFF: ["TestDoubles"], factorsFF: ["TestLetters"], termsFFActive: true,
				termsFF:	[ { value: "TestDoubles", specification: "none" }, { value: "TestLetters", specification: "treatment" },
							  { value: "(term) 1", variable: "TestDoubles", specification: "log" }, { value: "(term) 2", variable: "TestLetters", specification: "simple", simple_referenceLevel: "C" } ],
				modelsFF:	[ { name: "model0", title: "Model 0", components: ["(Intercept)", "TestDoubles", "log(TestDoubles)", "TestLetters", "TestLetters (simple, reference C)"] } ]
			})
			wait(200)
			const all = jaspForm.getControl("allVarsFF"), lists = [["TestDoubles", jaspForm.getControl("covariatesFF")], ["TestLetters", jaspForm.getControl("factorsFF")]]
			for (const [variable, list] of lists)
			{
				list.itemsDropped([list.columnsNames.indexOf(variable)], all, -1)
				wait(200)
				verify(modelValues().indexOf(variable) < 0, "its terms go with it")
				all.itemsDropped([all.columnsNames.indexOf(variable)], list, -1)
				wait(200)
				verify(JSON.parse(modelValues())[0].some(term => term.length === 1 && term[0] === variable), "a new variable goes into the model: " + variable)
			}
			compare(addedControl(0, "specification").value, "log", "its added term keeps the specification")
			compare(addedControl(1, "specification").value, "simple")
			compare(addedControl(1, "simple_referenceLevel").value, "C", "and the level")
			compare(terms.duplicateLabels.length, 0)
			verify(modelValues().indexOf("log(") < 0, "and is only offered")
		}

		function test_4d_aDuplicateIsShown()
		{
			load()
			verify(!terms.visible)
			addedControl(0, "specification").currentValue = "log"
			wait(200)
			verify(terms.visible, "the user sees the error that stops the analysis")
			specifyButton.clicked()
			wait(200)
			verify(terms.visible, "also after hiding the table")
			addedControl(0, "specification").currentValue = "scale"
			wait(200)
			specifyButton.clicked()
			wait(200)
			verify(!terms.visible)
		}

		function test_5b_otherWaysToAnInteraction()
		{
			jaspForm.setOptions({
				covariatesFF: ["TestDoubles"], factorsFF: ["TestLetters"], termsFFActive: true,
				termsFF:	[ { value: "TestDoubles", specification: "offset" }, { value: "TestLetters", specification: "treatment" } ],
				modelsFF:	[ { name: "model0", title: "Model 0", components: ["(Intercept)", "TestLetters", ["offset(TestDoubles)", "TestLetters"]] } ]
			})
			wait(200)
			compare(modelValues(), JSON.stringify([[["(Intercept)"], ["TestLetters"]]]), "not from options")

			jaspForm.setOptions({ covariatesFF: [], factorsFF: [], termsFFActive: true, termsFF: [] })
			wait(200)
			models.addInteractionsByDefault = true
			const all = jaspForm.getControl("allVarsFF")
			all.itemsDropped([all.columnsNames.indexOf("TestDoubles")], jaspForm.getControl("covariatesFF"), -1)
			wait(200)
			const values = JSON.parse(modelValues())[0]
			models.addInteractionsByDefault = false
			verify(values.some(term => term[0] === "TestDoubles"))
			verify(!values.some(term => term.length > 1 && term.indexOf("(Intercept)") >= 0), "nor by default")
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
				added.push({ value: "(term) " + (i + 1), variable: "TestDoubles", specification: "power", power_exponent: String(i + 2) })
			jaspForm.setOptions({
				covariatesFF: ["TestDoubles"], factorsFF: [], termsFFActive: true,
				termsFF: [ { value: "TestDoubles", specification: "none" } ].concat(added),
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
