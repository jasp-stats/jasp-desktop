import QtTest
import QtQuick
import QtQuick.Layouts
import JASP.Controls

// A list whose source is the value of a row control of another list ("termDefinitions.label") gets the value of each row as
// a term. Here a ComponentsList defines model terms (a variable with a specification and its parameters; the label of the
// term is computed in the row, from a catalogue of specifications the form owns), and a FactorsForm offers these labels
// to its models: the architecture proposed for the term specification of jasp-stats/jasp-desktop#6404, without any
// FactorsForm code.
//  - The computed label (a hidden row control) and the parameter fields (named after the catalogue) are bound row controls.
//  - When the user changes a row, its label changes: that is a rename of the term (ListModel::_sourceRowControlValueChanged),
//    so the models keep it, also inside interactions, instead of dropping it.
//  - Not a rename: while another row still gives the old label, or while the form binds options.
Item
{
	width:	1000
	height:	1200

	property alias form: jaspForm

	// The catalogue, as a module (or jaspBase) would provide it (subset of jaspBase inst/modelTermSpecifications.json)
	readonly property var catalogue: [
		{ name: "none",			kind: "continuous",		label: "{x}" },
		{ name: "center",		kind: "continuous",		label: "Center({x}[, {center}])",	parameters: [ { name: "center",		default: "mean" } ] },
		{ name: "log",			kind: "continuous",		label: "log({x})" },
		{ name: "logShift",		kind: "continuous",		label: "log({x}{shift|signed})",	parameters: [ { name: "shift",		default: "1" } ] },
		{ name: "power",		kind: "continuous",		label: "{x}^{exponent|paren}",		parameters: [ { name: "exponent",	default: "2" } ] },
		{ name: "treatment",	kind: "categorical",	label: "{x}[ (reference {referenceLevel})]", parameters: [ { name: "referenceLevel", default: "" } ] },
		{ name: "sum",			kind: "categorical",	label: "{x} (sum)" }
	]

	// Every parameter name of the catalogue: each row has one field per name (stable control names), shown when its
	// specification uses it. A row keeps the values of the other specifications, so switching back restores them.
	readonly property var allParameters: {
		var names = [];
		for (var s of catalogue)
			for (var p of (s.parameters || []))
				if (names.indexOf(p.name) < 0) names.push(p.name);
		return names;
	}

	function defaultOf(name)
	{
		for (var s of catalogue)
			for (var p of (s.parameters || []))
				if (p.name === name) return p.default;
		return "";
	}

	function specificationOf(name) { return catalogue.find(s => s.name === name); }

	function fillLabel(variable, specificationName, values)
	{
		const spec = specificationOf(specificationName);
		if (!spec || variable === "") return "";
		const paramOf = n => (spec.parameters || []).find(p => p.name === n);
		const valueOf = n => { const v = values[n]; return (v === undefined || v === "") ? (paramOf(n) ? paramOf(n).default : "") : String(v); };
		const isDefault = n => !paramOf(n) || valueOf(n) === paramOf(n).default;
		const fill = text => text.replace(/\{([A-Za-z]+)(\|([a-z]+))?\}/g, (m, n, _, filter) =>
		{
			if (n === "x") return variable;
			const v = valueOf(n);
			if (filter === "signed") return Number(v) < 0 ? " - " + String(-Number(v)) : " + " + v;
			if (filter === "paren") return /^-?[0-9.]+$/.test(v) && Number(v) >= 0 ? v : "(" + v + ")";
			return v;
		});
		// [ ... ] is left out while every parameter in it has its default
		const optional = spec.label.replace(/\[([^\]]*)\]/g, (m, inner) =>
		{
			const used = (inner.match(/\{[A-Za-z]+/g) || []).map(a => a.substring(1));
			return used.every(isDefault) ? "" : inner;
		});
		return fill(optional);
	}

	Form
	{
		id:		jaspForm
		width:	900

		VariablesForm
		{
			AvailableVariablesList	{ name: "allVarsTD" }
			AssignedVariablesList	{ name: "predictorsTD"; id: predictorsTD }
		}

		ComponentsList
		{
			id:					termDefinitions
			name:				"termDefinitions"
			addItemManually:	true
			newItemValue:		"t"

			rowComponent: RowLayout
			{
				id: defRow
				property var parameterValues: ({})

				DropDown	{ id: variable;			name: "variable";		source: ["predictorsTD"];	addEmptyValue: true }
				DropDown
				{
					id:		specification
					name:	"specification"
					values:	{
						const type = variable.currentColumnType;
						return catalogue.filter(s => s.kind === (type === "scale" || type === "" ? "continuous" : "categorical")).map(s => s.name);
					}
				}

				Repeater
				{
					id:		parameterFields
					model:	allParameters
					TextField
					{
						name:		modelData
						label:		modelData
						visible:	(specificationOf(specification.value) || {}).parameters?.some(p => p.name === modelData) ?? false
						value:		defaultOf(modelData)
						fieldWidth:	50
					}
				}

				// the term: a computed, hidden row control
				TextField
				{
					id:			label
					name:		"label"
					visible:	false
					value:		{
						var values = {};
						for (var i = 0; i < parameterFields.count; i++)
						{
							const field = parameterFields.itemAt(i);
							if (field) values[field.name] = field.value;
						}
						return fillLabel(variable.value, specification.value, values);
					}
				}
			}
		}

		FactorsForm
		{
			id:								modelTermsTD
			name:							"modelTermsTD"
			allowInteraction:				true
			initNumberFactors:				2
			availableVariablesListName:		"availableTermsTD"
			availableVariablesList.source:	[ { values: ["(Intercept)"] }, { name: "termDefinitions.label" } ]
			allowedColumns:					[]
		}
	}

	TestCase
	{
		name: "TestSourceRowControlRename"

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

		function rowControl(rowIndex, controlName)
		{
			return termDefinitions.getRowControl(termDefinitions.columnsNames[rowIndex], controlName)
		}

		function availableTerms()
		{
			wait(150)
			return modelTermsTD.availableVariablesList.columnsNames
		}

		function test_1_definitionsFeedTheAvailableTerms()
		{
			jaspForm.setOptions({
				predictorsTD:		["TestDoubles", "TestLetters"],
				termDefinitions:	[
					{ value: "t1",		variable: "TestDoubles",	specification: "none" },
					{ value: "t2",	variable: "TestDoubles",	specification: "log" },
					{ value: "t3",	variable: "TestDoubles",	specification: "power", exponent: "3" },
					{ value: "t4",	variable: "TestLetters",	specification: "treatment", referenceLevel: "B" }
				],
				modelTermsTD:		[
					{ name: "Factor1", title: "Model 1", components: ["(Intercept)", "TestDoubles"] },
					{ name: "Factor2", title: "Model 2", components: ["(Intercept)", "log(TestDoubles)", "TestDoubles^3", ["log(TestDoubles)", "TestLetters (reference B)"]] }
				]
			})

			const opts = options()
			console.log("termDefinitions option:", JSON.stringify(opts.termDefinitions))
			console.log("termDefinitions .meta:", JSON.stringify(opts[".meta"] ? opts[".meta"].termDefinitions : "none"))
			console.log("available terms:", JSON.stringify(availableTerms()))
			console.log("model 2:", JSON.stringify(opts.modelTermsTD[1].components))

			compare(JSON.stringify(availableTerms()), JSON.stringify(["(Intercept)", "TestDoubles", "log(TestDoubles)", "TestDoubles^3", "TestLetters (reference B)"]), "Q2/Q3: computed labels, with parameters, become the available terms")
			compare(opts.modelTermsTD[1].components.value.length, 4, "the model keeps its terms (also the interaction) after a load")
		}

		function test_2_changedLabelFollowsIntoTheModels()
		{
			// the user picks another exponent in row 3: TestDoubles^3 -> TestDoubles^2
			const exponent = rowControl(2, "exponent")
			verify(exponent, "the parameter field is a row control with a stable name")
			exponent.value = "2"
			exponent.doEditingFinished ? exponent.doEditingFinished() : null

			const opts = options()
			console.log("after exponent edit, label:", rowControl(2, "label").value, " available:", JSON.stringify(availableTerms()))
			console.log("after exponent edit, model 2:", JSON.stringify(opts.modelTermsTD[1].components.value))
			compare(rowControl(2, "label").value, "TestDoubles^2", "the label follows the parameter")
			verify(availableTerms().indexOf("TestDoubles^2") >= 0, "the available list follows the label")
			compare(JSON.stringify(opts.modelTermsTD[1].components.value), JSON.stringify([["(Intercept)"], ["log(TestDoubles)"], ["TestDoubles^2"], ["log(TestDoubles)", "TestLetters (reference B)"]]), "Q1: the renamed term stays in the model")
		}

		function test_3_changedSpecificationFollowsIntoInteractions()
		{
			// row 2: log -> center (inside an interaction in model 2)
			const spec = rowControl(1, "specification")
			spec.currentValue = "center"

			const opts = options()
			console.log("after spec edit, label:", rowControl(1, "label").value, " model 2:", JSON.stringify(opts.modelTermsTD[1].components.value))
			compare(rowControl(1, "label").value, "Center(TestDoubles)", "the label follows the specification")
			compare(JSON.stringify(opts.modelTermsTD[1].components.value[3]), JSON.stringify(["Center(TestDoubles)", "TestLetters (reference B)"]), "Q1: the renamed term stays in the interaction")
		}

		function test_4_addedRowIsOffered()
		{
			termDefinitions.addItem()
			wait(150)
			const row = termDefinitions.count - 1
			rowControl(row, "variable").currentValue = "TestDoubles"
			rowControl(row, "specification").currentValue = "logShift"
			const opts = options()
			console.log("after add: available", JSON.stringify(availableTerms()), " model 1:", JSON.stringify(opts.modelTermsTD[0].components.value), " model 2:", JSON.stringify(opts.modelTermsTD[1].components.value))
			verify(availableTerms().indexOf("log(TestDoubles + 1)") >= 0, "a new definition is offered")
			// on its way, the new row gave "TestDoubles" (the label of the first row) before "log(TestDoubles + 1)": no rename then
			compare(JSON.stringify(opts.modelTermsTD[0].components.value), JSON.stringify([["(Intercept)"], ["TestDoubles"]]), "the term of the other row with that label stays")
		}

		function test_5_removedRowLeavesTheModels()
		{
			// remove the TestLetters row (index 3): its term leaves the interaction
			termDefinitions.removeItem(3)
			const opts = options()
			console.log("after remove: available", JSON.stringify(availableTerms()), " model 2:", JSON.stringify(opts.modelTermsTD[1].components.value))
			verify(availableTerms().indexOf("TestLetters (reference B)") < 0, "the removed definition is no longer offered")
			verify(JSON.stringify(opts.modelTermsTD[1].components.value).indexOf("TestLetters") < 0, "and no model uses it")
		}

		function test_6_bindingOptionsRenamesNothing()
		{
			// a model holds the plain term while a loaded row first gives it and then its own label: no rename while binding
			jaspForm.setOptions({
				predictorsTD:		["TestDoubles"],
				termDefinitions:	[
					{ value: "t1",	variable: "TestDoubles",	specification: "none" },
					{ value: "t2",	variable: "TestDoubles",	specification: "power", exponent: "3" }
				],
				modelTermsTD:		[
					{ name: "Factor1", title: "Model 1", components: ["TestDoubles"] },
					{ name: "Factor2", title: "Model 2", components: ["TestDoubles", "TestDoubles^3"] }
				]
			})
			const loaded = options()
			compare(JSON.stringify(loaded.modelTermsTD.map(m => m.components.value)), JSON.stringify([[["TestDoubles"]], [["TestDoubles"], ["TestDoubles^3"]]]), "the models keep the loaded terms")

			jaspForm.setOptions(loaded)
			compare(JSON.stringify(options().modelTermsTD.map(m => m.components.value)), JSON.stringify([[["TestDoubles"]], [["TestDoubles"], ["TestDoubles^3"]]]), "and a reload changes nothing")
		}
	}
}
