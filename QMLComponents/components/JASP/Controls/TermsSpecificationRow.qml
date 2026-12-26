import QtQuick
import QtQuick.Layouts
import JASP.Controls
import "TermSpecifications.js" as Specs

// A row of TermsSpecification (internal): a variable, its specification and the parameters of that specification.
// Every parameter of every specification has its own field (option <specification>_<parameter>), shown only with its
// specification; the term is computed from them.
RowLayout
{
	id: row

	property var	table:						null	// the TermsSpecification
	property bool	isBase:						true	// the row of a variable; else a row the user added, which picks its variable
	property string	ownVariable:				""		// of a base row
	property string	ownType:					""

	readonly property var		catalogue:		table.catalogue
	readonly property var		constant:		isBase ? null : Specs.constant(catalogue, table.constantSpecifications, variable.value)
	readonly property string	variableName:	isBase ? ownVariable : constant ? "" : variable.value
	readonly property string	variableType:	isBase ? ownType : variable.currentColumnType
	readonly property bool		typeIsAwaited:	!isBase && (variableType === "" || variableType === "unknown")	// the DropDown knows it just after the name
	readonly property string	kind:			constant ? "constant" : variableName === "" ? "" : typeIsAwaited ? _last.kind : Specs.kindOf(variableType)
	readonly property string	specificationName:	kind === "" ? "" : specification.value
	readonly property alias		label:			labelField.value	// the term the lists have; computedLabel is the one the row asks for
	readonly property bool		isDuplicate:	computedLabel !== "" && table.duplicateLabels.indexOf(computedLabel) >= 0
	readonly property real		parameterWidth:	40 * jaspTheme.uiScale
	readonly property real		removeWidth:	table.list.addItemManually ? table.list.columnSpacing + jaspTheme.iconSize : 0	// room for the cross of the added rows

	// as wide as the table (its fields left, the cross at the end); wider when its fields need it: its list then scrolls
	width:		Math.max(implicitWidth, table.rowsWidth - removeWidth)
	spacing:	8 * jaspTheme.uiScale

	// While the variable of an added row is away (taken out of its list), the row keeps the specification and the level the user
	// chose: the fields that offer them keep the values of the last variable.
	readonly property var	_last:			({ kind: "", variable: "" })	// not to bind to
	property var			_lastLevels:	[]
	onKindChanged:				if (kind !== "") _last.kind = kind
	onVariableNameChanged:
	{
		if (variableName === "") return;
		if (_last.variable !== "" && _last.variable !== variableName && !table.list.formBindsOptions())
			_setFirstLevels();	// the level of another variable means nothing for this one
		_last.variable = variableName;
	}

	onLabelChanged:				table._revision++
	onSpecificationNameChanged:	table._revision++
	onIsDuplicateChanged:
		if (isDuplicate)	specification.addControlErrorPermanent(qsTr("Another term is already %1: choose another specification or other parameters.").arg(computedLabel))
		else				specification.clearControlError()

	Label
	{
		visible:				row.isBase
		text:					row.ownVariable
		elide:					Text.ElideRight
		Layout.preferredWidth:	row.table.variableWidth
	}

	DropDown // an added row: its variable is chosen first, which gives it a specification (a base row leaves it empty)
	{
		id:					variable
		name:				"variable"
		visible:			!row.isBase
		source:				row.table.variablesList.concat(Specs.constantValues(row.catalogue, row.table.constantSpecifications))
		addEmptyValue:		true
		keepMissingValue:	true	// not another variable when this one is taken out of its list
		placeholderText:	qsTr("Choose a variable")
		fieldWidth:			row.table.variableWidth
		info:				qsTr("The variable this term is made of, or a constant where offered.")
	}

	DropDown
	{
		id:			specification
		name:		"specification"

		readonly property string offeredKind: row.kind !== "" ? row.kind : row._last.kind
		values:		Specs.offered(row.catalogue, offeredKind, offeredKind === "continuous" ? row.table.continuousSpecifications : offeredKind === "categorical" ? row.table.categoricalSpecifications : row.constant ? [row.constant.name] : [])
		startValue:	values.length > 0 ? values[0].value : ""	// for another kind of variable: its first specification, not the one at the same place
		fieldWidth:	143 * jaspTheme.uiScale
		visible:	row.variableName !== ""
		info:		qsTr("How the variable enters the models: transformed (continuous variables) or coded (categorical variables).")
	}

	Repeater // numbers and locations (mean, median or a number)
	{
		id:		textFields
		model:	Specs.fields(row.catalogue, ["number", "location"])
		TextField
		{
			name:				modelData.field
			label:				modelData.parameter.title || modelData.parameter.name
			value:				Specs.defaultOf(modelData.parameter)
			placeholderText:	modelData.parameter.placeholder || ""
			fieldWidth:			row.parameterWidth * (row.constant ? 2 : modelData.parameter.type === "location" ? 1.75 : 1) // a location also takes "median"
			visible:			row.specificationName === modelData.specification
		}
	}

	Repeater
	{
		id:		integerFields
		model:	Specs.fields(row.catalogue, ["integer"])
		IntegerField
		{
			name:			modelData.field
			label:			modelData.parameter.title || modelData.parameter.name
			defaultValue:	Number(Specs.defaultOf(modelData.parameter) || 0)
			min:			modelData.parameter.min !== undefined ? modelData.parameter.min : -Infinity
			visible:		row.specificationName === modelData.specification
		}
	}

	Repeater
	{
		id:		choiceFields
		model:	Specs.fields(row.catalogue, ["choice"])
		DropDown
		{
			name:		modelData.field
			label:		modelData.parameter.title || modelData.parameter.name
			values:		(modelData.parameter.choices || []).map(function(c) { return { label: c.title || c.value, value: c.value }; })
			startValue:	Specs.defaultOf(modelData.parameter)
			visible:	row.specificationName === modelData.specification
		}
	}

	VariablesList // not shown, not an option: the row's variable, for its levels
	{
		id:				rowVariable
		name:			"rowVariable"
		isBound:		false
		visible:		false
		source:			row.variableName !== "" ? [{ values: [row.variableName] }] : []
		onLevelsChanged: if (levels.length > 0) row._lastLevels = levels
	}

	Repeater // a level of the row's variable (default: the first level)
	{
		id:		levelFields
		model:	Specs.fields(row.catalogue, ["level"])
		DropDown
		{
			name:		modelData.field
			label:		modelData.parameter.title || modelData.parameter.name
			values:		row.kind === "categorical" && rowVariable.levels.length > 0 ? rowVariable.levels : row._lastLevels
			visible:	row.specificationName === modelData.specification
		}
	}

	Item { Layout.fillWidth: true }

	function _setFirstLevels()
	{
		for (var i = 0; i < levelFields.count; i++)
			if (levelFields.itemAt(i) && levelFields.itemAt(i).count > 0)
				levelFields.itemAt(i).currentIndex = 0;
	}

	function setDefaults()
	{
		if (specification.values.length > 0)
			specification.currentValue = specification.values[0].value;
		for (var repeater of [textFields, integerFields, choiceFields])
			for (var i = 0; i < repeater.count; i++)
			{
				var control = repeater.itemAt(i), start = Specs.defaultOf(repeater.model[i].parameter);
				if (repeater === choiceFields)	control.currentValue = start;
				else							control.value = repeater === integerFields ? Number(start || 0) : start;
			}
		_setFirstLevels();
	}

	// the term: computed from the row; a loaded value (a file, R syntax, RPC) never replaces it
	readonly property string computedLabel:
	{
		var values = {};
		for (var repeater of [textFields, integerFields, choiceFields, levelFields])
			for (var i = 0; i < repeater.count; i++)
			{
				var field = repeater.itemAt(i), info = repeater.model[i];
				if (field && info.specification === row.specificationName)
					values[info.parameter.name] = repeater === levelFields && field.currentIndex <= 0 ? "" : field.value; // the first level is the default
			}
		return Specs.label(row.catalogue, row.specificationName, row.variableName, values);
	}

	// The table tells when the lists get the term (see TermsSpecification.updateTerms)
	function giveTerm(newTerm)
	{
		if (String(labelField.value) === newTerm) return;
		table.addingTerm	= !isBase;
		labelField.value	= newTerm;
		labelField.boundValueChanged(labelField);	// the lists follow the term through this signal, which only a bound control gives itself
		table.addingTerm	= false;
	}
	onComputedLabelChanged:			table.updateTerms(row)
	Component.onCompleted:			Qt.callLater(function() { table.updateTerms(row); syncOption(); })

	TextField // the term, for the list that assigns it to models: not an option of its own
	{
		id:				labelField
		readonly property Item termRow: row
		name:			"term"
		isBound:		false
		visible:		false
	}

	// The option, for R: the term, unless it is just the variable. Set explicitly, never by a binding: options bound later
	// (a file, R syntax, RPC) write the field, and the row writes it back each time, whatever the order of these writes.
	// It does so at once: R syntax reads the options as soon as they are bound.
	readonly property string labelOption: computedLabel === variableName ? "" : computedLabel
	function syncOption()			{ if (String(optionField.value) !== labelOption) optionField.value = labelOption; }
	onLabelOptionChanged:			syncOption()

	TextField
	{
		id:							optionField
		name:						"label"
		visible:					false
		hasUserInteractiveValue:	false	// a loaded label never replaces the one of the row
		onInitializedChanged:		row.syncOption()
	}
}
