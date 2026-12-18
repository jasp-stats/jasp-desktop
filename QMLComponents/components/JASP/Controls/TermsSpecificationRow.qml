import QtQuick
import QtQuick.Layouts
import JASP.Controls
import "TermSpecifications.js" as Specs

/*!
    \qmltype TermsSpecificationRow
    \inqmlmodule JASP.Controls 1.0
    \brief One row of a TermsSpecification: a term defined as a variable with a specification, or as a constant.

    Internal to TermsSpecification. The row's option: \c variable (an added row), \c specification, one value per
    parameter field of the catalogue (named \c <specification>_<parameter>, shown when the specification is chosen) and
    \c label, the term, computed from the row (never taken from loaded options).
*/
RowLayout
{
	id: row

	property var	catalogue:					[]
	property string	fixedVariable:				""		// a base row: its own variable, not editable
	property string	fixedType:					""
	property string	variablesSource:			""		// an added row: the list whose variables it can pick
	property var	continuousSpecifications:	["default"]
	property var	categoricalSpecifications:	["default"]
	property var	constantSpecifications:		[]		// offered to an added row without variable, e.g. ["offsetConstant"]
	property real	variableWidth:				120 * jaspTheme.uiScale
	property real	specificationWidth:			200 * jaspTheme.uiScale

	readonly property string	variableName:	fixedVariable !== "" ? fixedVariable : variable.value
	readonly property string	variableType:	fixedVariable !== "" ? fixedType : variable.currentColumnType
	readonly property string	kind:			variableName === "" ? "constant" : Specs.kindOf(variableType)
	readonly property alias		label:			labelField.value
	property var				duplicateLabels:	[]		// the labels more than one row gives (TermsSpecification)
	readonly property bool		isDuplicate:		labelField.value !== "" && duplicateLabels.indexOf(labelField.value) >= 0

	onIsDuplicateChanged:
		if (isDuplicate)	specification.addControlErrorPermanent(qsTr("Another term is already %1: choose another specification or other parameters.").arg(labelField.value))
		else				specification.clearControlError()

	spacing: jaspTheme.columnGroupSpacing

	Label
	{
		visible:				row.fixedVariable !== ""
		text:					row.fixedVariable
		elide:					Text.ElideRight
		Layout.preferredWidth:	row.variableWidth
	}

	DropDown
	{
		id:					variable
		name:				"variable"
		visible:			row.fixedVariable === ""
		source:				row.fixedVariable === "" && row.variablesSource !== "" ? [row.variablesSource] : []
		addEmptyValue:		true
		placeholderText:	row.constantSpecifications.length > 0 ? qsTr("<constant>") : qsTr("<variable>")
		fieldWidth:			row.variableWidth
	}

	DropDown
	{
		id:			specification
		name:		"specification"
		values:		Specs.offered(row.catalogue, row.kind, row.kind === "continuous" ? row.continuousSpecifications : row.kind === "categorical" ? row.categoricalSpecifications : row.constantSpecifications)
		fieldWidth:	row.specificationWidth
		visible:	values.length > 0
	}

	Repeater // numbers and locations (mean, median or a number)
	{
		id:		textFields
		model:	Specs.fields(row.catalogue, ["number", "location"])
		TextField
		{
			name:				modelData.field
			label:				modelData.parameter.title || modelData.parameter.name
			value:				String(modelData.parameter["default"] || "")
			placeholderText:	modelData.parameter.placeholder || ""
			fieldWidth:			50 * jaspTheme.uiScale
			visible:			specification.value === modelData.specification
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
			defaultValue:	Number(modelData.parameter["default"] || 0)
			min:			modelData.parameter.min !== undefined ? modelData.parameter.min : -Infinity
			visible:		specification.value === modelData.specification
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
			startValue:	String(modelData.parameter["default"] || "")
			visible:	specification.value === modelData.specification
		}
	}

	VariablesList // not shown, not an option: the row's variable, for its levels
	{
		id:				rowVariable
		name:			"rowVariable"
		isBound:		false
		visible:		false
		source:			row.variableName !== "" ? [{ values: [row.variableName] }] : []
	}

	Repeater // a level of the row's variable (default: the first level)
	{
		id:		levelFields
		model:	Specs.fields(row.catalogue, ["level"])
		DropDown
		{
			name:		modelData.field
			label:		modelData.parameter.title || modelData.parameter.name
			values:		row.kind === "categorical" ? rowVariable.levels : []
			visible:	specification.value === modelData.specification
		}
	}

	// the term: computed from the row; a loaded value (a file, R syntax, RPC) never replaces it
	readonly property string computedLabel:
	{
		var values = {};
		for (var repeater of [textFields, integerFields, choiceFields, levelFields])
			for (var i = 0; i < repeater.count; i++)
			{
				var field = repeater.itemAt(i), info = repeater.model[i];
				if (field && info.specification === specification.value)
					values[info.parameter.name] = field.value;
			}
		return Specs.label(row.catalogue, specification.value, row.variableName, values);
	}

	// Set explicitly, never by a binding: options bound later (a file, R syntax, RPC) write the field, and the row writes
	// it back each time, whatever the order of these writes.
	function syncLabel()			{ if (String(labelField.value) !== computedLabel) labelField.value = computedLabel; }
	onComputedLabelChanged:			syncLabel()
	Component.onCompleted:			Qt.callLater(syncLabel)

	TextField
	{
		id:				labelField
		name:			"label"
		visible:		false
		onValueChanged:	Qt.callLater(row.syncLabel)
	}

	Text // the term the models get
	{
		text:				labelField.value === "" ? "" : "→  " + labelField.value
		color:				jaspTheme.textDisabled
		font:				jaspTheme.font
		Layout.leftMargin:	jaspTheme.columnGroupSpacing
	}
}
