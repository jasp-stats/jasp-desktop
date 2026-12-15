import QtQuick
import QtQuick.Layouts
import JASP.Controls
import "TermSpecifications.js" as Specs
import "TermSpecificationsCatalogue.js" as Catalogue

/*!
    \qmltype TermsSpecification
    \inqmlmodule JASP.Controls 1.0
    \brief Defines model terms: each a variable with a specification (a transformation or a coding), or a constant.

    Two lists: a base row for every variable of \c variables, and (with \c allowAddedTerms) rows the user adds, each
    picking its variable, so that a variable can be used with several specifications. Each row computes its term, e.g.
    "log(x)", "Polynomial(x, degree = 2)" or "f (sum)". \c termsSource gives these terms to a list that assigns them to
    models (a FactorsForm, a VariablesForm, a ModelTermsList, ...): when a row changes, its term is renamed in that list,
    also inside interactions.

    \section1 Example
    \qml
    CheckBox { id: specifyTerms; name: "specifyTerms"; label: qsTr("Specify terms") }

    TermsSpecification
    {
        id:         termsSpecification
        name:       "terms"
        variables:  "predictors"
        visible:    specifyTerms.checked
        extraSpecifications: [ { name: "cube", kind: "continuous", default: true, title: qsTr("Cube: x³"), label: "{x}^3" } ]
    }

    FactorsForm
    {
        name:                           "models"
        allowInteraction:               true
        assignAvailableVariablesToList: -1
        availableVariablesList.source:  specifyTerms.checked ? termsSpecification.termsSource : ["predictors"]
    }
    \endqml

    \section1 Properties
    \list
    \li \b name (string) - Option of the base rows; the added rows are the option \c name + "Added". Each row: \c value
        (base rows: the variable), \c variable (added rows), \c specification, a value per parameter field
        (\c <specification>_<parameter>) and \c label, the term. Read with jaspBase::prepareModelTerms().
    \li \b variables (string) - Name of the list whose variables get a base row and can be picked in an added row.
    \li \b title (string) - Title of the base rows. Default: "Terms".
    \li \b addedTitle (string) - Title of the added rows. Default: "Further terms".
    \li \b allowAddedTerms (bool) - Show the added rows. Default: true.
    \li \b continuousSpecifications (array) - Specifications offered for a scale variable, in this order; "default"
        stands for every one the catalogue offers by default. Opt-in ones are named, e.g. ["default", "rank", "offset"].
        Default: ["default"].
    \li \b categoricalSpecifications (array) - The same for a nominal or ordinal variable (e.g. "indicator" is opt-in).
        Default: ["default"].
    \li \b constantSpecifications (array) - Offered to an added row without variable, e.g. ["offsetConstant"].
        Default: [].
    \li \b extraSpecifications (array) - Specifications of the analysis itself, in the shape of the catalogue (jaspBase's
        inst/modelTermSpecifications.json: name, kind, default, title, label, parameters); one with the name of a
        catalogue specification replaces it. Its parameters use the types the catalogue knows (number, integer, location,
        choice, level). R needs a builder for it (see jaspBase::prepareModelTerms()). Default: [].
    \li \b intercept (string) - "optional": \c termsSource offers "(Intercept)" as a term; "none": it does not.
        Default: "optional".
    \li \b catalogue (array) - Read only: the specifications this control uses (the default catalogue with the extra ones).
    \li \b termsSource (var) - Read only: the source of the list that assigns the terms.
    \li \b duplicateLabels (array) - Read only: the terms given by more than one row (the rows show an error).
    \endlist
*/
ColumnLayout // a layout, so that its lists get the width of the form (wider rows scroll) instead of growing with their rows
{
	id: root

	Layout.columnSpan:		parent && parent.hasOwnProperty("columns") ? parent.columns : 1
	Layout.preferredWidth:	parent ? parent.width : implicitWidth

	property string	name:						""
	property string	variables:					""
	property string	title:						qsTr("Terms")
	property string	addedTitle:					qsTr("Further terms")
	property bool	allowAddedTerms:			true
	property var	continuousSpecifications:	["default"]
	property var	categoricalSpecifications:	["default"]
	property var	constantSpecifications:		[]
	property var	extraSpecifications:		[]
	property string	intercept:					"optional"

	readonly property var	catalogue:			Specs.merge(Catalogue.specifications(), extraSpecifications)
	readonly property var	termsSource:		(intercept === "none" ? [] : [ { values: ["(Intercept)"] } ])
													.concat([ { name: name + ".label", discard: { values: [""] } } ])
													.concat(allowAddedTerms ? [ { name: name + "Added.label", discard: { values: [""] } } ] : [])
	readonly property alias	baseList:			baseList
	readonly property alias	addedList:			addedList

	// the terms given by more than one row, read from both lists (a row's label change bumps _revision)
	property int	_revision:	0
	readonly property var duplicateLabels:
	{
		_revision; baseList.columnsNames; addedList.columnsNames;
		var seen = {}, result = [];
		for (var list of [baseList, addedList])
			for (var key of list.columnsNames)
			{
				var control = list.getRowControl(key, "label"), l = control ? String(control.value) : "";
				if (l === "") continue;
				if (seen[l] && result.indexOf(l) < 0) result.push(l);
				seen[l] = true;
			}
		return result;
	}

	spacing: jaspTheme.rowGroupSpacing

	ComponentsList
	{
		id:				baseList
		name:			root.name
		title:			root.title
		source:			root.variables
		rowComponent:	TermsSpecificationRow
		{
			catalogue:					root.catalogue
			fixedVariable:				rowValue
			fixedType:					rowType
			continuousSpecifications:	root.continuousSpecifications
			categoricalSpecifications:	root.categoricalSpecifications
			duplicateLabels:			root.duplicateLabels
			onLabelChanged:				root._revision++
		}
	}

	ComponentsList
	{
		id:					addedList
		name:				root.name + "Added"
		title:				root.addedTitle
		visible:			root.allowAddedTerms
		addItemManually:	true
		newItemValue:		"term"
		rowComponent:		TermsSpecificationRow
		{
			catalogue:					root.catalogue
			variablesSource:			root.variables
			continuousSpecifications:	root.continuousSpecifications
			categoricalSpecifications:	root.categoricalSpecifications
			constantSpecifications:		root.constantSpecifications
			duplicateLabels:			root.duplicateLabels
			onLabelChanged:				root._revision++
		}
	}
}
