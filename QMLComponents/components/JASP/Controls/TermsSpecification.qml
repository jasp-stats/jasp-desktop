import QtQuick
import QtQuick.Layouts
import JASP.Controls
import "TermSpecifications.js" as Specs
import "TermSpecificationsCatalogue.js" as Catalogue

/*!
    \qmltype TermsSpecification
    \inqmlmodule JASP.Controls 1.0
    \brief Defines model terms: each a variable with a specification (a transformation or a coding), or a constant.

    A table with a base row for every variable of \c variables, and (with \c allowAddedTerms) rows the user adds, each
    picking its variable, so that a variable can be used with several specifications. Each row computes its term, e.g.
    "log(x)", "Polynomial(x, degree = 2)" or "f (sum)". \c termsSource gives these terms to a list that assigns them to
    models (a FactorsForm, a VariablesForm, a ModelTermsList, ...): when a row changes, its term is renamed in that list,
    also inside interactions.

    \section1 In a FactorsForm
    Given to the \c termsSpecification property of a FactorsForm, the table replaces its lists when the user clicks
    Specify, until Back; Reset makes every variable a plain term again, also in the models. The FactorsForm does the rest: the variables are
    those of its available list, which then offers the terms, and every model starts with the intercept.
    \qml
    FactorsForm
    {
        name:                           "modelTerms"
        allowInteraction:               true
        allowedColumns:                 []
        availableVariablesList.source:  ["covariates", "factors"]

        termsSpecification: TermsSpecification
        {
            id:                         termsSpecification
            name:                       "termSpecifications"
            continuousSpecifications:   ["default", "rank"]
            extraSpecifications:        [ { name: "cube", kind: "continuous", default: true, title: qsTr("Cube: x³"), label: "{x}^3" } ]
        }
    }
    \endqml

    \section1 On its own, for another list
    \qml
    TermsSpecification { id: specification; name: "terms"; variables: "predictors" }

    VariablesForm
    {
        AvailableVariablesList { name: "availableTerms"; source: specification.termsSource }
        AssignedVariablesList  { name: "modelTerms"; allowedColumns: [] }
    }
    \endqml

    \section1 Properties
    \list
    \li \b name (string) - Option of the base rows; the added rows are the option \c name + "Added". Each row: \c value
        (base rows: the variable), \c variable (added rows: the variable, or the name of a constant specification),
        \c specification, a value per parameter field (\c <specification>_<parameter>) and \c label, the term (empty when it
        is just the variable: a text that equals the name of a column would be read as that column). The option
        \c name + "Active" is \c active. Read with jaspBase::specifiedModelTerms().
    \li \b active (bool) - Whether the terms are used: when not, \c termsSource gives the variables. Default: true.
    \li \b variables (var) - Name(s) of the list(s) whose variables get a base row and can be picked in an added row. In a
        FactorsForm: by default the source of its available list.
    \li \b allowAddedTerms (bool) - Whether the user can add rows. Default: true.
    \li \b continuousSpecifications (array) - Specifications offered for a scale variable, in this order; "default"
        stands for every one the catalogue offers by default. Opt-in ones are named, e.g. ["default", "rank", "offset"].
        Default: ["default"].
    \li \b categoricalSpecifications (array) - The same for a nominal or ordinal variable (e.g. "indicator" is opt-in).
        Default: ["default"].
    \li \b constantSpecifications (array) - Offered in the variable list of an added row, e.g. ["offsetConstant"].
        Default: [].
    \li \b extraSpecifications (array) - Specifications of the analysis itself, in the shape of the catalogue (jaspBase's
        inst/modelTermSpecifications.json: name, kind, default, title, label, parameters); one with the name of a
        catalogue specification replaces it. Its parameters use the types the catalogue knows (number, integer, location,
        choice, level). R needs a builder for it (see jaspBase::prepareModelTerms()). Default: [].
    \li \b intercept (string) - "optional": \c termsSource offers "(Intercept)" as a term; "none": it does not.
        Default: "optional".
    \li \b catalogue (array) - Read only: the specifications this control uses (the default catalogue with the extra ones).
    \li \b termsSource (var) - Read only: the source of the list that assigns the terms.
    \li \b initialTerms (array) - Read only: the terms a new model starts with (the intercept, when offered).
    \li \b termsWithoutInteraction (array) - Read only: the terms that cannot be part of an interaction (the intercept, the
        offsets).
    \li \b duplicateLabels (array) - Read only: the terms given by more than one row (the rows show an error).
    \endlist
*/
Item
{
	id: root

	Layout.columnSpan:		parent && parent.hasOwnProperty("columns") ? parent.columns : 1
	Layout.fillWidth:		true
	implicitWidth:			parent ? parent.width : 0
	implicitHeight:			header.height + rowsFlickable.contentHeight + rowSpacing + buttons.height + 2 * jaspTheme.contentMargin

	property string	name:						""
	property alias	active:						activeBox.checked
	property var	variables:					""
	property bool	allowAddedTerms:			true
	property var	continuousSpecifications:	["default"]
	property var	categoricalSpecifications:	["default"]
	property var	constantSpecifications:		[]
	property var	extraSpecifications:		[]
	property string	intercept:					"optional"
	property var	host:						null	// the control that shows this table in place of its lists (a FactorsForm)

	readonly property string	interceptTerm:	"(Intercept)"
	readonly property var		variablesList:	Array.isArray(variables) ? variables : variables ? [variables] : []
	readonly property var		catalogue:		Specs.merge(Catalogue.specifications(), extraSpecifications)
	readonly property var		initialTerms:	intercept === "none" ? [] : [interceptTerm]
	readonly property var		termsSource:	!active ? variablesList
													: (intercept === "none" ? [] : [ { values: [interceptTerm] } ])
														.concat([ { name: name + ".term", discard: { values: [""] } } ])
														.concat(allowAddedTerms ? [ { name: name + "Added.term", discard: { values: [""] } } ] : [])
	readonly property alias		baseList:		baseList
	readonly property alias		addedList:		addedList
	readonly property var		controls:		[activeBox, baseList, addedList]	// bound before a list that uses the terms
	readonly property bool		initializedWithValue:	activeBox.initializedWithValue || baseList.initializedWithValue || addedList.initializedWithValue
	property bool				addingTerm:		false	// while the term of an added row gets into termsSource (another term of a variable, not a new variable)

	signal back()
	signal reset()

	// what the rows give, read from both lists (a row's change bumps _revision)
	property int _revision: 0
	readonly property var rowTerms:
	{
		_revision; baseList.columnsNames; addedList.columnsNames;
		var result = [];
		for (var list of [baseList, addedList])
			for (var i = 0; i < list.count; i++)
			{
				var row = list.rowAt(i);
				if (row && row.label !== "")
					result.push({ label: row.label, variable: row.variableName, specification: row.specificationName });
			}
		return result;
	}
	readonly property var duplicateLabels:
	{
		var labels = rowTerms.map(function(term) { return term.label; });
		return labels.filter(function(label, index) { return labels.indexOf(label) !== index && labels.lastIndexOf(label) === index; });
	}
	readonly property var termsWithoutInteraction: initialTerms.concat(rowTerms.filter(function(term) { return Specs.isOffset(catalogue, term.specification); }).map(function(term) { return term.label; }))

	// The variable of a term ("" for the intercept and a constant)
	function variableOf(label)
	{
		var term = rowTerms.filter(function(term) { return term.label === label; })[0];
		return term ? term.variable : "";
	}

	// Every variable gets its plain term back, and the added terms go
	function clear()
	{
		for (var i = addedList.count - 1; i >= 0; i--)
			addedList.removeItem(i);
		for (i = 0; i < baseList.count; i++)
			baseList.rowAt(i).setDefaults();
	}

	readonly property real	variableWidth:	130 * jaspTheme.uiScale
	readonly property real	rowsWidth:		width - 2 * jaspTheme.contentMargin - (scrollBar.visible ? scrollBar.width + 4 * jaspTheme.uiScale : 0)
	readonly property real	rowSpacing:		4 * jaspTheme.uiScale
	property bool			_followEnd:		false	// a row was added: show the end of the rows once it is there

	CheckBox
	{
		id:			activeBox
		name:		root.name + "Active"
		checked:	true
		visible:	false
	}

	RowLayout // the title, as above any list: one per column
	{
		id:			header
		width:		parent.width
		height:		jaspTheme.variablesListTitle
		spacing:	8 * jaspTheme.uiScale
		Label { text: qsTr("Variable");			Layout.alignment: Qt.AlignTop; Layout.preferredWidth: jaspTheme.contentMargin + root.variableWidth	}
		Label { text: qsTr("Specification");	Layout.alignment: Qt.AlignTop; Layout.fillWidth: true												}
	}

	// In a FactorsForm the table has the height of its lists, so the page does not move: the title and the buttons stay,
	// the rows scroll.
	Rectangle
	{
		id:				box
		anchors
		{
			top:		header.bottom
			bottom:		parent.bottom
			left:		parent.left
			right:		parent.right
		}
		color:			jaspTheme.controlBackgroundColor
		border.width:	1
		border.color:	jaspTheme.borderColor
		radius:			jaspTheme.borderRadius

		Flickable
		{
			id:					rowsFlickable
			contentHeight:		content.height
			clip:				true
			boundsBehavior:		Flickable.StopAtBounds
			anchors
			{
				top:			parent.top
				topMargin:		jaspTheme.contentMargin
				bottom:			buttons.top
				bottomMargin:	root.rowSpacing
				left:			parent.left
				leftMargin:		jaspTheme.contentMargin
				right:			parent.right
				rightMargin:	jaspTheme.contentMargin
			}

			onContentHeightChanged:
			{
				if (root._followEnd)
				{
					root._followEnd	= false;
					contentY		= Math.max(0, contentHeight - height);
				}
				else
					returnToBounds();
			}

			Column
			{
				id:			content
				width:		root.rowsWidth
				spacing:	root.rowSpacing

				RowLayout
				{
					visible:	root.intercept !== "none"
					width:		parent.width
					height:		jaspTheme.comboBoxHeight
					spacing:	8 * jaspTheme.uiScale
					Label { text: root.interceptTerm;	Layout.preferredWidth: root.variableWidth }
					Label
					{
						text:				qsTr("A term of every model unless removed from it")
						color:				jaspTheme.textDisabled
						elide:				Text.ElideRight
						Layout.fillWidth:	true
					}
				}

				ComponentsList
				{
					id:				baseList
					name:			root.name
					source:			root.variablesList
					embedded:		true
					width:			parent.width
					visible:		count > 0
					rowSpacing:		root.rowSpacing
					rowComponent:	TermsSpecificationRow
					{
						table:					root
						fixedVariable:			rowValue
						fixedType:				rowType
					}
				}

				ComponentsList
				{
					id:					addedList
					name:				root.name + "Added"
					embedded:			true
					width:				parent.width	// also without rows: the + is in its middle
					visible:			root.allowAddedTerms
					addItemManually:	true
					addTooltip:			qsTr("Add a term: choose its variable, then its specification")
					newItemValue:		"term"
					removeTooltip:		qsTr("Remove this term (from every model)")
					rowSpacing:			root.rowSpacing
					rowComponent:		TermsSpecificationRow { table: root }
				}
			}
		}

		Connections
		{
			target: addedList.addIconItem
			function onClicked()	{ root._followEnd = true; }
		}

		JASPScrollBar
		{
			id:				scrollBar
			flickable:		rowsFlickable
			manualAnchor:	true
			vertical:		true
			anchors
			{
				top:		rowsFlickable.top
				bottom:		rowsFlickable.bottom
				right:		rowsFlickable.right
			}
		}

		Item
		{
			id:		buttons
			height:	resetButton.height
			anchors
			{
				bottom:			parent.bottom
				bottomMargin:	jaspTheme.contentMargin
				left:			parent.left
				leftMargin:		jaspTheme.contentMargin
				right:			parent.right
				rightMargin:	jaspTheme.contentMargin
			}

			Button // no Row for these two: it keeps polishing itself around the buttons
			{
				id:					resetButton
				anchors.right:		root.host ? backButton.left : parent.right
				anchors.rightMargin: root.host ? 8 * jaspTheme.uiScale : 0
				text:				qsTr("Reset")
				toolTip:			root.host ? qsTr("Clear the defined terms: every variable is a term again, also in the models.")
											  : qsTr("Clear the defined terms: every variable is a term again.")
				onClicked:			if (root.host) root.reset(); else root.clear()
			}

			Button
			{
				id:					backButton
				anchors.right:		parent.right
				visible:			!!root.host
				text:				qsTr("Back")
				toolTip:			qsTr("Back to the models: the available list now offers the terms defined here.")
				onClicked:			root.back()
			}
		}
	}
}
