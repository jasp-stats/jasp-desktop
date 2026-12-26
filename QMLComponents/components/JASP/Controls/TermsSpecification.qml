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

    The table is hidden until the analysis shows it, e.g. with a button: its terms are used in both cases, and without a
    specification every variable is just a term.

    \section1 With a FactorsForm
    \qml
    Button
    {
        text:       terms.visible ? qsTr("Hide specifications") : qsTr("Specify variables")
        onClicked:  terms.visible = !terms.visible
    }

    TermsSpecification
    {
        id:                         terms
        name:                       "termSpecifications"
        variables:                  ["covariates", "factors"]
        continuousSpecifications:   ["default", "rank"]
        extraSpecifications:        [ { name: "cube", kind: "continuous", default: true, title: qsTr("Cube: x³"), label: "{x}^3" } ]
    }

    FactorsForm
    {
        name:                           "modelTerms"
        allowInteraction:               true
        allowedColumns:                 []
        availableVariablesList.source:  terms.termsSource
        initialTerms:                   terms.initialTerms                // every model starts with the intercept
        termsWithoutInteraction:        terms.termsWithoutInteraction
        assignAvailableVariablesToList: terms.addingTerm ? -1 : 0         // a new variable goes into the first model, an added term does not
    }
    \endqml

    \section1 With another list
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
    \li \b name (string) - The option, a row per term: first a base row for every variable, then the added rows. Each row:
        \c value (a base row: the variable; an added row: a key "(term) <number>"), \c variable (an added row: its variable,
        or the name of a constant specification; a base row: empty),
        \c specification, a value per parameter field (\c <specification>_<parameter>) and \c label, the term (empty when it
        is just the variable: a text that equals the name of a column would be read as that column). The option
        \c name + "Active" is \c active. Read with jaspBase::specifiedModelTerms().
    \li \b visible (bool) - Default: false. The table shows itself when two rows ask for the same term: the analysis does not run
        with that error, so the user must see it. Set it, rather than bind it, if the table can be hidden again.
    \li \b active (bool) - Whether the terms are used: when not, \c termsSource gives the variables. An analysis that got its
        specification later can switch it off for the options that do not know it (\c initializedWithValue is then false).
        Default: true.
    \li \b variables (var) - Name(s) of the list(s) whose variables get a base row and can be picked in an added row.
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
    \li \b addingTerm (bool) - Read only: the term that comes into \c termsSource now is of an added row, not a new variable.
    \li \b termsWithoutInteraction (array) - Read only: the terms that cannot be part of an interaction (the intercept, the
        offsets).
    \li \b duplicateLabels (array) - Read only: the terms asked by more than one row. The rows show an error, and until it is solved
        the row that asked last keeps its former term in the models.
    \endlist
*/
Item
{
	id: root

	Layout.columnSpan:		parent && parent.hasOwnProperty("columns") ? parent.columns : 1
	Layout.fillWidth:		true
	implicitWidth:			parent ? parent.width : 0
	visible:				false
	implicitHeight:			header.height + rowsFlickable.contentHeight + rowSpacing + resetButton.height + 2 * jaspTheme.contentMargin

	property string	name:						""
	property alias	active:						activeBox.checked
	property var	variables:					""
	property bool	allowAddedTerms:			true
	property var	continuousSpecifications:	["default"]
	property var	categoricalSpecifications:	["default"]
	property var	constantSpecifications:		[]
	property var	extraSpecifications:		[]
	property string	intercept:					"optional"

	readonly property string	interceptTerm:	"(Intercept)"
	readonly property var		variablesList:	Array.isArray(variables) ? variables : variables ? [variables] : []
	readonly property var		catalogue:		Specs.merge(Catalogue.specifications(), extraSpecifications)
	readonly property var		initialTerms:	!active || intercept === "none" ? [] : [interceptTerm]
	readonly property var		termsSource:	!active ? variablesList
													: (intercept === "none" ? [] : [ { values: [interceptTerm] } ])
														.concat([ { name: name + ".term", discard: { values: [""] } } ])
	readonly property alias		list:			list
	readonly property bool		initializedWithValue:	activeBox.initializedWithValue || list.initializedWithValue
	property bool				addingTerm:		false	// while the term of an added row gets into termsSource (another term of a variable, not a new variable)

	// what the rows give, read from the list (a row's change bumps _revision)
	property int _revision: 0
	readonly property var rowTerms:
	{
		_revision; list.columnsNames;
		var result = [];
		for (var i = 0; i < list.count; i++)
		{
			var row = list.rowAt(i);
			if (row && row.label !== "" && row.label === row.computedLabel)
				result.push({ label: row.label, variable: row.variableName, specification: row.specificationName });
		}
		return result;
	}
	readonly property var duplicateLabels:
	{
		_revision; list.columnsNames;
		var labels = [];
		for (var i = 0; i < list.count; i++)
			if (list.rowAt(i) && list.rowAt(i).computedLabel !== "")
				labels.push(list.rowAt(i).computedLabel);
		return labels.filter(function(label, index) { return labels.indexOf(label) !== index && labels.lastIndexOf(label) === index; });
	}
	readonly property var termsWithoutInteraction: initialTerms.concat(rowTerms.filter(function(term) { return Specs.isOffset(catalogue, term.specification); }).map(function(term) { return term.label; }))

	// The user must see why the analysis does not run
	onDuplicateLabelsChanged:	Qt.callLater(_showDuplicates)
	onVisibleChanged:			Qt.callLater(_showDuplicates)
	function _showDuplicates()	{ if (duplicateLabels.length > 0 && !visible) visible = true; }

	// Gives the lists the terms the rows ask for. No two rows ever give the same term: the lists know a term by its name only,
	// so they could not tell the two apart anymore. The row that had the term first keeps it; the other one stays at the term it
	// had, and follows as soon as it asks for a free one. While the form binds options nothing waits: the rows get their values
	// one by one, and the lists get theirs from the same options.
	function updateTerms(changedRow)
	{
		if (list.formBindsOptions())
		{
			if (changedRow) changedRow.giveTerm(changedRow.computedLabel);
			Qt.callLater(updateTerms);
			return;
		}

		var rows	= _currentRows(),
			owners	= {};
		function own(row) { if (row.computedLabel !== "" && !owners[row.computedLabel]) owners[row.computedLabel] = row; }
		rows.filter(function(row) { return row.label === row.computedLabel; }).forEach(own);
		rows.forEach(own);

		var waiting	= rows.filter(function(row) { return row.computedLabel !== "" && owners[row.computedLabel] !== row; }),
			todo	= rows.filter(function(row) { return row.label !== row.computedLabel && waiting.indexOf(row) < 0; });

		waiting.forEach(function(row) { if (row.label === row.computedLabel) row.giveTerm(""); }); // loaded so

		function blocker(row) { return row.computedLabel === "" ? undefined : rows.find(function(other) { return other !== row && other.label === row.computedLabel; }); }
		function inCircle(row) // rows that exchange their terms
		{
			var other = blocker(row);
			for (var i = 0; i < todo.length && other && other !== row; i++)
				other = todo.indexOf(other) >= 0 ? blocker(other) : undefined;
			return other === row;
		}

		while (todo.length > 0)
		{
			var next = todo.find(function(row) { return !blocker(row); });
			if (next)
			{
				todo.splice(todo.indexOf(next), 1);
				next.giveTerm(next.computedLabel);
			}
			else if ((next = todo.find(inCircle)))
				next.giveTerm("\u2060" + next.label); // makes room for the others: a name no term has
			else
				break; // the term is still used by a row that waits itself
		}
	}

	// asked to the model: the items of the list follow later, and removed rows may still live for a while
	function _currentRows()
	{
		return list.columnsNames.map(function(key) { return list.getRowControl(key, "term"); })
								.filter(function(control) { return !!control; })
								.map(function(control) { return control.termRow; });
	}

	// Every variable is just a term again (a list that has its term gets it under that name), and the added terms go
	function clear()
	{
		for (var i = list.count - 1; i >= 0; i--)
		{
			var row = list.rowAt(i);
			if (row && row.isBase)	row.setDefaults();
			else					list.removeItem(i);
		}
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

	// The table is as high as its rows need; if it is given a lower height, the title and the button stay and the rows scroll.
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
				bottom:			resetButton.top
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

				ComponentsList // the variables, then the rows the user adds
				{
					id:					list
					name:				root.name
					source:				root.variablesList
					depends:			activeBox	// bound before the lists that use the terms
					addItemsAfterSource: root.allowAddedTerms
					addItemManually:	root.allowAddedTerms
					newItemValue:		"(term) 1"		// not the name of a column
					embedded:			true
					width:				parent.width	// also without rows: the + is in its middle
					rowSpacing:			root.rowSpacing
					addTooltip:			qsTr("Add a term: choose its variable, then its specification")
					removeTooltip:		qsTr("Remove this term (from every model)")
					rowComponent:		TermsSpecificationRow
					{
						table:			root
						isBase:			rowFromSource
						ownVariable:	rowFromSource ? rowValue : ""
						ownType:		rowType
					}
				}
			}
		}

		Connections
		{
			target: list.addIconItem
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

		Button
		{
			id:					resetButton
			anchors
			{
				bottom:			parent.bottom
				bottomMargin:	jaspTheme.contentMargin
				right:			parent.right
				rightMargin:	jaspTheme.contentMargin
			}
			text:				qsTr("Reset")
			toolTip:			qsTr("Clear the specifications: every variable is just a term again, and the added terms are removed.")
			onClicked:			root.clear()
		}
	}
}
