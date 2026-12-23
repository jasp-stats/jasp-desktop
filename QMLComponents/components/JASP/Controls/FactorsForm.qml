import QtQuick
import JASP.Controls
import JASP
import QtQuick.Layouts

/*!
    \qmltype FactorsForm
    \inqmlmodule JASP.Controls 1.0
    \brief A form for defining latent factors by assigning observed variables.

    Combines an AvailableVariablesList with dynamically created FactorsList panels.
    Users can add or remove factors and assign variables to each using assign buttons.
    Commonly used in Exploratory/Confirmatory Factor Analysis.

    \section1 R Binding

    \list
    \li \b{R Type:} list (one entry per factor containing name, title, and assigned variable names)
    \li \b{Default:} One empty factor
    \endlist

    \section1 Properties

    \list
    \li \b name (string) - R option name this control binds to. Default: "".
    \li \b availableVariablesListName (string) - Name of the available variables source. Default: "allAvailableVariables".
    \li \b allowedColumns (array) - Column types allowed for assignment. Default: ["scale"].
    \li \b initNumberFactors (int) - Initial number of factor lists shown. Default: 1.
    \li \b baseName (string) - Base name for factor R option keys (not translated). Default: "Factor".
    \li \b baseTitle (string) - Base display title for factors (translated). Default: "Factor".
    \li \b startIndex (int) - Starting index for factor numbering. Default: 1.
    \li \b allowInteraction (bool) - Allow interaction terms in factor lists. Default: false.
    \li \b allowTypeChange (bool) - Allow changing variable type icons. Default: false.
    \li \b addInteractionsByDefault (bool) - Automatically add interactions. Default: false.
    \li \b nested (bool) - Use nested factor structure. Default: false.
    \endlist

    \section1 Inherited Properties

    \list
    \li \b enabled (bool) - Whether the control is interactive. Default: true.
    \li \b visible (bool) - Whether the control is visible. Default: true.
    \li \b info (string) - Info that will be used by tooltip and to generate the help. Default: "".
    \li \b toolTip (string) - This property overwrite info property, in order to display a simpler tooltip text. Default: "".
    \endlist

    \section1 Example

    \qml
    FactorsForm {
        name: "factors"
        initNumberFactors: 2
        allowedColumns: ["scale"]
    }
    \endqml
*/
FactorsFormBase
{
	id:					   factorsForm

	implicitHeight		: listsHeight	// also while the terms table replaces the lists: the page does not move
	implicitWidth		: jaspForm.width
	height				: implicitHeight
	width				: implicitWidth
	Layout.columnSpan	: parent.columns
	optionKey			: allowInteraction ? "components" : "indicators" // The option has the name, the title and the terms of each VariablesList: optionKey gives the key name for the terms.


	property string availableVariablesListName:		"allAvailableVariables"
	property alias	availableVariablesList:			availableVariablesList
	property var	allowedColumns:					["scale"]
	property int    listWidth:						parent.width * 2 / 5
	property int    factorListHeight:				(jaspTheme.defaultVariablesFormHeight - factorButtons.height) / 3 - factorsFormColumn.spacing
	property int	assignAvailableVariablesToList:	allowInteraction ? (initNumberFactors - 1) : -1 // If interaction is used, set automatically the available variables to the last assigned variables list
	property bool	allowTypeChange:				false
	property bool	addInteractionsByDefault:		false
	property alias	keepAvailableVariables:			availableVariablesList.keepVariablesWhenMoved
	readonly property int listsHeight:				jaspTheme.defaultVariablesFormHeight + Math.max((factorsFormRepeater.count - 3), 0) * (factorsForm.factorListHeight + factorsFormColumn.spacing)

	// The list of a factor is as high as its terms need, but not lower than factorListHeight: the lists share the height of
	// this form, and those that need more than their share (_factorListMaxHeight) scroll.
	property real	_factorListMaxHeight:			factorListHeight

	function _shareListsHeight()
	{
		var heights = [], rest = listsHeight - factorButtons.height;
		for (var i = 0; i < factorsFormRepeater.count; i++)
		{
			var item = factorsFormRepeater.itemAt(i);
			if (!item) return; // still being filled: onItemAdded comes for it
			heights.push(Math.max(item.factorList.contentHeight, factorListHeight));
			rest -= factorsFormColumn.spacing;
		}

		heights.sort(function(a, b) { return a - b; });
		while (heights.length > 0 && heights[0] <= rest / heights.length)
			rest -= heights.shift(); // what this list leaves goes to the others

		_factorListMaxHeight = heights.length > 0 ? Math.floor(rest / heights.length) : listsHeight;
	}

	onListsHeightChanged:		Qt.callLater(_shareListsHeight)
	onFactorListHeightChanged:	Qt.callLater(_shareListsHeight)

	// A TermsSpecification: its terms take the place of the variables of the available list. It replaces the lists while the
	// user specifies the terms.
	property var	termsSpecification:				null
	readonly property bool specified:				!!termsSpecification && termsSpecification.active
	property bool	specifying:						false	// the terms table is shown
	property bool	_followingSource:				false	// the available list gets another source: its terms are not new variables

	depends:		termsSpecification ? termsSpecification.controls : undefined
	termsAreLabels:	specified
	initialTerms:	specified ? termsSpecification.initialTerms : []

	onTermsSpecificationChanged:
	{
		if (!termsSpecification) return;

		termsSpecification.host		= factorsForm;
		termsSpecification.parent	= factorsForm;
		termsSpecification.z		= 1;
		termsSpecification.width	= Qt.binding(function() { return factorsForm.width; });
		termsSpecification.height	= Qt.binding(function() { return factorsForm.listsHeight; });
		termsSpecification.visible	= Qt.binding(function() { return factorsForm.specifying; });
	}

	Component.onCompleted:
	{
		if (!termsSpecification) return;

		if (termsSpecification.variablesList.length === 0)
			termsSpecification.variables = availableVariablesList.source;
		_followSpecification();
	}

	// Options of before the specification, or that do not know it (R syntax, RPC), have models of variables
	onInitializedChanged:
		if (initializedWithValue && specified && !termsSpecification.initializedWithValue
			&& !factorsTerms().some(function(terms) { return terms.some(function(term) { return termsSpecification.initialTerms.indexOf(term[0]) >= 0; }); }))
			termsSpecification.active = false;

	Connections
	{
		target: factorsForm.termsSpecification
		function onTermsSourceChanged()	{ factorsForm._followSpecification(); }
		function onBack()				{ factorsForm.specifying = false; }
		function onReset()				{ factorsForm.resetSpecification(); }
	}

	function _followSpecification()
	{
		_followingSource				= true;
		availableVariablesList.source	= termsSpecification.termsSource;
		_followingSource				= false;
	}

	// Shows the terms table. Models of variables become models of the terms of these variables.
	function specify()
	{
		if (!specified)
		{
			var models = factorsTerms().map(function(terms) { return termsSpecification.initialTerms.map(function(term) { return [term]; }).concat(terms); });
			termsSpecification.active = true;
			setFactorsTerms(models);
		}
		specifying = true;
	}

	// Every variable is a plain term again, also in the models: these keep their intercept, and lose the constants
	function resetSpecification()
	{
		var plain = function(label) { return termsSpecification.initialTerms.indexOf(label) >= 0 ? label : termsSpecification.variableOf(label); };
		var models = factorsTerms().map(function(terms)
		{
			return terms.map(function(term) { return term.map(plain); })
						.filter(function(term) { return term.every(function(variable, i) { return variable !== "" && term.indexOf(variable) === i; }); });
		});

		termsSpecification.clear();
		setFactorsTerms(models);
	}

	Button // in the bottom-right corner of the available list
	{
		visible:		!!factorsForm.termsSpecification && !factorsForm.specifying
		text:			qsTr("Specify")
		z:				availableVariablesList.z + 1
		anchors.bottom:	availableVariablesList.bottom
		anchors.right:	availableVariablesList.right
		anchors.margins: 6 * jaspTheme.uiScale
		anchors.rightMargin: 6 * jaspTheme.uiScale + (availableVariablesList.scrollBar.visible ? availableVariablesList.scrollBar.width : 0) // left of the scroll bar
		info:			factorsForm.termsSpecification ? qsTr("Specify the terms of the models: transform or code each variable, and define a variable several times with different specifications. The terms are then assigned to the models like variables, interactions included.") : "" // no help entry where there is no button
		onClicked:		factorsForm.specify()
	}

	Binding // with a specification the models are independent: a term may go into several
	{
		when:		!!factorsForm.termsSpecification
		target:		availableVariablesList
		property:	"keepVariablesWhenMoved"
		value:		factorsForm.specified || factorsForm.allowInteraction
		restoreMode: Binding.RestoreNone
	}

	AvailableVariablesList
	{
		id:				availableVariablesList
		name:			availableVariablesListName
		visible:		!factorsForm.specifying
		width:			listWidth
		preferredHeight: listsHeight
		anchors.top:	parent.top
		anchors.left:	parent.left
    }
    
    Column 
    {
        id:             factorsFormColumn
        visible:        !factorsForm.specifying
        spacing:        10 
        width:          parent.width * 3 / 5
		anchors.top:	parent.top
		anchors.right:	parent.right

        Repeater 
        {
            id: factorsFormRepeater
			model: factorsForm.model
			RowLayout
            {
				property alias	factorList		: factorList
				property alias	button			: button
				property bool	isDynamic		: true

                spacing: 0
				AssignButton
                {
					id: button
					name: "Factor form"
                    Layout.leftMargin:  (factorsFormColumn.width / 3 - width) / 2
                    Layout.rightMargin: (factorsFormColumn.width / 3 - width) / 2
					leftSource:         factorsForm.availableVariablesList
					rightSource:        factorList

					Component.onDestruction:
					{
						availableVariablesList.activeFocusChanged.disconnect(button.setIconToRight);
					}

                }
				FactorsList
                {
					id:					factorList
					name:               factorName
					editableTitle:      factorTitle
					dropKeys:			availableVariablesListName
					//dropMode:			JASP.DropReplace
					allowedColumns:     factorsForm.allowedColumns
					allowTypeChange:	factorsForm.allowTypeChange
					readonly property real contentHeight: itemTitle.height + itemGridView.count * itemGridView.cellHeight + 2 * itemGridView.anchors.margins
					onContentHeightChanged: Qt.callLater(factorsForm._shareListsHeight)
					implicitHeight:		Math.max(factorsForm.factorListHeight, Math.min(contentHeight, factorsForm._factorListMaxHeight)) // preferredHeight does not work when changing the language: the height is set to the implicitHeight
					implicitWidth:		listWidth
					isBound:			false
					listViewType:		allowInteraction ? JASP.Interaction : JASP.AssignedVariables
					addInteractionsByDefault: factorsForm.addInteractionsByDefault
					addAvailableVariablesToAssigned: index === assignAvailableVariablesToList && !factorsForm._followingSource
														&& !(factorsForm.specified && factorsForm.termsSpecification.addingTerm) // new variables only, not another term of one
					termsWithoutInteraction:	factorsForm.specified ? factorsForm.termsSpecification.termsWithoutInteraction : []

					onTitleIsChanged:	factorsForm.titleChanged(index, editableTitle)
				}
			}
			onItemAdded: (index, item) =>
			{
				availableVariablesList.dropKeys.push(item.factorList.name);
				for (let i = 0; i < index; i++)
				{
					itemAt(i).factorList.dropKeys.push(item.factorList.name)
					item.factorList.dropKeys.push(itemAt(i).factorList.name)
				}

				item.factorList.activeFocusChanged.connect(item.button.setIconToLeft);
				availableVariablesList.activeFocusChanged.connect(item.button.setIconToRight);
				factorsForm.factorAdded(index, item.factorList);
				Qt.callLater(factorsForm._shareListsHeight);
			}
			onItemRemoved:	Qt.callLater(factorsForm._shareListsHeight)
        }

        Row 
        {
			id:						factorButtons
			anchors.right:			parent.right
			anchors.rightMargin:	(listWidth - copyButton.width * 2 - spacing) / 2
			spacing:				2

			MenuButton
			{
				id:					copyButton
				width:				height
				iconSource:			jaspTheme.iconPath + "/round_addition.png"
				onClicked:			factorsForm.addFactor()
				toolTip:			qsTr("Add a %1").arg(baseTitle)
				radius:				height
			}

			MenuButton
			{
				id:					closeButton
				width:				height
				iconSource:			jaspTheme.iconPath + "close-button.png"
				opacity:			enabled ? 1 : .5
				enabled:			factorsFormRepeater.count > initNumberFactors
				onClicked:			factorsForm.removeFactor()
				toolTip:			qsTr("Remove last %1").arg(baseTitle)
				radius:				height
			}
        }
        
	}
}
