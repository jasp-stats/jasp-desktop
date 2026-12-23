import QtQuick
import JASP.Controls
import JASP
import QtQuick.Layouts
import QtQuick.Controls as QtControls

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

	implicitHeight		: listsHeight	// also while the terms table or a model full width replaces the lists: the page does not move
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

	// A TermsSpecification: its terms take the place of the variables of the available list. It replaces the lists while the
	// user specifies the terms.
	property var	termsSpecification:				null
	readonly property bool specified:				!!termsSpecification && termsSpecification.active
	property bool	specifying:						false	// the terms table is shown
	property int	expandedFactor:					-1		// the factor shown full width with its terms
	readonly property bool _showLists:				!specifying && expandedFactor < 0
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
		function onReset()				{ factorsForm.specify(false); }
	}

	function _followSpecification()
	{
		_followingSource				= true;
		availableVariablesList.source	= termsSpecification.termsSource;
		_followingSource				= false;
	}

	// By the user: the models keep their variables, as the terms of these variables or back
	function specify(on)
	{
		if (on !== specified)
		{
			var models = factorsTerms();
			if (on)
				models = models.map(function(terms) { return termsSpecification.initialTerms.map(function(term) { return [term]; }).concat(terms); });
			else
				models = models.map(function(terms)
				{
					return terms.map(function(term) { return term.map(termsSpecification.variableOf); }) // the intercept and the constants have no variable
								.filter(function(term) { return term.every(function(variable, i) { return variable !== "" && term.indexOf(variable) === i; }); });
				});

			termsSpecification.active = on;
			setFactorsTerms(models);

			if (!on)
				termsSpecification.clear();
		}
		specifying = on;
	}

	Button // in the bottom-right corner of the available list, muted until hovered
	{
		visible:		!!factorsForm.termsSpecification && factorsForm._showLists
		text:			qsTr("Specify")
		z:				availableVariablesList.z + 1
		opacity:		control.hovered ? 1 : 0.55
		anchors.bottom:	availableVariablesList.bottom
		anchors.right:	availableVariablesList.right
		anchors.margins: 6 * jaspTheme.uiScale
		anchors.rightMargin: 6 * jaspTheme.uiScale + (availableVariablesList.scrollBar.visible ? availableVariablesList.scrollBar.width : 0) // left of the scroll bar
		info:			factorsForm.termsSpecification ? qsTr("Specify the terms of the models: transform or code each variable, and define a variable several times with different specifications. The terms are then assigned to the models like variables, interactions included.") : "" // no help entry where there is no button
		onClicked:		factorsForm.specify(true)
	}

	FactorsFormModelView
	{
		factorsForm:	factorsForm
		factorIndex:	factorsForm.expandedFactor
		visible:		factorsForm.expandedFactor >= 0
		width:			parent.width
		height:			factorsForm.listsHeight
		anchors.top:	parent.top
		onBack:			factorsForm.expandedFactor = -1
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
		visible:		factorsForm._showLists
		width:			listWidth
		preferredHeight: listsHeight
		anchors.top:	parent.top
		anchors.left:	parent.left
    }
    
    Column 
    {
        id:             factorsFormColumn
        visible:        factorsForm._showLists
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
					implicitHeight:		factorsForm.factorListHeight // preferredHeight does not work when changing the language: the height is set to the implicitHeight
					implicitWidth:		listWidth
					isBound:			false
					listViewType:		allowInteraction ? JASP.Interaction : JASP.AssignedVariables
					addInteractionsByDefault: factorsForm.addInteractionsByDefault
					addAvailableVariablesToAssigned: index === assignAvailableVariablesToList && !factorsForm._followingSource
														&& !(factorsForm.specified && factorsForm.termsSpecification.addingTerm) // new variables only, not another term of one
					termsWithoutInteraction:	factorsForm.specified ? factorsForm.termsSpecification.termsWithoutInteraction : []

					onTitleIsChanged:	factorsForm.titleChanged(index, editableTitle)
				}

				Item // the expand icon in the top-right corner of the model's list: the model full width with its terms
				{
					parent:					factorList
					visible:				!!factorsForm.termsSpecification
					z:						10
					width:					12 * jaspTheme.uiScale
					height:					width
					anchors.top:			parent.top
					anchors.right:			parent.right
					anchors.topMargin:		3 * jaspTheme.uiScale
					anchors.rightMargin:	4 * jaspTheme.uiScale
					opacity:				expandMouseArea.containsMouse ? 1 : 0.55

					QtControls.ToolTip.text:				qsTr("Show this model's terms")
					QtControls.ToolTip.visible:				expandMouseArea.containsMouse
					QtControls.ToolTip.toolTip.background:	Rectangle { color: jaspTheme.tooltipBackgroundColor; radius: jaspTheme.borderRadius }

					Canvas // four corners
					{
						anchors.fill:	parent

						property color strokeColor:	jaspTheme.textEnabled
						onStrokeColorChanged:		requestPaint()	// another theme

						onPaint:
						{
							var c = getContext("2d"), w = width, h = height, k = Math.round(w * 0.38);
							c.reset();
							c.strokeStyle	= strokeColor;
							c.lineWidth		= Math.max(1.2, 1.4 * jaspTheme.uiScale);
							c.beginPath();
							c.moveTo(1, k);			c.lineTo(1, 1);			c.lineTo(k, 1);
							c.moveTo(w - k, 1);		c.lineTo(w - 1, 1);		c.lineTo(w - 1, k);
							c.moveTo(w - 1, h - k);	c.lineTo(w - 1, h - 1);	c.lineTo(w - k, h - 1);
							c.moveTo(k, h - 1);		c.lineTo(1, h - 1);		c.lineTo(1, h - k);
							c.stroke();
						}
					}

					MouseArea
					{
						id:				expandMouseArea
						anchors.fill:	parent
						hoverEnabled:	true
						cursorShape:	Qt.PointingHandCursor
						onClicked:		factorsForm.expandedFactor = index
					}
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
			}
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
