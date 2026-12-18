import QtQuick
import QtQuick.Controls
import QtQuick.Layouts
import JASP.Controls	as JaspControls
import JASP

// Top-of-datapanel window for the shown dataset (replaces the old bottom
// ComputeDataSetPanel): a description field, the dataset type (Data / R code /
// Constructor / the recipes Long-to-wide, Wide-to-long, Merge datasets), and the
// matching editor pane. Opened and closed via the dataset tab button
// (MainWindow::dataSetWindowVisible).

FocusScope
{
	id:						dataSetWindow

	function close()
	{
		mainWindow.dataSetWindowVisible = false
	}

	// Plain close: everything here is apply-driven (rCode only changes on Apply),
	// so unlike the FilterWindow there is nothing to save/discard on close.
	function requestClose()
	{
		close()
	}

	readonly property var		workspace:			dataSetPackage && dataSetPackage.workspace ? dataSetPackage.workspace : null
	readonly property var		shownDataSet:		workspace ? workspace.shownDataSet : null
	readonly property int		currentType:		shownDataSet ? shownDataSet.dataSetType : -1
	readonly property bool		isComputed:			shownDataSet && currentType !== computedDataSetTypeNotComputed

	//Collapsed = only the header strip is shown (the tab bar above the window also opens and
	//closes it, so this is just for peeking at the data without losing the pane).
	property bool				collapsed:			false
	property real				expandedHeight:		-1

	//The pane's height is FIXED per state (not content-derived): small for plain data, big for
	//the editor/constructor/recipe panes - see resizeToContent. The implicitHeight below is
	//only consulted in the creation frame: Component.onCompleted pins an explicit
	//SplitView.preferredHeight right away, and drags / collapse / expand / type switches write
	//it too, so the pinned value shadows the implicit from then on.
	readonly property real		contentHeight:		content.implicitHeight + 2 * jaspTheme.generalAnchorMargin
	implicitHeight:				contentHeight

	//The smallest useful size: just the header strip. Also the SplitView minimum (DataPanel),
	//so the user can shrink the pane down to exactly this by hand.
	readonly property real		collapsedHeight:	contentHeader.height + 2 * jaspTheme.generalAnchorMargin

	//Pin the pane to the state's fixed size: called when the window opens and when the type
	//switches. A manual drag or collapse/expand writes an explicit SplitView.preferredHeight
	//that is respected until the next pin.
	function resizeToContent()
	{
		var loader = parent
		if(loader && loader.SplitView)
			loader.SplitView.preferredHeight = (isComputed ? 400 : 120) * jaspTheme.uiScale
	}

	function toggleCollapsed()
	{
		collapsed = !collapsed

		//The window lives in the DataPanel's SplitView (as dataSetLoader's item): collapse
		//shrinks the pane to its header strip, expanding restores the previous height.
		var loader = parent
		if(loader && loader.SplitView)
		{
			if(collapsed)
			{
				expandedHeight = loader.height	//the pane's ACTUAL current height, however it was sized
				loader.SplitView.preferredHeight = collapsedHeight
			}
			else if(expandedHeight > 0)
				loader.SplitView.preferredHeight = expandedHeight
		}
	}

	//The shared input-filter row serves every single-input type; the merge pane manages
	//its own inputs instead (its first input becomes the hidden run anchor).
	readonly property bool		usesSharedInputFilter:	isComputed && currentType !== computedDataSetTypeMerge
	readonly property int		currentInputFilterId:
	{
		var parsed = parseInt(inputDropDown.currentValue)
		return isNaN(parsed) ? -1 : parsed
	}
	//The input dataset's columns with their real stored types: the recipe lists show the
	//type icon from this and compute a transform-on-demand override's "differs" state.
	readonly property list<var> inputColumnInfos:	usesSharedInputFilter && currentInputFilterId >= 0
								? workspace.dataSetColumnInfoByFilter(currentInputFilterId) : []

	//Recipe state, restored from constructorJson (the same shape the builders emit - the
	//pane state IS the stored shape, so restoring after an apply round-trips exactly).
	//Column entries are [{columnName, columnType?}]; columnType is the transform-on-demand
	//override the type icons set (absent = the column's own type).
	//The recipe params models live on the Workspace (longToWideParams / wideToLongParams /
	//mergeParams - proper QObjects, see recipeparamsmodel.h); the panes bind to them directly
	//and applyRecipe serializes them via workspace.recipeRequestJson.
	property string	recipeError:		""

	// exposed for the QML tests (tst_datasetwindow.qml)
	property alias dataSetTypeDropDown:	dataSetTypeDropDown
	property alias descriptionField:	descriptionField
	property alias dataSetConstructor:	dataSetConstructor
	property alias codeEditRectangle:	codeEditRectangle
	property alias codeEdit:			codeEdit
	property alias longToWideFilter:		longToWideFilter
	property alias longToWideIdList:		longToWideIdList
	property alias longToWideConditionList:	longToWideConditionList
	property alias longToWideMeasureList:	longToWideMeasureList
	property alias wideToLongIdList:		wideToLongIdList
	property alias wideToLongGroupsRepeater:	wideToLongGroupsRepeater
	property alias mergeInputsRepeater:			mergeInputsRepeater

// One filter bar per recipe pane (not per list): a name-contains field plus one toggle per
// column type, shared by every ColumnSelectList in the pane - the lists bind their filter
// state to it, so one filter narrows all of the pane's lists at once.
component RecipeFilterBar: RowLayout
{
	id:				filterBar

	property string	nameFilter:		""
	property bool	showScale:		true
	property bool	showOrdinal:	true
	property bool	showNominal:	true
	property bool	showDate:		true
	property bool	showDatetime:	true
	property bool	showCurrency:	true

	readonly property real	rowIconSize:	18 * jaspTheme.uiScale
	readonly property alias	toggleCount:	typeToggleRepeater.count

	//The type toggles' state lives in the bools above (QML does not track field writes on a
	//JS object), these helpers keep the Repeater and the lists declarative.
	function	typeShown(t)
	{
		//nominalText/unknown have no toggle and are always shown - the same convention as the
		//data table's toggles (datasettablemodel.cpp); the fall-through below is the currency
		//toggle, so they must be kept out of it.
		if(t !== columnTypeScale && t !== columnTypeOrdinal && t !== columnTypeNominal
			&& t !== columnTypeDate && t !== columnTypeDatetime && t !== columnTypeCurrency)
			return true

		return	t === columnTypeScale		? showScale
			:	t === columnTypeOrdinal		? showOrdinal
			:	t === columnTypeNominal		? showNominal
			:	t === columnTypeDate		? showDate
			:	t === columnTypeDatetime	? showDatetime
			:	showCurrency
	}

	function	toggleShown(t)
	{
		if(t === columnTypeScale)			showScale		= !showScale
		else if(t === columnTypeOrdinal)	showOrdinal		= !showOrdinal
		else if(t === columnTypeNominal)	showNominal		= !showNominal
		else if(t === columnTypeDate)		showDate		= !showDate
		else if(t === columnTypeDatetime)	showDatetime	= !showDatetime
		else								showCurrency	= !showCurrency
	}

	function	typeName(t)
	{
		return	t === columnTypeScale		? qsTr("scale")
			:	t === columnTypeOrdinal		? qsTr("ordinal")
			:	t === columnTypeNominal		? qsTr("nominal")
			:	t === columnTypeDate		? qsTr("date")
			:	t === columnTypeDatetime	? qsTr("date/time")
			:	qsTr("currency")
	}

	TextField
	{
	background: Rectangle
	{
		//JASP-themed: the style's default background is palette.base, which stays
		//light in dark mode - every bare TextField in this window draws its own
		color:			jaspTheme.controlBackgroundColor
		border.color:	jaspTheme.buttonBorderColor
		border.width:	1
		radius:			jaspTheme.borderRadius
	}
		Layout.fillWidth:	true
		placeholderText:	qsTr("Show columns")
		selectByMouse:		true
		font:				jaspTheme.font
		color:				jaspTheme.textEnabled
		placeholderTextColor:	jaspTheme.textDisabled
		onTextChanged:		filterBar.nameFilter = text
	}

	Repeater
	{
		id:		typeToggleRepeater
		model:	[columnTypeScale, columnTypeOrdinal, columnTypeNominal, columnTypeDate, columnTypeDatetime, columnTypeCurrency]

		JaspControls.MenuButton
		{
			required property int modelData

			readonly property bool		shown:		filterBar.typeShown(modelData)
			readonly property string	typeName:	filterBar.typeName(modelData)

			height:				filterBar.rowIconSize + 8 * jaspTheme.uiScale
			width:				height
			iconSource:			columnsModel ? columnsModel.getColumnIcon(modelData) : ""
			opacity:			shown ? 1 : 0.3
			toolTip:			shown ? qsTr("Hide %1 columns").arg(typeName) : qsTr("Show %1 columns").arg(typeName)
			onClicked:			filterBar.toggleShown(modelData)
		}
	}
}

// One reusable column-selection list for the recipe panes. Rows of [type icon, name,
// checkbox] flow horizontally (the panes are wide); the pane's RecipeFilterBar supplies the
// filter state (nameFilter + the type toggles), so one filter narrows all of a pane's
// lists at once.
//
// Clicking a row's type icon opens the type menu: all used column types (the order contract
// shared with the data table's toggles), each with its type icon and the current one checked.
// Picking one SETS that type for THAT entry - the transform-on-demand override: the generated
// R references the column at the requested type (the engine reinterprets the incoming data on
// demand) while the source dataset's stored type is untouched. The types a column cannot
// serve (date/datetime/currency on a string-based column) are disabled in the menu.
//
// The selection state lives in a C++ model (`selection`, a RecipeColumnEntries owned by
// Workspace's recipe params): toggles and type-override picks go through its mutators,
// and every row binding reads its `entries` property - so the rows stay in sync by
// construction, with no array juggling or binding re-arming in QML.
component ColumnSelectList: ColumnLayout
{
	id:				listRoot

	property string				listTitle:	""
	property list<var>		options:	[]			// [{name, type}] - the columns with their real stored types
	property RecipeColumnEntries selection:	null		// the model that owns the selection + overrides

	//filter state, supplied by the pane's RecipeFilterBar (one bar per pane, shared by its
	//lists): the name filter stays per-list (the tests set it directly), the type toggles
	//live on the bar and are consulted through `paneFilter`.
	property string			nameFilter:		""
	property RecipeFilterBar	paneFilter:	null

	readonly property real	rowIconSize:	18 * jaspTheme.uiScale

	//The test seam (and the checkbox onToggled body): flip one column's membership.
	function toggleOption(name)	{ if(selection) selection.toggle(name) }

	//Set a column's requested type directly (no more cycling): the generated R references the
	//column at the requested type and the engine reinterprets the stored values on demand
	//(see typeOverrideAllowed for what a column can serve).
	function setTypeOverride(name, type)
	{
		if(selection)
			selection.setOverride(name, type)
	}

	//Whether the row may offer `t` as an override for a column of real type `realType`: the
	//classic three transform through the labels path on any column, but date/datetime/currency
	//deliver through the numeric path (the storage-v2 reinterpretation at read), which a
	//string-based column cannot serve - those get the -disabled icon variant on its rows.
	function typeOverrideAllowed(t, realType)
	{
		if(t === columnTypeDate || t === columnTypeDatetime || t === columnTypeCurrency)
			return	realType === columnTypeScale	|| realType === columnTypeCurrency
				||	realType === columnTypeDate		|| realType === columnTypeDatetime
		return true
	}

	//The type the row's icon shows: the entry's override when set, else the real stored type.
	//(All these helpers read `selection.entries`, so the bindings using them re-evaluate
	//whenever the model changes.)
	function effectiveTypeOf(option)
	{
		var entries = selection ? selection.entries : []
		for(var i = 0; i < entries.length; i++)
			if(entries[i].columnName === option.name)
				return entries[i].columnType > 0 ? entries[i].columnType : option.type
		return option.type
	}

	//Whether the entry's requested type differs from the column's real one (the transformed icon).
	function overrideDiffers(name)
	{
		var entries = selection ? selection.entries : []
		var override = -1
		for(var i = 0; i < entries.length; i++)
			if(entries[i].columnName === name)
			{
				override = entries[i].columnType !== undefined ? entries[i].columnType : -1
				break
			}
		if(override <= 0)
			return false
		for(var j = 0; j < options.length; j++)
			if(options[j].name === name)
				return override !== options[j].type
		return true
	}

	function isChecked(name)
	{
		var entries = selection ? selection.entries : []
		for(var i = 0; i < entries.length; i++)
			if(entries[i].columnName === name)
				return true
		return false
	}

	readonly property list<var> filteredOptions: {
		var needle = nameFilter.toLowerCase()
		var out = []
		for(var i = 0; i < options.length; i++)
		{
			var option = options[i]
			if(needle !== "" && option.name.toLowerCase().indexOf(needle) < 0)		continue
			if(paneFilter && !paneFilter.typeShown(option.type))					continue
			out.push(option)
		}
		return out
	}

	Text
	{
		text:			listRoot.listTitle
		font:			jaspTheme.font
		color:			jaspTheme.textEnabled
	}

	Flow
	{
		Layout.fillWidth:	true
		spacing:			6 * jaspTheme.uiScale

		Repeater
		{
			model:	listRoot.filteredOptions

			CheckBox
			{
				id:					optionCheck
				required property var modelData

				checked:			listRoot.isChecked(modelData.name)
				onToggled:			listRoot.toggleOption(modelData.name)

				//No style-drawn indicator: the platform styles place it differently (the macOS
				//one centers it inside the control, under the content), so the box is drawn
				//here, JASP-themed, as the first element of the contentItem - the row geometry
				//is then entirely ours and identical in the app and the test harness. The
				//checkbox itself keeps its toggle/click/focus behavior.
				indicator: Item { implicitWidth: 0; implicitHeight: 0 }

				contentItem: Item
				{
					implicitWidth:	checkVisual.width + 4 * jaspTheme.uiScale + typeIcon.width + 4 * jaspTheme.uiScale + nameText.width
					implicitHeight:	Math.max(checkVisual.height, typeIcon.height, nameText.height)

					Rectangle
					{
						id:					checkVisual
						width:				20 * jaspTheme.uiScale
						height:				width
						anchors.verticalCenter:	parent.verticalCenter
						radius:				jaspTheme.borderRadius
						color:				optionCheck.checked ? jaspTheme.buttonBackgroundColor : jaspTheme.controlBackgroundColor
						border.color:		optionCheck.enabled ? (optionCheck.checked ? jaspTheme.buttonBackgroundColor : jaspTheme.borderColor) : jaspTheme.controlDisabledBackgroundColor
						border.width:		1

						Text
						{
							anchors.centerIn:	parent
							visible:			optionCheck.checked
							color:				jaspTheme.white
							text:				"\u2713"
							font:				jaspTheme.font
						}
					}

					Item
					{
						id:			typeIcon
						x:			checkVisual.width + 4 * jaspTheme.uiScale
						width:		listRoot.rowIconSize
						height:		listRoot.rowIconSize
						anchors.verticalCenter:	parent.verticalCenter

						Image
						{
							anchors.fill:		parent
							source:				columnsModel ? columnsModel.getColumnIcon(listRoot.effectiveTypeOf(optionCheck.modelData),
																							listRoot.overrideDiffers(optionCheck.modelData.name)) : ""
							sourceSize.width:	listRoot.rowIconSize
							sourceSize.height:	listRoot.rowIconSize
							mipmap:				true
						}

						MouseArea
						{
							anchors.fill:	parent
							onClicked:		typeMenu.popup(typeIcon, 0, typeIcon.height)
						}

						Menu
						{
							id:		typeMenu

							Repeater
							{
								model:	[columnTypeScale, columnTypeOrdinal, columnTypeNominal, columnTypeDate, columnTypeDatetime, columnTypeCurrency]

								MenuItem
								{
									required property int modelData

									text:			paneFilter ? paneFilter.typeName(modelData) : String(modelData)
									font:			jaspTheme.font
									enabled:		listRoot.typeOverrideAllowed(modelData, optionCheck.modelData.type)
									checkable:		true
									checked:		listRoot.effectiveTypeOf(optionCheck.modelData) === modelData
									onTriggered:
									{
										listRoot.setTypeOverride(optionCheck.modelData.name, modelData)

										//clicking an item toggles `checked` imperatively, which drops the
										//binding above; re-arm it, else a same-type pick leaves the current
										//type unchecked the next time the menu opens
										checked = Qt.binding(function() { return listRoot.effectiveTypeOf(optionCheck.modelData) === modelData })
									}
								}
							}
						}
					}

					Text
					{
						id:					nameText
						x:					typeIcon.x + typeIcon.width + 4 * jaspTheme.uiScale
						width:				Math.min(implicitWidth, 220 * jaspTheme.uiScale)
						anchors.verticalCenter:	parent.verticalCenter
						text:				optionCheck.modelData.name
						font:				jaspTheme.font
						color:				jaspTheme.textEnabled
						elide:				Text.ElideRight
					}
				}

				ToolTip.visible:	hovered
				ToolTip.text:		modelData.name
			}
		}
	}
}

	function applyDataSet()
	{
		if(!shownDataSet || !isComputed)
			return false

		switch(shownDataSet.dataSetType)
		{
		case computedDataSetTypeRCode:
			shownDataSet.rCode = codeEdit.text
			return true
		case computedDataSetTypeConstructorCode:
			dataSetConstructor.forceActiveFocus()
			dataSetConstructor.checkAndApply()	//writes back through onApplyRequested when complete
			return true
		case computedDataSetTypeLongToWide:	return applyRecipe()
		case computedDataSetTypeWideToLong:
			if(!workspace.wideToLongParams.levelsConsistent)
			{
				//the detailed version: names the groups and their derived levels
				recipeError = workspace.wideToLongParams.levelsWarning
				return false
			}
			return applyRecipe()
		case computedDataSetTypeMerge:
			if(workspace.mergeParams.warning !== "")
			{
				recipeError = workspace.mergeParams.warning
				return false
			}
			//Input 1's columns are generated bare: they resolve against the run's own input,
			//so the dataset's input IS input 1 (there is no separate input filter for merges).
			var anchorFilterId = workspace.mergeParams.input(0).filterId
			if(shownDataSet.defaultInputFilterId !== anchorFilterId)
				shownDataSet.defaultInputFilterId = anchorFilterId
			return applyRecipe()
		}

		return false
	}

	//The recipe params models serialize themselves: workspace.recipeRequestJson returns the
	//exact {"recipe": ..., "params": {...}} json that apply stores in constructorJson and feeds
	//generateRecipeRCode - one serialization owner, in C++.
	function applyRecipe()
	{
		if(!shownDataSet)
			return false

		var request = workspace.recipeRequestJson(shownDataSet.dataSetType)
		var result = workspace.generateRecipeRCode(request)

		if(result.error !== undefined)
		{
			recipeError = result.error
			return false
		}

		recipeError = ""
		shownDataSet.constructorJson	= request
		shownDataSet.rCode				= result.code
		return true
	}

	function syncFromShown()
	{
		descriptionField.text	= shownDataSet ? shownDataSet.description : ""
		codeEdit.text			= shownDataSet ? shownDataSet.rCode : ""
		workspace.syncRecipeParams()
		ensureMergeInputs()
	}

	//A merge pane never starts empty: two inputs, prefilled with the loaded datasets
	function ensureMergeInputs()
	{
		if(workspace && currentType === computedDataSetTypeMerge)
			workspace.mergeParams.ensureDefaultInputs()
	}

	onCurrentTypeChanged:
	{
		ensureMergeInputs()

		//A type switch re-pins the pane to the state's fixed size (see resizeToContent).
		//callLater so the repeater-driven pane content (merge inputs etc.) exists before the
		//pane height is pinned. While collapsed (or not yet shown) the pane keeps its size.
		if(visible && !collapsed)
			Qt.callLater(resizeToContent)
	}

	Connections
	{
		target:					workspace

		function onShownDataSetChanged()
		{
			dataSetWindow.syncFromShown()

			if(!dataSetWindow.shownDataSet)	//the shown dataset was deleted
				dataSetWindow.close()
		}
	}

	//The run chain can set rCode behind our back (dependent-dataset cascade, constructor
	//apply): keep the R editor in sync so switching to "R code" shows the current code.
	Connections
	{
		target:					shownDataSet

		function onRCodeChanged()
		{
			if(shownDataSet)
				codeEdit.text = shownDataSet.rCode
		}
		//NB: no resync on dataSetTypeChanged - the recipe pane edits survive switching to
		//another type and back (they are only replaced by the dataset's stored constructorJson
		//when the SHOWN DATASET changes, via syncFromShown above).
	}

	Component.onCompleted:
	{
		syncFromShown()
		//Pin the pane to the content right away: a previous open may have left an explicit
		//SplitView.preferredHeight on the loader (a manual drag), which would shadow this
		//window's implicitHeight.
		resizeToContent()
	}

	Rectangle
	{
		anchors.topMargin:	-1
		anchors.fill:		parent
		color:				jaspTheme.white
		border.color:		jaspTheme.uiBorder
		border.width:		1
		z:					-100
	}

	ColumnLayout
	{
		id:						content
		anchors.fill:			parent
		anchors.margins:		jaspTheme.generalAnchorMargin
		spacing:				6 * jaspTheme.uiScale

		// ---------- header (stays visible when collapsed) ----------
		RowLayout
		{
			id:					contentHeader
			Layout.fillWidth:	true

			Text
			{
				Layout.fillWidth:	true
				text:				shownDataSet ? qsTr("Dataset: ") + shownDataSet.title : qsTr("Dataset")
				font:				jaspTheme.fontGroupTitle
				color:				jaspTheme.textEnabled
				elide:				Text.ElideRight
			}

			JaspControls.HelpButton
			{
				id:					helpButton
				height:				30 * preferencesModel.uiScale
				width:				height
				buttonPadding:		2 * preferencesModel.uiScale
				toolTip:			qsTr("Open Documentation")
				//Context-sensitive: each tab opens its own help page; on the plain Data tab
				//the helpMD is empty and the button hides itself.
				helpMD:				dataSetWindow.currentType === computedDataSetTypeRCode				? allHelp.datasetrcode
									: dataSetWindow.currentType === computedDataSetTypeConstructorCode	? allHelp.datasetconstructor
									: dataSetWindow.currentType === computedDataSetTypeLongToWide		? allHelp.datasetlongtowide
									: dataSetWindow.currentType === computedDataSetTypeWideToLong		? allHelp.datasetwidetolong
									: dataSetWindow.currentType === computedDataSetTypeMerge			? allHelp.datasetmerge
									:	""
			}

			JaspControls.MenuButton
			{
				id:					collapseButton
				height:				30 * preferencesModel.uiScale
				width:				height
				radius:				height
				iconSource:			jaspTheme.iconPath + "collapse.png"
				rotation:			dataSetWindow.collapsed ? 0 : 180
				onClicked:			dataSetWindow.toggleCollapsed()
				toolTip:			dataSetWindow.collapsed ? qsTr("Expand dataset window") : qsTr("Collapse dataset window")
			}

			JaspControls.MenuButton
			{
				id:					closeButton
				height:				30 * preferencesModel.uiScale
				width:				height
				radius:				height
				iconSource:			jaspTheme.iconPath + "collapse.png"
				onClicked:			dataSetWindow.close()
				toolTip:			qsTr("Close dataset window")
			}
		}

		// ---------- everything below the header collapses ----------
		ColumnLayout
		{
			id:						collapsibleContent
			Layout.fillWidth:		true
			Layout.fillHeight:		true
			visible:				!dataSetWindow.collapsed
			spacing:				6 * jaspTheme.uiScale

		// ---------- description ----------
		TextField
		{
		background: Rectangle
		{
			//JASP-themed: the style's default background is palette.base, which stays
			//light in dark mode, so every bare TextField in this window draws its own
			color:			jaspTheme.controlBackgroundColor
			border.color:	jaspTheme.buttonBorderColor
			border.width:	1
			radius:			jaspTheme.borderRadius
		}
			id:						descriptionField
			Layout.fillWidth:		true
			placeholderText:		qsTr("Description")
			selectByMouse:			true
			font:					jaspTheme.font
			color:					jaspTheme.textEnabled
			placeholderTextColor:	jaspTheme.textDisabled
			onEditingFinished:		if(shownDataSet && text !== shownDataSet.description) shownDataSet.description = text
		}

		RowLayout
		{
			// ---------- dataset type ----------
			JaspControls.DropDown
			{
				id:						dataSetTypeDropDown
				//Layout.fillWidth:		true
				label:					qsTr("Dataset type")
				values:					workspace ? workspace.dataSetTypeOptions() : []
				currentValue:			shownDataSet ? shownDataSet.dataSetType : -1
				onValueChanged:
				{
					if(!shownDataSet)
						return
	
					//the dropdown hands values back as strings; the enum values are the ints
					var parsed = parseInt(currentValue)
					if(!isNaN(parsed) && parsed >= 0)
						workspace.setDataSetComputed(shownDataSet.name, parsed)
				}
			}
	
			// ---------- input filter (single-input computed types) ----------
			RowLayout
			{
				Layout.fillWidth:	true
				visible:			dataSetWindow.usesSharedInputFilter
	
				Text
				{
					text:			qsTr("Input filter")
					font:			jaspTheme.font
					color:			jaspTheme.textEnabled
				}
	
				JaspControls.DropDown
				{
					id:				inputDropDown
					Layout.fillWidth: true
					values:			workspace.inputFilterDropDownList
					startValue:		""
					currentValue:	shownDataSet && shownDataSet.defaultInputFilterId >= 0 ? String(shownDataSet.defaultInputFilterId) : ""
					onValueChanged:
					{
						if(shownDataSet && inputDropDown.currentValue.length > 0)
						{
							var filterId = parseInt(inputDropDown.currentValue)
							if(!isNaN(filterId) && filterId >= 0)
								shownDataSet.defaultInputFilterId = filterId
						}
					}
				}
			}
		}

		// ---------- easy constructor (Constructor type) ----------
		ScriptConstructor
		{
			id:						dataSetConstructor
			Layout.fillWidth:		true
			Layout.fillHeight:		true
			//content-derived sizing: the chrome builds on visibility, so its own implicit size is
			//not known beforehand - this preferred height is what the window sizes itself to
			Layout.preferredHeight:	340 * jaspTheme.uiScale
			visible:				dataSetWindow.currentType === computedDataSetTypeConstructorCode
			deferUntilVisible:		true
			clip:					true
			//without this the constructor runs in Filter mode: its apply then demands a set of
			//logicals and refuses the data.frame the dataset constructor is supposed to produce
			mode:					ScriptConstructorMode.ComputedDataSet

			constructorJson:		shownDataSet ? shownDataSet.constructorJson : ""
			//The constructor runs against the INPUT dataset's slice, so its columns are the
			//bare names: the palette sources them from the picker catalog's context entries
			//(the bound columns model would be the shown OUTPUT dataset's - the generated code
			//cannot reference those at all).
			bareColumnsFromContext:	true
			contextFilterId:		shownDataSet && shownDataSet.defaultInputFilterId >= 0 ? shownDataSet.defaultInputFilterId : -1

			onApplyRequested: function(json, rCode)
			{
				if(!shownDataSet)
					return

				shownDataSet.constructorJson	= json
				shownDataSet.rCode				= rCode
			}
		}

		// ---------- R code (R code type) ----------
		Rectangle
		{
			id:						codeEditRectangle
			Layout.fillWidth:		true
			Layout.fillHeight:		true
			//content-derived sizing: the editor's preferred height while it is visible (the
			//window's implicitHeight sums the panes' preferred heights, see above)
			Layout.preferredHeight:	280 * jaspTheme.uiScale
			visible:				dataSetWindow.currentType === computedDataSetTypeRCode
			color:					jaspTheme.white
			border.color:			jaspTheme.grayLighter
			border.width:			1

			TextArea
			{
				id:					codeEdit
				anchors.fill:		parent
				anchors.margins:	2
				placeholderText:	qsTr("data.frame(x = someColumn * 2, y = anotherColumn)")
				selectByMouse:		true
				wrapMode:			TextArea.WrapAtWordBoundaryOrAnywhere
				color:				jaspTheme.textEnabled
				font:				jaspTheme.fontRCode

				JaspControls.RSyntaxHighlighterQuick
				{
					textDocument:	codeEdit.textDocument
				}

				Keys.onEnterPressed:  (event)=> {
										if((event.modifiers & Qt.ControlModifier) || (event.modifiers & Qt.MetaModifier))
										{
											applyButton.forceActiveFocus();
											dataSetWindow.applyDataSet();
										}
									  }
			}
		}

		// ---------- long to wide ----------
		//The pane IS the Flickable: the scroll content is the ColumnLayout below (its
		//width is bound explicitly - Flickable content is not laid out). fillWidth keeps
		//it spanning the window (ColumnLayout children do not stretch by default),
		//fillHeight gives it the vertical space below the fixed rows.
		Flickable
		{
			id:					longToWidePane
			visible:			dataSetWindow.currentType === computedDataSetTypeLongToWide
			Layout.fillWidth:	true
			Layout.fillHeight:	true
			//content-derived sizing: show the pane's whole content when it fits, scroll when it
			//does not - capped at the old fixed pane height so the window can never become huge
			Layout.preferredHeight:	Math.min(longToWideContent.implicitHeight, Screen.desktopAvailableHeight / 3)
			contentWidth:		width
			contentHeight:		longToWideContent.implicitHeight
			clip:				true
			flickableDirection:	Flickable.VerticalFlick
			boundsBehavior:		Flickable.StopAtBounds

			ScrollBar.vertical: ScrollBar { }

			ColumnLayout
			{
				id:				longToWideContent
				width:			longToWidePane.width
				spacing:		6 * jaspTheme.uiScale

					RecipeFilterBar
					{
						id:					longToWideFilter
						Layout.fillWidth:	true
					}

					ColumnSelectList
					{
						id:			longToWideIdList
						listTitle:	qsTr("Id columns (one wide row per unique combination)")
						options:	dataSetWindow.inputColumnInfos
						selection:	workspace.longToWideParams.idColumns
						nameFilter:	longToWideFilter.nameFilter
						paneFilter:	longToWideFilter
					}

					ColumnSelectList
					{
						id:			longToWideConditionList
						listTitle:	qsTr("Condition columns (the levels become separate wide columns)")
						options:	dataSetWindow.inputColumnInfos
						selection:	workspace.longToWideParams.conditionColumns
						nameFilter:	longToWideFilter.nameFilter
						paneFilter:	longToWideFilter
					}

					ColumnSelectList
					{
						id:			longToWideMeasureList
						listTitle:	qsTr("Measure columns (the values spread over the conditions)")
						options:	dataSetWindow.inputColumnInfos
						selection:	workspace.longToWideParams.measureColumns
						nameFilter:	longToWideFilter.nameFilter
						paneFilter:	longToWideFilter
					}

					// preview of the generated wide columns; rename by editing the right-hand field
					Repeater
					{
						model:	longToWideContent.previewNames

						RowLayout
						{
							required property string modelData

							Text
							{
								//fixed width: every rename field starts at the same x (the labels vary in
								//length, so a variable-width label left the fields ragged)
								Layout.preferredWidth:	240 * jaspTheme.uiScale
								text:			modelData
								font:			jaspTheme.fontCode
								color:			jaspTheme.textEnabled
								elide:			Text.ElideRight
							}

							TextField
							{
							background: Rectangle
							{
								//JASP-themed: the style's default background is palette.base, which stays
								//light in dark mode - every bare TextField in this window draws its own
								color:			jaspTheme.controlBackgroundColor
								border.color:	jaspTheme.buttonBorderColor
								border.width:	1
								radius:			jaspTheme.borderRadius
							}
								Layout.fillWidth:	true
								font:				jaspTheme.font
								color:				jaspTheme.textEnabled
								selectByMouse:		true
								placeholderTextColor:	jaspTheme.textDisabled
								placeholderText:	qsTr("Custom name")
								text:				dataSetWindow.workspace.longToWideParams.renames[modelData] !== undefined ? dataSetWindow.workspace.longToWideParams.renames[modelData] : ""
								onEditingFinished:
								{
									//whole-map write on the renames property: QML only tracks property
									//assignments, not field writes on its value
									var renames = Object.assign({}, dataSetWindow.workspace.longToWideParams.renames)
									if(text === "" || text === modelData)	delete renames[modelData]
									else									renames[modelData] = text
									dataSetWindow.workspace.longToWideParams.renames = renames
								}
							}
						}
					}

					Text
					{
						Layout.fillWidth:	true
						visible:			longToWideContent.previewWarning !== ""
						wrapMode:			Text.Wrap
						font:				jaspTheme.font
						color:				jaspTheme.controlWarningTextColor
						text:				longToWideContent.previewWarning
					}

					readonly property list<var> previewNames: {
						var names = []
						var conditions = dataSetWindow.workspace.longToWideParams.conditionColumns.entries.map(e => e.columnName)
						var measures = dataSetWindow.workspace.longToWideParams.measureColumns.entries.map(e => e.columnName)
						if(!conditions.length || !measures.length || dataSetWindow.currentInputFilterId < 0)
							return names

						//the levels of every condition column; a column without labels (e.g. scale)
						//cannot be enumerated, so the preview bows out with a warning
						var levelSets = []
						for(var c = 0; c < conditions.length; c++)
						{
							var labels = dataSetWindow.workspace.columnLabelsByFilter(dataSetWindow.currentInputFilterId, conditions[c])
							if(!labels.length)
								return names
							levelSets.push(labels)
						}

						//cartesian product of the condition levels, joined with "_"; the preview
						//order matches reshape's wide output (levels outer, measures inner)
						var combos = [""]
						for(var s = 0; s < levelSets.length; s++)
						{
							var next = []
							for(var combo = 0; combo < combos.length; combo++)
								for(var level = 0; level < levelSets[s].length; level++)
									next.push(combos[combo].length ? combos[combo] + "_" + levelSets[s][level] : levelSets[s][level])
							combos = next
						}

						for(var combo2 = 0; combo2 < combos.length; combo2++)
							for(var m = 0; m < measures.length; m++)
								names.push(measures[m] + "." + combos[combo2])
						return names
					}

					readonly property string previewWarning: {
						var conditions = dataSetWindow.workspace.longToWideParams.conditionColumns.entries.map(e => e.columnName)
						if(!conditions.length || dataSetWindow.currentInputFilterId < 0)
							return ""
						for(var c = 0; c < conditions.length; c++)
							if(!dataSetWindow.workspace.columnLabelsByFilter(dataSetWindow.currentInputFilterId, conditions[c]).length)
								return qsTr("Condition columns need levels (nominal or ordinal) to preview the wide column names; the conversion itself runs on the data's values.")
						return ""
					}
			}
		}

		// ---------- wide to long ----------
		//The pane IS the Flickable: the scroll content is the ColumnLayout below (its
		//width is bound explicitly - Flickable content is not laid out). fillWidth keeps
		//it spanning the window (ColumnLayout children do not stretch by default),
		//fillHeight gives it the vertical space below the fixed rows.
		Flickable
		{
			id:					wideToLongPane
			visible:			dataSetWindow.currentType === computedDataSetTypeWideToLong
			Layout.fillWidth:	true
			Layout.fillHeight:	true
			//content-derived sizing (see longToWidePane)
			Layout.preferredHeight:	Math.min(wideToLongContent.implicitHeight, Screen.desktopAvailableHeight / 3)
			contentWidth:		width
			contentHeight:		wideToLongContent.implicitHeight
			clip:				true
			flickableDirection:	Flickable.VerticalFlick
			boundsBehavior:		Flickable.StopAtBounds

			ScrollBar.vertical: ScrollBar { }

			ColumnLayout
			{
				id:				wideToLongContent
				width:			wideToLongPane.width
				spacing:		6 * jaspTheme.uiScale

					RecipeFilterBar
					{
						id:					wideToLongFilter
						Layout.fillWidth:	true
					}

					ColumnSelectList
					{
						id:			wideToLongIdList
						listTitle:	qsTr("Id columns (kept as they are)")
						options:	dataSetWindow.inputColumnInfos
						selection:	workspace.wideToLongParams.idColumns
						nameFilter:	wideToLongFilter.nameFilter
						paneFilter:	wideToLongFilter
					}

					Repeater
					{
						id:		wideToLongGroupsRepeater
						model:	workspace.wideToLongParams.groupCount

						RowLayout
						{
							required property int index

							//the group's list, for the tests (tst_datasetwindow.qml)
							property alias groupList: wideToLongGroupList

							ColumnLayout
							{
								ColumnSelectList
								{
									id:			wideToLongGroupList
									listTitle:	{
										var meta = workspace.wideToLongParams.deriveGroupMeta(workspace.wideToLongParams.group(index).measureColumns.entries)
										return meta.valueName.length ? qsTr("Measure columns of '%1' (levels: %2)").arg(meta.valueName).arg(meta.levels.join(", "))
																		: qsTr("Measure columns (group %1)").arg(index + 1)
									}
									options:	dataSetWindow.inputColumnInfos
									selection:	workspace.wideToLongParams.group(index).measureColumns
									nameFilter:	wideToLongFilter.nameFilter
									paneFilter:	wideToLongFilter
								}
							}

							JaspControls.MenuButton
							{
								height:				30 * preferencesModel.uiScale
								width:				height
								radius:				height
								iconSource:			jaspTheme.iconPath + "close-button.png"
								toolTip:			qsTr("Remove this measure group")
								onClicked:			workspace.wideToLongParams.removeGroup(index)
							}
						}
					}

					JaspControls.RectangularButton
					{
						text:		qsTr("Add measure group")
						onClicked:	workspace.wideToLongParams.addGroup()
					}

					RowLayout
					{
						Layout.fillWidth:	true

						Text
						{
							text:			qsTr("Levels column name")
							font:			jaspTheme.font
							color:			jaspTheme.textEnabled
						}

						TextField
						{
						background: Rectangle
						{
							//JASP-themed: the style's default background is palette.base, which stays
							//light in dark mode - every bare TextField in this window draws its own
							color:			jaspTheme.controlBackgroundColor
							border.color:	jaspTheme.buttonBorderColor
							border.width:	1
							radius:			jaspTheme.borderRadius
						}
							Layout.fillWidth:	true
							font:				jaspTheme.font
							color:				jaspTheme.textEnabled
							selectByMouse:		true
							placeholderTextColor:	jaspTheme.textDisabled
							text:				workspace.wideToLongParams.keyColumnName
							onEditingFinished:	workspace.wideToLongParams.keyColumnName = text
						}
					}

					Text
					{
						Layout.fillWidth:	true
						visible:			workspace.wideToLongParams.levelsWarning !== ""
						wrapMode:			Text.Wrap
						font:				jaspTheme.font
						color:				jaspTheme.controlWarningTextColor
						text:				workspace.wideToLongParams.levelsWarning
					}
			}
		}

		// ---------- merge ----------
		//The pane IS the Flickable: the scroll content is the ColumnLayout below (its
		//width is bound explicitly - Flickable content is not laid out). fillWidth keeps
		//it spanning the window (ColumnLayout children do not stretch by default),
		//fillHeight gives it the vertical space below the fixed rows.
		Flickable
		{
			id:					mergePane
			visible:			dataSetWindow.currentType === computedDataSetTypeMerge
			Layout.fillWidth:	true
			Layout.fillHeight:	true
			//content-derived sizing (see longToWidePane)
			Layout.preferredHeight:	Math.min(mergeContent.implicitHeight, Screen.desktopAvailableHeight / 3)
			contentWidth:		width
			contentHeight:		mergeContent.implicitHeight
			clip:				true
			flickableDirection:	Flickable.VerticalFlick
			boundsBehavior:		Flickable.StopAtBounds

			ScrollBar.vertical: ScrollBar { }

			ColumnLayout
			{
				id:				mergeContent
				width:			mergePane.width
				spacing:		6 * jaspTheme.uiScale

					Text
					{
						Layout.fillWidth:	true
						wrapMode:			Text.Wrap
						font:				jaspTheme.font
						color:				jaspTheme.textEnabled
						text:				qsTr("Combine datasets side by side: rows are matched on the key columns (for instance a participant id), and every input adds the columns you include.")
					}

					Repeater
					{
						id:		mergeInputsRepeater
						model:	workspace.mergeParams.inputCount

						ColumnLayout
						{
							id:					mergeInputItem
							required property int index
							Layout.fillWidth:	true

							readonly property var	mergeInput:		workspace.mergeParams.input(index)
							readonly property var	columnInfos:	mergeInput.filterId >= 0 ? dataSetWindow.workspace.dataSetColumnInfoByFilter(mergeInput.filterId) : []
							//the key columns are carried by the keys already, so they are not offered again
							readonly property var	nonKeyInfos:
							{
								var keys = mergeInput.keyColumns.entries
								var out = []
								for(var i = 0; i < columnInfos.length; i++)
								{
									var isKey = false
									for(var k = 0; k < keys.length; k++)
										if(keys[k].columnName === columnInfos[i].name)
											isKey = true
									if(!isKey)
										out.push(columnInfos[i])
								}
								return out
							}

							//the input's two lists, for the tests (tst_datasetwindow.qml)
							property alias keysList:	mergeKeysList
							property alias columnsList:	mergeColumnsList

							RowLayout
							{
								Layout.fillWidth:	true

								JaspControls.DropDown
								{
									Layout.fillWidth:	true
									label:				qsTr("Input %1").arg(index + 1)
									//never the merged dataset itself: it cannot read its own output
									values:				dataSetWindow.workspace.inputFilterDropDownList
									startValue:			""
									currentValue:		workspace.mergeParams.input(index).filterId >= 0 ? String(workspace.mergeParams.input(index).filterId) : ""
									//activated (not valueChanged): only a USER selection may change the
									//input - an init-time value coercion must not clobber it (and would
									//cycle this repeater's model binding)
									onActivated: function(index2)
									{
										var parsed = parseInt(values[index2].value)
										if(isNaN(parsed) || parsed < 0 || parsed === workspace.mergeParams.input(index).filterId)
											return

										workspace.mergeParams.setInputFilter(index, parsed)
									}
								}

								JaspControls.DropDown
								{
									visible:			index > 0
									label:				qsTr("Keep rows")
									values:				[ { label: qsTr("Only matching rows"),			value: "inner" },
														  { label: qsTr("All rows of the first dataset"), value: "left" },
														  { label: qsTr("All rows of this dataset"),	value: "right" },
														  { label: qsTr("All rows of both"),			value: "full" } ]
									currentValue:		workspace.mergeParams.input(index).joinType
									onActivated:		function(index2) { workspace.mergeParams.input(index).joinType = values[index2].value }
								}

								JaspControls.MenuButton
								{
									height:				30 * preferencesModel.uiScale
									width:				height
									radius:				height
									iconSource:			jaspTheme.iconPath + "close-button.png"
									toolTip:			qsTr("Remove this input")
									//two inputs is the minimum of a merge
									visible:			workspace.mergeParams.inputCount > 2
									onClicked:			workspace.mergeParams.removeInput(index)
								}
							}

							//one filter bar per input: it narrows this input's two lists at once
							//(same shape as the single-input panes)
							RecipeFilterBar
							{
								id:					mergeInputFilter
								Layout.fillWidth:	true
							}

							ColumnSelectList
							{
								id:			mergeKeysList
								Layout.fillWidth:	true
								listTitle:	index === 0 ? qsTr("Match rows on (key columns)") : qsTr("Match rows on (key columns, in the same order as input 1)")
								options:	mergeInputItem.columnInfos
								selection:	mergeInputItem.mergeInput.keyColumns
								nameFilter:	mergeInputFilter.nameFilter
								paneFilter:	mergeInputFilter
							}

							ColumnSelectList
							{
								id:			mergeColumnsList
								Layout.fillWidth:	true
								listTitle:	qsTr("Columns to include")
								options:	mergeInputItem.nonKeyInfos
								selection:	mergeInputItem.mergeInput.columns
								nameFilter:	mergeInputFilter.nameFilter
								paneFilter:	mergeInputFilter
							}

							Rectangle
							{
								Layout.fillWidth:	true
								Layout.topMargin:	4 * jaspTheme.uiScale
								height:				1
								color:				jaspTheme.uiBorder
							}
						}
					}

					JaspControls.RectangularButton
					{
						text:		qsTr("Add input dataset")
						onClicked:	workspace.mergeParams.addInput()
					}

					Text
					{
						Layout.fillWidth:	true
						visible:			workspace.mergeParams.warning !== ""
						wrapMode:			Text.Wrap
						font:				jaspTheme.font
						color:				jaspTheme.controlWarningTextColor
						text:				workspace.mergeParams.warning
					}
			}
		}

		//In plain-data mode every computed pane above is hidden and nothing else fills the
		//window: this spacer exists only for that mode (invisible items are excluded from the
		//layout, so the gate is what makes it take the space exactly there).
		Item
		{
			Layout.fillHeight:	true
			visible:			dataSetWindow.currentType === computedDataSetTypeNotComputed
		}

		// live validation of the qualified references in the R code as typed
		// (the scanner's first typed error). Non-blocking: it warns, the run itself still
		// fails loudly at the engine when a reference cannot resolve there.
		Text
		{
			id:					refWarning
			Layout.fillWidth:	true
			visible:			dataSetWindow.currentType === computedDataSetTypeRCode && refValidator.error !== ""
			wrapMode:			Text.Wrap
			font:				jaspTheme.fontCode
			color:				jaspTheme.controlWarningTextColor
			text:				qsTr("Note: ") + refValidator.error
		}

		// ---------- apply + error ----------
		RowLayout
		{
			Layout.fillWidth:	true
			visible:			dataSetWindow.isComputed

			JaspControls.RectangularButton
			{
				id:				insertColumnRefButton
				visible:		dataSetWindow.currentType === computedDataSetTypeRCode
				text:			qsTr("Insert reference")
				toolTip:		qsTr("Insert a column reference from another dataset or filter")
				onClicked:		refPicker.openForInsertion()
			}

			JaspControls.RectangularButton
			{
				id:					applyButton
				text:				qsTr("Apply dataset")
				Layout.alignment:	Qt.AlignRight
				onClicked:			dataSetWindow.applyDataSet()
				Layout.fillWidth:	true
			}

			Text
			{
				Layout.fillWidth: true
				visible:		dataSetWindow.recipeError !== "" || (shownDataSet && shownDataSet.error.length > 0)
				text:			dataSetWindow.recipeError !== "" ? dataSetWindow.recipeError : (shownDataSet ? shownDataSet.error : "")
				color:			jaspTheme.red
				font:			jaspTheme.fontCode
				wrapMode:		Text.Wrap
			}
			}
		}
	}

	// outward-reference support for the dataset R code. The input-filter DropDown above is THE
	// fallback encoder selection for bare names in this editor (the "input filter" row): the

	JaspControls.QualifiedColumnPicker
	{
		id:					refPicker
		target:				codeEdit
		workspace:			workspace
		contextFilterId:	shownDataSet && shownDataSet.defaultInputFilterId >= 0 ? shownDataSet.defaultInputFilterId : -1
	}
}
