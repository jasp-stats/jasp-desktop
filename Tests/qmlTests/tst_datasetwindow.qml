import QtQuick
import QtTest
import JASP
// The Widgets components live in the app's qrc (JASPDesktopLib), not in an importable
// module for this harness - import the qrc directory directly.
import "qrc:/components/JASP/Widgets"

// Smoke + wiring tests for DataSetWindow (the dataset constructor / R code / recipe
// window at the top of the data panel). The harness has no MainWindow, but the package
// stub exposes the real Workspace singleton (see testqml.cpp), so the window binds to
// actual data and the recipe panes' wiring can be driven: the panes themselves stay
// invisible (the qmltest harness is window-less and swallows `visible` writes), but the
// lists' toggle/override functions and the apply/codegen path are pure JS/C++ and run
// fine - and prove close() routes through MainWindow::dataSetWindowVisible.
TestCase
{
	name:		"TestDataSetWindow"
	width:		900
	height:		600
	when:		windowShown

	DataSetWindow
	{
		id:		win
		width:	900
		height:	600
	}

	//Switch the shown dataset to a computed type (and back in the caller's finally):
	//the type change itself no longer resets the recipe state (pane edits survive type
	//switches now), so the helper re-syncs explicitly to start from the stored shape.
	function useType(type)
	{
		var shown = dataSetPackage.workspace.shownDataSet
		verify(shown !== null && shown !== undefined)
		dataSetPackage.workspace.setDataSetComputed(shown.name, type)
		compare(win.currentType, type)
		dataSetPackage.workspace.syncRecipeParams()
		return shown
	}

	function resetType(shown)
	{
		dataSetPackage.workspace.setDataSetComputed(shown.name, computedDataSetTypeNotComputed)
		compare(win.currentType, computedDataSetTypeNotComputed)
	}

	function firstColumnName()
	{
		verify(win.inputColumnInfos.length > 0, "The input dataset has no columns")
		return win.inputColumnInfos[0].name
	}

	function test_checklist_filter_keeps_hidden_selection()
	{
		//The selection is stored by name in the entries array, so filtering the options
		//must never drop a checked column that the filter currently hides.
		var shown = useType(computedDataSetTypeLongToWide)
		try
		{
			var col = firstColumnName()
			verify(win.inputColumnInfos.length > 1, "Need a second column for this test")
			var other = win.inputColumnInfos[1].name

			win.longToWideIdList.toggleOption(col)
			win.longToWideIdList.toggleOption(other)
			compare(win.workspace.longToWideParams.idColumns.entries.length, 2)

			win.longToWideIdList.nameFilter = other	//only `other` matches now: `col` is hidden
			verify(win.longToWideIdList.filteredOptions.length === 1)
			verify(win.longToWideIdList.filteredOptions[0].name === other)

			win.longToWideIdList.toggleOption(other)	//toggle the visible one off
			compare(win.workspace.longToWideParams.idColumns.entries.length, 1)
			compare(win.workspace.longToWideParams.idColumns.entries[0].columnName, col)	//the hidden one survived
		}
		finally
		{
			win.longToWideIdList.nameFilter = ""
			resetType(shown)
		}
	}

	function test_checklist_type_override_flows_into_code()
	{
		//The type icons set a per-entry override directly (no more cycling): the generated R
		//must reference the column at the requested type (transform on demand), while the
		//entry stays a plain params object - the source dataset is never touched.
		var shown = useType(computedDataSetTypeLongToWide)
		try
		{
			var col = firstColumnName()

			win.longToWideIdList.toggleOption(col)
			compare(win.workspace.longToWideParams.idColumns.entries.length, 1)
			verify(win.workspace.longToWideParams.idColumns.entries[0].columnType === undefined)	//no override yet

			win.longToWideIdList.setTypeOverride(col, columnTypeScale)
			compare(win.workspace.longToWideParams.idColumns.entries[0].columnType, columnTypeScale)
			win.longToWideIdList.setTypeOverride(col, columnTypeOrdinal)
			compare(win.workspace.longToWideParams.idColumns.entries[0].columnType, columnTypeOrdinal)
			win.longToWideIdList.setTypeOverride(col, columnTypeNominal)
			compare(win.workspace.longToWideParams.idColumns.entries[0].columnType, columnTypeNominal)

			//with the override at nominal the bare reference gets the constructor's wrap
			win.longToWideConditionList.toggleOption(col)
			win.longToWideMeasureList.toggleOption(col)
			var result = dataSetPackage.workspace.generateRecipeRCode(dataSetPackage.workspace.recipeRequestJson(computedDataSetTypeLongToWide))
			verify(result.error === undefined, "codegen failed: " + result.error)
			verify(result.code.indexOf("as.character(" + col + ".nominal)") >= 0, "The nominal override is not in the generated code:\n" + result.code)

			//an ordinal override wraps with as.integer
			win.longToWideIdList.setTypeOverride(col, columnTypeOrdinal)
			result = dataSetPackage.workspace.generateRecipeRCode(dataSetPackage.workspace.recipeRequestJson(computedDataSetTypeLongToWide))
			verify(result.code.indexOf("as.integer(" + col + ".ordinal)") >= 0, "The ordinal override is not in the generated code:\n" + result.code)

			//the numeric-like types emit the bare `Name.Type` token: the engine reinterprets the
			//stored values at the requested type, so there is no wrap
			win.longToWideIdList.setTypeOverride(col, columnTypeDate)
			result = dataSetPackage.workspace.generateRecipeRCode(dataSetPackage.workspace.recipeRequestJson(computedDataSetTypeLongToWide))
			verify(result.code.indexOf(col + ".date") >= 0, "The date override is not in the generated code:\n" + result.code)

			//a string-based column cannot serve the numeric-delivery types (greyed out in the
			//row), while the classic three stay available everywhere
			verify(!win.longToWideIdList.typeOverrideAllowed(columnTypeDate, columnTypeNominal))
			verify(!win.longToWideIdList.typeOverrideAllowed(columnTypeCurrency, columnTypeOrdinal))
			verify(win.longToWideIdList.typeOverrideAllowed(columnTypeDate, columnTypeScale))
			verify(win.longToWideIdList.typeOverrideAllowed(columnTypeNominal, columnTypeDate))
		}
		finally
		{
			resetType(shown)
		}
	}

	function test_checklist_row_geometry()
	{
		//Regression for the row layout: the box, type icon and name must sit side by side in
		//ROW coordinates - an earlier version drew the content on top of the checkbox (and the
		//geometry depended on the platform style, since the harness gets the macOS style while
		//the app uses Basic). The box is now drawn inside the contentItem itself and the
		//style's indicator is zero-sized, so the layout is entirely ours.
		var shown = useType(computedDataSetTypeLongToWide)
		try
		{
			verify(win.longToWideIdList.filteredOptions.length > 0)
			var flow = null
			for(var i = 0; i < win.longToWideIdList.children.length && !flow; i++)
				if(win.longToWideIdList.children[i] instanceof Flow)
					flow = win.longToWideIdList.children[i]
			verify(flow !== null, "The checklist has no Flow of rows")
			verify(flow.children.length > 0, "The Flow has no rows")

			var row = flow.children[0]
			verify(row.contentItem !== null && row.contentItem.children.length >= 3)
			var checkVisual = row.contentItem.children[0]
			var typeIcon = row.contentItem.children[1]
			var nameText = row.contentItem.children[2]

			//Everything mapped into the ROW's coordinate system.
			var boxInRow	= checkVisual.mapToItem(row, 0, 0)
			var iconInRow	= typeIcon.mapToItem(row, 0, 0)
			var nameInRow	= nameText.mapToItem(row, 0, 0)

			verify(row.indicator.width === 0, "The style's indicator must not take space (the box is drawn in the contentItem)")
			verify(boxInRow.x >= row.leftPadding, "The box must start at the row's left padding")
			verify(iconInRow.x >= boxInRow.x + checkVisual.width, "The type icon overlaps the checkbox box")
			verify(nameInRow.x >= iconInRow.x + typeIcon.width, "The name overlaps the type icon")
		}
		finally
		{
			resetType(shown)
		}
	}

	function test_close_toggles_mainWindow_flag()
	{
		mainWindow.dataSetWindowVisible = true
		win.close()
		compare(mainWindow.dataSetWindowVisible, false)
	}

	function test_constructor_pane_builds_when_switched_to()
	{
		//Crash regression: building the dataset constructor's chrome runs
		//buildColumnPalette with bareColumnsFromContext (no columns model at all), and a
		//null-model dereference there crashed the app the moment the type switched to
		//Constructor. NB: the qmltest harness runs its items window-less and swallows all
		//`visible` writes, so the pane's visibility binding itself cannot be asserted here;
		//the chrome build is what crashed and it is driven via requestBuild(), which builds
		//regardless of visibility (the same path a real visibility flip triggers).
		var shown = dataSetPackage.workspace.shownDataSet
		verify(shown !== null && shown !== undefined)

		try
		{
			dataSetPackage.workspace.setDataSetComputed(shown.name, computedDataSetTypeConstructorCode)
			compare(shown.dataSetType, computedDataSetTypeConstructorCode)
			compare(win.currentType, computedDataSetTypeConstructorCode)	//the window tracks the type

			win.dataSetConstructor.requestBuild()
			verify(win.dataSetConstructor.children.length > 0)	//chrome built without crashing

			//and the R-code type drives the window's type tracking too
			dataSetPackage.workspace.setDataSetComputed(shown.name, computedDataSetTypeRCode)
			compare(win.currentType, computedDataSetTypeRCode)
		}
		finally
		{
			//Restore the plain-data state for the tests that sort after this one.
			dataSetPackage.workspace.setDataSetComputed(shown.name, computedDataSetTypeNotComputed)
			compare(win.currentType, computedDataSetTypeNotComputed)
		}
	}

	function test_description_writes_back()
	{
		// Without a dataset the description edit is a no-op (guarded), but the field
		// itself must be editable without throwing.
		win.descriptionField.text = "some description"
		compare(win.descriptionField.text, "some description")
	}

	function test_instantiates_in_data_state()
	{
		// The harness's package stub exposes the real workspace, so the window always has
		// a shown dataset: for a plain (non-computed) dataset the type dropdown shows its
		// value (values come back as strings, hence parseInt; the constructor test above
		// restored the plain state). Pane visibility is swallowed by the harness (see the
		// constructor test), so it is not asserted here.
		verify(parseInt(win.dataSetTypeDropDown.currentValue) === 0)
	}

	function test_long_to_wide_list_wiring()
	{
		//All three long-to-wide lists route their toggles into the params as entries, and
		//the built params generate valid reshape code.
		var shown = useType(computedDataSetTypeLongToWide)
		try
		{
			var col = firstColumnName()

			win.longToWideIdList.toggleOption(col)
			win.longToWideConditionList.toggleOption(col)
			win.longToWideMeasureList.toggleOption(col)

			compare(win.workspace.longToWideParams.idColumns.entries.length, 1)
			compare(win.workspace.longToWideParams.conditionColumns.entries.length, 1)
			compare(win.workspace.longToWideParams.measureColumns.entries.length, 1)
			compare(win.workspace.longToWideParams.idColumns.entries[0].columnName, col)

			var request = dataSetPackage.workspace.recipeRequestJson(computedDataSetTypeLongToWide)
			var result = dataSetPackage.workspace.generateRecipeRCode(request)
			verify(result.error === undefined, "codegen failed: " + result.error)
			verify(result.code.indexOf("reshape(") >= 0, "No reshape in the generated code:\n" + result.code)
		}
		finally
		{
			resetType(shown)
		}
	}

	//Make sure `name` is selected in the list's model (the merge pane prefills selections,
	//so a blind toggle could just as well remove it).
	function ensureSelected(list, name)
	{
		var entries = list.selection.entries
		for(var i = 0; i < entries.length; i++)
			if(entries[i].columnName === name)
				return
		list.toggleOption(name)
	}

	function test_merge_pane_prefills_inputs()
	{
		//Regression: the merge pane started empty, and an input whose dropdown merely
		//*showed* a dataset still had no dataset in the model - so "Apply" refused with
		//"Pick a dataset for every input" although every dropdown showed one.
		var shown = useType(computedDataSetTypeMerge)
		try
		{
			var params = win.workspace.mergeParams
			compare(params.inputCount, 2, "A merge starts with two inputs")

			for(var i = 0; i < params.inputCount; i++)
			{
				var filterId = params.input(i).filterId
				verify(filterId >= 0, "Input " + (i + 1) + " has no dataset")
				verify(win.workspace.filterInfo(filterId).dataSetId !== win.workspace.shownDataSetId(), "An input must never be the merged dataset itself")
				verify(params.input(i).columns.entries.length > 0, "A picked dataset includes its columns by default")
			}

			//the dropdowns offer the same: never the merged dataset's own filters
			var entries = win.workspace.inputFilterDropDownList
			for(var e = 0; e < entries.length; e++)
				verify(win.workspace.filterInfo(parseInt(entries[e].value)).dataSetId !== win.workspace.shownDataSetId())
		}
		finally
		{
			resetType(shown)
		}
	}

	function test_merge_pane_wiring()
	{
		//The merge pane's per-input lists feed the stamped params: input 0's entries stay
		//bare, foreign inputs' entries carry the input's provenance, and the codegen emits
		//the qualified references for them.
		var shown = useType(computedDataSetTypeMerge)
		var orgInputFilterId = shown.defaultInputFilterId
		try
		{
			var params = win.workspace.mergeParams
			compare(params.inputCount, 2)
			tryVerify(function() { return win.mergeInputsRepeater.count === 2 && win.mergeInputsRepeater.itemAt(0).keysList !== null && win.mergeInputsRepeater.itemAt(1).keysList !== null })

			var firstId		= params.input(0).filterId
			var secondId	= params.input(1).filterId
			var firstInfos	= dataSetPackage.workspace.dataSetColumnInfoByFilter(firstId)
			var secondInfos	= dataSetPackage.workspace.dataSetColumnInfoByFilter(secondId)
			verify(firstInfos.length > 1 && secondInfos.length > 0)

			ensureSelected(win.mergeInputsRepeater.itemAt(0).keysList, firstInfos[0].name)
			ensureSelected(win.mergeInputsRepeater.itemAt(1).keysList, secondInfos[0].name)

			//a key column is not offered again among the columns to include
			var columnOptions = win.mergeInputsRepeater.itemAt(0).columnsList.options
			for(var c = 0; c < columnOptions.length; c++)
				verify(columnOptions[c].name !== firstInfos[0].name, "The key column is offered as a column too")

			var request = dataSetPackage.workspace.recipeRequestJson(computedDataSetTypeMerge)
			var json = JSON.parse(request).params
			compare(json.inputs.length, 2)
			verify(json.inputs[0].keyColumns[0].dataSetTitle === undefined, "Input 0's entries must stay bare")
			verify(json.inputs[1].keyColumns[0].dataSetTitle !== undefined, "Foreign entries must be stamped")
			verify(json.inputs[1].keyColumns[0].filterName !== undefined, "Foreign entries must carry the filter name")
			for(var k = 0; k < json.inputs[0].columns.length; k++)
				verify(json.inputs[0].columns[k].columnName !== firstInfos[0].name, "A key column must not be serialized among the columns")

			var result = dataSetPackage.workspace.generateRecipeRCode(request)
			verify(result.error === undefined, "codegen failed: " + result.error)
			verify(result.code.indexOf("merge(") >= 0, "No merge in the generated code:\n" + result.code)

			//input 1's bare columns resolve against the run's input: apply makes them one
			compare(params.warning, "")
			verify(win.applyDataSet(), "Apply should succeed: " + win.recipeError)
			compare(shown.defaultInputFilterId, firstId)
		}
		finally
		{
			shown.constructorJson = ""
			shown.rCode = ""
			if(orgInputFilterId >= 0)
				shown.defaultInputFilterId = orgInputFilterId
			resetType(shown)
		}
	}

	function test_recipe_filter_bar_toggles_hide_their_type()
	{
		//The pane's filter bar offers one toggle per used column type (six since currency/date/
		//datetime joined), and toggling one hides exactly that type from the pane's lists.
		//NB: the harness input here is the "Second" dataset (nominal/ordinal columns), so the
		//toggled type must be taken from the column itself, not assumed.
		var shown = useType(computedDataSetTypeLongToWide)
		try
		{
			var col = firstColumnName()
			var colType = -1
			for(var i = 0; i < win.inputColumnInfos.length; i++)
				if(win.inputColumnInfos[i].name === col)
					colType = win.inputColumnInfos[i].type
			verify(colType >= 0)

			verify(win.longToWideFilter.typeShown(colType))
			win.longToWideFilter.toggleShown(colType)
			verify(!win.longToWideFilter.typeShown(colType))
			var names = win.longToWideIdList.filteredOptions.map(function(o) { return o.name })
			verify(names.indexOf(col) < 0, "the column must be hidden after toggling its type off")

			win.longToWideFilter.toggleShown(colType)
			names = win.longToWideIdList.filteredOptions.map(function(o) { return o.name })
			verify(names.indexOf(col) >= 0, "the column must be shown again after toggling back on")

			//every used type has its own toggle, all on by default (the count pins the bar's
			//Repeater: a dropped type would no longer be offered at all)
			compare(win.longToWideFilter.toggleCount, 6)
			var toggleTypes = [columnTypeScale, columnTypeOrdinal, columnTypeNominal, columnTypeDate, columnTypeDatetime, columnTypeCurrency]
			for(var t = 0; t < toggleTypes.length; t++)
				verify(win.longToWideFilter.typeShown(toggleTypes[t]), "type " + toggleTypes[t] + " has no toggle on the filter bar")
		}
		finally
		{
			//leave all toggles on for the tests that sort after this one
			var toggleTypes2 = [columnTypeScale, columnTypeOrdinal, columnTypeNominal, columnTypeDate, columnTypeDatetime, columnTypeCurrency]
			for(var t2 = 0; t2 < toggleTypes2.length; t2++)
				if(!win.longToWideFilter.typeShown(toggleTypes2[t2]))
					win.longToWideFilter.toggleShown(toggleTypes2[t2])
			resetType(shown)
		}
	}

	function test_recipe_state_round_trip_after_apply()
	{
		//Regression: the pane state IS the stored constructorJson shape, so applying a
		//recipe and re-syncing must leave the params exactly as they were (the pane state
		//and the stored shape used to diverge, which silently emptied re-applied params).
		var shown = useType(computedDataSetTypeLongToWide)
		try
		{
			var col = firstColumnName()
			win.longToWideIdList.toggleOption(col)
			win.longToWideConditionList.toggleOption(col)
			win.longToWideMeasureList.toggleOption(col)
			var before = dataSetPackage.workspace.recipeRequestJson(computedDataSetTypeLongToWide)

			verify(win.applyDataSet(), "Apply should succeed")
			verify(shown.constructorJson.length > 0, "constructorJson was not stored")

			win.workspace.syncRecipeParams()
			compare(dataSetPackage.workspace.recipeRequestJson(computedDataSetTypeLongToWide), before)
		}
		finally
		{
			shown.constructorJson = ""	//don't leak the stored recipe into other tests
			shown.rCode = ""
			resetType(shown)
		}
	}

	function test_r_code_reference_picker_inserts_selected_column()
	{
		//The R-code pane's "Insert reference" picker must receive the window's workspace (an
		//unqualified `workspace: workspace` bound to the picker's own still-null property, so
		//the popup always opened with an empty candidate list) and Enter must insert into codeEdit.
		var shown = useType(computedDataSetTypeRCode)
		try
		{
			win.codeEdit.text = ""
			win.refPicker.openForInsertion()
			verify(win.refPicker.candidates.length > 0, "The picker has no candidates")
			compare(win.refPicker.visibleCandidates.length, win.refPicker.candidates.length)

			var search = findChild(win.refPicker.contentItem, "qualifiedColumnPickerSearchField")
			verify(search !== null, "No search field in the picker")
			verify(search.activeFocus, "The search field did not take focus")

			var columnName = win.refPicker.candidates[0].columnName
			search.text = columnName
			verify(win.refPicker.visibleCandidates.length > 0, "Typing the column name filtered out every candidate")

			keyClick(Qt.Key_Return)
			verify(win.codeEdit.text.indexOf(columnName) >= 0, "Enter did not insert the selected reference, editor is: " + win.codeEdit.text)
			verify(win.codeEdit.text.endsWith(" "), "The inserted reference should have a trailing space, editor is: " + win.codeEdit.text)
		}
		finally
		{
			win.refPicker.close()
			win.codeEdit.text = ""
			resetType(shown)
		}
	}

	function test_wide_to_long_single_id_column_regression()
	{
		//User-reported crash-adjacent bug: toggling ONE id column in wide-to-long never
		//reached the params (the old handler assigned the stale `selected` back onto its
		//own binding), so running always failed with "at least one id column". The wiring
		//must feed the params, and one id column + a valid group must generate code.
		var shown = useType(computedDataSetTypeWideToLong)
		try
		{
			var col = firstColumnName()

			win.wideToLongIdList.toggleOption(col)
			compare(win.workspace.wideToLongParams.idColumns.entries.length, 1)
			compare(win.workspace.wideToLongParams.idColumns.entries[0].columnName, col)

			//the shared input filter may point at a small dataset: pick any filter whose
			//dataset has enough columns for the group (the lists only need names for the
			//params - the codegen reads bare names, whichever dataset they come from)
			var infos = null
			var filterEntries = dataSetPackage.workspace.dataSetFilterDropDownList
			for(var e = 0; e < filterEntries.length && !infos; e++)
			{
				var candidate = dataSetPackage.workspace.dataSetColumnInfoByFilter(parseInt(filterEntries[e].value))
				if(candidate.length >= 3)
					infos = candidate
			}
			verify(infos !== null, "Need a dataset with at least three columns")

			win.workspace.wideToLongParams.addGroup()
			win.workspace.wideToLongParams.group(0).measureColumns.toggle(infos[1].name)
			win.workspace.wideToLongParams.group(0).measureColumns.toggle(infos[2].name)
			tryVerify(function() { return win.wideToLongGroupsRepeater.count > 0 })

			var request = dataSetPackage.workspace.recipeRequestJson(computedDataSetTypeWideToLong)
			var params = JSON.parse(request).params
			compare(params.idColumns.length, 1)		//THE regression: exactly one id column survives
			verify(params.measureGroups[0].valueColumnName.length > 0)
			verify(params.levels.length === 2)

			verify(win.applyDataSet(), "Apply should succeed with a single id column")
			verify(win.recipeError === "", "Unexpected error: " + win.recipeError)
			verify(shown.rCode.indexOf("reshape(") >= 0, "No reshape in the applied code:\n" + shown.rCode)
		}
		finally
		{
			shown.constructorJson = ""
			shown.rCode = ""
			resetType(shown)
		}
	}
}
