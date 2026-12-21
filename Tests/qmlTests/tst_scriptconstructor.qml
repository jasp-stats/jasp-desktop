import QtQuick
import QtTest
import JASP

TestCase
{
	name:		"TestScriptConstructor"
	width:		900
	height:		600
	when:		windowShown

	ScriptConstructor
	{
		id:		sc
		mode:	ScriptConstructorMode.Filter
		width:	900
		height:	600
	}

	ScriptConstructor
	{
		id:					scHidden
		mode:				ScriptConstructorMode.Filter
		width:				500
		height:				400
		visible:			false
		deferUntilVisible:	true
	}

	// In the headless test there is no ColumnsModel, so column types resolve to the
	// scale fallback. The exact per-type R output is covered by the golden tests in
	// testall.cpp which use a real column-type provider.

	// Two complete boolean formulas joined with `&` (valid in filter mode, invalid as a
	// computed column): 2 > 3 and 1 < 5.
	readonly property string twoBooleanFormulas: '{"formulas":[{"nodeType":"Operator","operator":">","leftArgument":{"nodeType":"Number","value":2},"rightArgument":{"nodeType":"Number","value":3}},{"nodeType":"Operator","operator":"<","leftArgument":{"nodeType":"Number","value":1},"rightArgument":{"nodeType":"Number","value":5}}]}'

	function test_deferred_build_on_visible()
	{
		// With deferUntilVisible the chrome is not built while the view is hidden.
		compare(scHidden.children.length, 0)

		// An explicit build request (as ComputeColumnWindow sends when it becomes
		// visible) builds the chrome, idempotently.
		scHidden.requestBuild()
		verify(scHidden.children.length > 0)

		scHidden.requestBuild()
		verify(scHidden.children.length > 0)

		compare(scHidden.rCode, "")
	}

	function test_load_json_generates_r()
	{
		sc.mode = ScriptConstructorMode.Filter
		sc.constructorJson = '{"formulas":[{"nodeType":"Operator","operator":">","leftArgument":{"nodeType":"Column","columnName":"TestInts","columnTypeUser":-1,"columnTypeDrop":-1},"rightArgument":{"nodeType":"Number","value":2}}]}'

		compare(sc.rCode, "(TestInts.scale > 2)\n")
		compare(sc.somethingChanged, false)
		compare(sc.jsonChanged(), false)
		compare(sc.checkAndApply(), true)
		compare(sc.lastCheckPassed, true)
	}

	function test_check_and_apply_emits()
	{
		sc.mode = ScriptConstructorMode.Filter
		sc.constructorJson = '{"formulas":[{"nodeType":"Operator","operator":"==","leftArgument":{"nodeType":"Column","columnName":"TestLetters","columnTypeUser":-1,"columnTypeDrop":-1},"rightArgument":{"nodeType":"String","text":"A"}}]}'

		var appliedR = ""
		var handler = function(json, rCode) { appliedR = rCode; }
		sc.applyRequested.connect(handler)

		compare(sc.checkAndApply(), true)
		compare(appliedR, "(TestLetters.scale == 'A')\n")

		sc.applyRequested.disconnect(handler)
	}

	function test_incomplete_formula_fails_check()
	{
		sc.mode = ScriptConstructorMode.Filter
		sc.constructorJson = '{"formulas":[{"nodeType":"Operator","operator":"+","leftArgument":{"nodeType":"Column","columnName":"TestInts","columnTypeUser":-1,"columnTypeDrop":-1},"rightArgument":null}]}'

		compare(sc.checkAndApply(), false)
		compare(sc.lastCheckPassed, false)
	}

	function test_non_boolean_root_fails_filter_check()
	{
		sc.mode = ScriptConstructorMode.Filter
		sc.constructorJson = '{"formulas":[{"nodeType":"Operator","operator":"+","leftArgument":{"nodeType":"Number","value":1},"rightArgument":{"nodeType":"Number","value":2}}]}'

		compare(sc.checkAndApply(), false)
	}

	function test_empty_filter_applies()
	{
		sc.mode = ScriptConstructorMode.Filter
		sc.constructorJson = '{"formulas":[]}'
		compare(sc.checkAndApply(), true)
		compare(sc.rCode, "")
	}

	function test_filter_allows_two_formulas()
	{
		sc.mode = ScriptConstructorMode.Filter
		sc.constructorJson = twoBooleanFormulas

		// Filter mode joins any number of formulas with `&`, so two boolean formulas pass.
		compare(sc.checkAndApply(), true)
		compare(sc.lastCheckPassed, true)
	}

	function test_computed_column_rejects_two_formulas()
	{
		sc.mode = ScriptConstructorMode.ComputedColumn
		sc.constructorJson = twoBooleanFormulas

		// A computed column is a single expression: more than one formula fails the check
		// (and the "Only one formula per computed column allowed." hint is column-only).
		compare(sc.checkAndApply(), false)
		compare(sc.lastCheckPassed, false)
	}

	function test_data_frame_to_r_has_no_narm_suffix()
	{
		// data.frame is the dataset builder: a variadic row function offered only in
		// ComputedDataSet mode, whose R emission is the plain base-R name (the "NaRm"
		// suffix is the row* helpers' business).
		sc.mode = ScriptConstructorMode.ComputedDataSet
		sc.constructorJson = '{"formulas":[{"nodeType":"RowFunction","functionName":"data.frame","droppedItems":[' +
							'{"nodeType":"Column","columnName":"TestInts","columnTypeUser":-1,"columnTypeDrop":-1},' +
							'{"nodeType":"Column","columnName":"TestLetters","columnTypeUser":-1,"columnTypeDrop":-1}' +
							']}]}'

		// No trailing newline: unlike filter mode, computed-column/dataset modes do not
		// end the (single) formula line with one.
		compare(sc.rCode, "data.frame(TestInts.scale, TestLetters.scale)")
		compare(sc.checkAndApply(), true)
		compare(sc.lastCheckPassed, true)
	}

	function test_data_frame_named_arguments()
	{
		// droppedItemNames rides parallel to droppedItems: the user-entered argument names,
		// emitted as `name = expr` (backtick-quoted when not a valid R identifier).
		sc.mode = ScriptConstructorMode.ComputedDataSet
		sc.constructorJson = '{"formulas":[{"nodeType":"RowFunction","functionName":"data.frame","droppedItems":[' +
							'{"nodeType":"Column","columnName":"TestInts","columnTypeUser":-1,"columnTypeDrop":-1},' +
							'{"nodeType":"Column","columnName":"TestLetters","columnTypeUser":-1,"columnTypeDrop":-1}' +
							'],"droppedItemNames":["width","odd name"]}]}'

		compare(sc.rCode, "data.frame(width = TestInts.scale, `odd name` = TestLetters.scale)")
	}

	function test_computed_column_empty_applies()
	{
		sc.mode = ScriptConstructorMode.ComputedColumn
		sc.constructorJson = '{"formulas":[]}'

		var appliedR = null
		var handler = function(json, rCode) { appliedR = rCode; }
		sc.applyRequested.connect(handler)

		// An empty computed column passes (applies empty code) and emits an empty rCode.
		compare(sc.checkAndApply(), true)
		compare(sc.lastCheckPassed, true)
		compare(sc.rCode, "")
		compare(appliedR, "")

		sc.applyRequested.disconnect(handler)
	}

	// The per-row root drop spots ("place as its own row") are plain C++ ScriptDropSpots:
	// one below each formula row, a single default one when the slate is empty. They carry
	// a stable objectName, so the QML side can count them without any new API.
	function test_root_drop_spots_present()
	{
		function countRootSpots(item)
		{
			var count = item.objectName === "scriptConstructorRootDropSpot" ? 1 : 0
			for(var i = 0; i < item.children.length; i++)
				count += countRootSpots(item.children[i])
			return count
		}

		sc.mode = ScriptConstructorMode.Filter
		sc.constructorJson = twoBooleanFormulas
		// The spots replaced by the rebuild are deleteLater()ed and still children until the
		// event loop runs: let them go before counting (same staleness the node items have).
		wait(0)
		compare(countRootSpots(sc), 2)

		sc.constructorJson = '{"formulas":[]}'
		wait(0)
		compare(countRootSpots(sc), 1)
	}

	// Regression guard: C++-constructed leaves must keep the view's QQmlContext, otherwise the
	// QQuickImage loader returns an empty pixmap (status Ready but paintedWidth 0) and the
	// watermark/never-sized decoration stays 0x0. Also guards buildOperatorBar() against
	// accumulating duplicate prototypes across mode changes / repeated builds.
	function test_images_paint_and_bar_not_duplicated()
	{
		sc.mode = ScriptConstructorMode.Filter
		sc.constructorJson = twoBooleanFormulas
		verify(sc.checkAndApply())
		sc.visible = true

		// A mode switch in an earlier test rebuilt the operator bar and deleteLater()ed the old one; no
		// event loop ran since, so let those items go before collecting images.
		wait(0)

		var images = []
		function collect(item)
		{
			try { if(item.source !== undefined) images.push(item) } catch(e) {}
			for(var i = 0; i < item.children.length; i++)
				collect(item.children[i])
		}
		collect(sc)
		verify(images.length > 0)
		// The image leaves load asynchronously (ScriptImage): give every image the time to arrive.
		for(var i = 0; i < images.length; i++)
		{
			var image = images[i]
			tryVerify(function() { return image.paintedWidth > 0 }, 5000, "image paints: " + image.source)
		}

		var watermark = null
		for(i = 0; i < images.length; i++)
			if(images[i].z === -2)
				watermark = images[i]
		verify(watermark !== null)
		verify(watermark.width > 0 && watermark.height > 0)

		function countBarPrototypes()
		{
			var count = -1
			function walk(item)
			{
				if(count === -1 && item.z === 3 && item.children.length > 0)
					count = item.children[0].children.length
				for(var i = 0; i < item.children.length; i++)
					walk(item.children[i])
			}
			walk(sc)
			return count
		}
		var prototypes = countBarPrototypes()
		verify(prototypes > 0)
		sc.mode = ScriptConstructorMode.ComputedColumn
		wait(100)
		sc.mode = ScriptConstructorMode.Filter
		wait(100)
		compare(countBarPrototypes(), prototypes)
	}
}
