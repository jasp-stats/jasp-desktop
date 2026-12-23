import QtQuick
import QtTest
import JASP.Controls

// A ComponentsList with a source and addItemsAfterSource: the rows of the source, then those the user adds.

Item
{
	width:	800
	height:	800

	property alias form: jaspForm

	Form
	{
		id:		jaspForm
		width:	700

		ComponentsList // its names are the source of the list under test; a changed name is a rename for that list
		{
			id:				names
			name:			"namesCA"
			defaultValues:	[ { "text": "a" }, { "text": "b" } ]
			rowComponent:	TextField { name: "text" }
		}

		ComponentsList
		{
			id:						list
			name:					"listCA"
			source:					"namesCA.text"
			addItemsAfterSource:	true
			newItemValue:			"added 1"
			rowComponent:			Row
			{
				property bool fromSource: rowFromSource
				TextField { name: "content" }
			}
		}
	}

	TestCase
	{
		name: "TestComponentsListAddedItems"

		SignalSpy { id: spyLoader; target: jaspForm; signalName: "formCompletedSignal" }

		function initTestCase()			{ spyLoader.wait(3000) }
		function keys()					{ wait(100); return JSON.stringify(list.columnsNames) }
		function content(key)			{ return list.getRowControl(key, "content") }
		function rows()					{ wait(100); return JSON.stringify(JSON.parse(jaspForm.createOptionsJsonAsJson(0)).listCA.map(row => [].concat(row.value.value !== undefined ? row.value.value : row.value)[0] + "=" + row.content)) }

		function load(added)
		{
			jaspForm.setOptions({
				namesCA:	[ { value: "#", text: "a" }, { value: "#2", text: "b" } ],
				listCA:		[ { value: "a", content: "A" }, { value: "b", content: "B" } ].concat(added)
			})
			wait(100)
		}

		function test_1_addAndRemove()
		{
			load([])
			compare(keys(), JSON.stringify(["a", "b"]))
			list.addIconItem.clicked()
			list.addIconItem.clicked()
			compare(keys(), JSON.stringify(["a", "b", "added 1", "added 2"]))
			verify(list.rowAt(1).fromSource)
			verify(!list.rowAt(2).fromSource)

			list.removeItem(0)
			compare(list.count, 4, "a row of the source stays")
			list.removeItem(2)
			compare(keys(), JSON.stringify(["a", "b", "added 2"]))
		}

		function test_2_loadedRows()
		{
			load([ { value: "added 3", content: "X" }, { value: "gone", content: "G" } ])
			compare(rows(), JSON.stringify(["a=A", "b=B", "added 3=X"]), "a row that is not of the source, and was not added, goes")
		}

		function test_3_theSourceChanges()
		{
			load([ { value: "added 1", content: "X" } ])
			content("b").value = "B2"
			content("added 1").value = "X2"

			names.addItem()
			wait(100)
			names.rowAt(2).value = "c"
			compare(rows(), JSON.stringify(["a=A", "b=B2", "c=", "added 1=X2"]), "a new row of the source comes before the added ones, and all keep their values")

			names.removeItem(0)
			compare(rows(), JSON.stringify(["b=B2", "c=", "added 1=X2"]))
		}

		function test_5_aRemovedRowDoesNotComeBack()
		{
			load([ { value: "added 1", content: "X" } ])
			list.removeItem(2)
			list.addItem()
			compare(rows(), JSON.stringify(["a=A", "b=B", "added 1="]), "a new row with the same key starts empty")
		}

		function test_6_twoSourceTermsWithTheSameName()
		{
			load([])
			names.rowAt(0).value = "b"
			compare(rows(), JSON.stringify(["b=B"]), "the row of the other term is not taken over")
			names.rowAt(0).value = "c"
			compare(rows(), JSON.stringify(["c=", "b=B"]))
		}

		function test_4_aRenamedSourceTerm()
		{
			load([ { value: "added 1", content: "X" } ])
			content("b").value = "B2"
			names.rowAt(1).value = "bb"
			compare(rows(), JSON.stringify(["a=A", "bb=B2", "added 1=X"]), "a renamed row keeps its values")
		}
	}
}
