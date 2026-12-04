import QtTest
import QtQuick
import JASP.Controls

// The value of a table with one row may have single values instead of arrays of one: R's jsonlite (auto_unbox, as the
// R wrappers convert their options) writes `levels = "Row 0", values = "n"` as {"levels": "Row 0", "values": "n"}.
// The table must keep that row: the data of a JAGS model (jaspJags' ReproducibilityProject example) got lost.
Item
{
	width:	1000
	height:	800

	property alias form: jaspForm

	Form
	{
		id:		jaspForm
		width:	800 // The theme of the QML test engine has no form width

		JagsTableView
		{
			id:		userData
			name:	"userData"
		}
	}

	TestCase
	{
		name: "TestTableViewSingleRow"

		SignalSpy
		{
			id:			spyLoader
			target:		jaspForm
			signalName:	"formCompletedSignal"
		}

		function initTestCase()
		{
			spyLoader.wait(3000)
			compare(spyLoader.count, 1, "The form should have completed")
		}

		function loadUserData(value)
		{
			jaspForm.setOptions({ userData: value })
			wait(50) // let queued writes settle
			return JSON.parse(jaspForm.createOptionsJsonAsJson(0)).userData
		}

		function compareOneRow(table, what)
		{
			compare(table.length, 2, what + ": number of columns")
			compare(table[0].name, "Parameter", what + ": name of the first column")
			compare(table[0].values, ["n"], what + ": parameter")
			compare(table[1].name, "R Code", what + ": name of the second column")
			compare(table[1].values, ["94"], what + ": R code")
			compare(userData.tableView.rowCount, 1, what + ": the table shows the row")
		}

		function test_singleValuesAreOneRow()
		{
			try
			{
				var table = loadUserData([{ levels: "Row 0", name: "Parameter", values: "n" },
										  { levels: "Row 0", name: "R Code",    values: "94" }])
				compareOneRow(table, "single values")
			}
			finally
			{
				loadUserData([])
			}
		}

		function test_arraysOfOneAreOneRow()
		{
			try
			{
				var table = loadUserData([{ levels: ["Row 0"], name: "Parameter", values: ["n"] },
										  { levels: ["Row 0"], name: "R Code",    values: ["94"] }])
				compareOneRow(table, "arrays of one")
			}
			finally
			{
				loadUserData([])
			}
		}
	}
}
