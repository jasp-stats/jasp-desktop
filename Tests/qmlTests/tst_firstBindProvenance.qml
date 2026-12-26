import QtTest
import QtQuick
import JASP.Controls

// A list that is filled from its available list when it is bound for the first time (a new analysis) keeps the origin of
// the terms: the filter of the dataset selection of the available list.
// Fixture (Tests/testqml.cpp): dataset 1 with TestInts, TestLetters, TestDoubles, TestNominal.
Item
{
	width:	1000
	height:	800

	property alias form: jaspForm

	Form
	{
		id:		jaspForm
		width:	800

		VariablesForm
		{
			AvailableVariablesList	{ id: available;	name: "availableFB";	dataSetSelectionOption: "dataSetFB" }
			AssignedVariablesList	{ id: assigned;		name: "assignedFB";		addAvailableVariablesToAssigned: true; listViewType: JASP.Interaction }
		}
	}

	TestCase
	{
		name: "TestFirstBindProvenance"

		SignalSpy { id: spyLoader; target: jaspForm; signalName: "formCompletedSignal" }

		function test_firstBindKeepsTheOrigin()
		{
			spyLoader.wait(3000)
			const hostId = available.resolvedSelectionFilterIdForTest()
			verify(hostId >= 0, "the available list has a selection of its own")
			verify(assigned.count > 0, "a new analysis starts with the available variables")
			for (const term of assigned.model.termProvenanceForTest())
				compare(term.split("@")[1], String(hostId), term)
		}
	}
}
