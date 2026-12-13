import QtQuick
import QtQuick.Controls
import QtTest

//Evidence instead of conjecture about Qt Quick Controls 2 checkbox bindings (this Qt version):
//- does a declarative `checked:` binding survive user interaction, or does the click break it,
//  so the box would stop following the model afterwards ("you could only ever enable it")?
//- does the classic two-way dance (`checked: x; onCheckedChanged: x = checked` - the pattern
//  PrefsLanguage.qml uses for the currency-override checkbox) stay in sync across toggles?
//- and when the model silently IGNORES the write (LanguageModel::setCurrencyOverride
//  early-returns in results-test mode or on a forced key), does the checkbox desync, and does
//  the review's one-liner (re-assign checked from the model after the write) repair it?
TestCase
{
	name:		"TestCheckboxBinding"
	width:		300
	height:		200
	when:		windowShown

	property var holder: null

	function makeBox(mode)
	{
		//"plain": binding only. "dance": binding + unconditional write-back.
		//"rejecting": the write is ignored by the model (test mode / forced key), without repair.
		//"rejectingRepaired": the same, plus the review's one-liner after the write.
		var writeBack = "";
		if(mode === "dance")
			writeBack = "onCheckedChanged: model.value = checked";
		else if(mode === "rejecting")
			writeBack = "onCheckedChanged: if(!model.acceptsWrites) { model.ignoredWrites++; } else model.value = checked";
		else if(mode === "rejectingRepaired")
			writeBack = "onCheckedChanged: if(!model.acceptsWrites) { model.ignoredWrites++; checked = model.value; } else model.value = checked";

		var qml = `
			import QtQuick
			import QtQuick.Controls

			Item
			{
				width:	300
				height:	200

				QtObject
				{
					id:					model
					objectName:			"modelStub"
					property bool		value: false
					property bool		acceptsWrites: true
					property int		ignoredWrites: 0
				}

				CheckBox
				{
					id:		box
					checked: model.value
					${writeBack}
				}
			}
		`;
		holder = Qt.createQmlObject(qml, this, "tst_checkboxbinding_stub");
		verify(holder !== null, "the checkbox stub tree did not load");
		return holder;
	}

	function theModel()
	{
		return holder.data.find(function(child) { return child.objectName === "modelStub"; });
	}

	function theBox()
	{
		//the CheckBox is the only visual child besides nothing else in the stub tree
		for(var i = 0; i < holder.children.length; i++)
			if(String(holder.children[i]).indexOf("CheckBox") !== -1 || String(holder.children[i]).indexOf("CheckBox") !== -1)
				return holder.children[i];
		return null;
	}

	function clickBox()
	{
		var box = theBox();
		verify(box !== null, "the CheckBox was not found in the stub tree");
		visible = true;	//hit-testing skips hidden items
		mouseClick(box, box.width / 2, box.height / 2);
		return box;
	}

	function init()		{ holder = null; }
	function cleanup()	{ if(holder) holder.destroy(); holder = null; }

	//The user's worry, concretely: if a click broke the `checked:` binding, the box would stop
	//following the model afterwards. The plain binding has no write-back, so the click toggles
	//the box WITHOUT reaching the model; then move the model and the box must follow it.
	function test_plainBinding_followsExternalChangesAfterAClick()
	{
		makeBox("plain");
		var model = theModel();
		var box = clickBox();
		compare(box.checked, true, "the click should have toggled the box on");
		compare(model.value, false, "the plain binding is one-way: the click does not reach the model");

		model.value = true;	//already true in the box: no visible change either way
		model.value = false;
		compare(box.checked, false, "the binding did not survive the click: the box ignored a model change afterwards");
	}

	//The dance, exercised the way real users do: on, off, on, then a model change from elsewhere.
	//If the dance left the box unable to follow the model after the first click, this fails.
	function test_dance_staysInSyncAcrossManyToggles()
	{
		makeBox("dance");
		var model = theModel();
		var box = clickBox();
		compare(box.checked && model.value, true, "first click: box and model should both be on");
		box = clickBox();
		compare(!box.checked && !model.value, true, "second click: box and model should both be off");
		box = clickBox();
		compare(box.checked && model.value, true, "third click: box and model should both be on");

		model.value = false;
		compare(box.checked, false, "after three clicks the box no longer followed a model change");
	}

	//The review's desync: with the write silently ignored (results-test mode or a forced key),
	//the box shows the clicked value while the model kept the old one. Documented, not desired.
	function test_rejectingModel_desyncsTheBox()
	{
		makeBox("rejecting");
		var model = theModel();
		model.acceptsWrites = false;
		var box = clickBox();
		compare(box.checked, true, "the click still toggles the visual state");
		compare(model.value, false, "the model ignored the write (as setCurrencyOverride does when it early-returns)");
		compare(model.ignoredWrites, 1, "the write-back did run");
		verify(box.checked !== model.value, "expected the desync the review described: box ticked, model off");
	}

	//And the review's one-liner repairs it: after the ignored write, checked is re-assigned from
	//the model, so the box shows the truth again instead of the clicked value.
	function test_rejectingModel_repairedByReassigningChecked()
	{
		makeBox("rejectingRepaired");
		var model = theModel();
		model.acceptsWrites = false;
		var box = clickBox();
		compare(model.value, false, "the model ignored the write");
		compare(box.checked, false, "re-assigning checked from the model must undo the clicked value");
		compare(model.ignoredWrites, 2, "the repair assignment re-fires the handler once and then settles (no loop)");
	}
}
