import QtQuick
import QtTest
import JASP
// The Widgets components live in the app's qrc (JASPDesktopLib), not in an importable
// module for this harness - import the qrc directory directly (same as tst_datasetwindow.qml).
import "qrc:/components/JASP/Widgets"

// Repro tests for the reported "double-clicking a column header no longer opens/closes the
// variable window" regression. DataTableViewColumnHeader.qml's wide MouseArea (the one owning
// onDoubleClicked) anchors its left edge to `colIcon.right`, but the header-glyph restructure
// made colIcon a CHILD of the new colIconArea Item: anchoring a "nephew" is silently ignored by
// QML, so the MouseArea keeps its default zero geometry and every double-click on the header
// lands nowhere. headerTextItem's anchor to colIconArea.right is a sibling anchor and legal.
//
// The harness has no MainWindow, so the context properties and context ints the header reads are
// stubbed inside the QML tree that instantiates it: the header's unqualified references resolve
// against that tree's own scope, no harness changes needed.
//
// The type-menu test uses the REAL CustomMenu (not a stub), with the context objects it needs
// stubbed around it, to pin that a click on the type icon actually opens the menu.
TestCase
{
	name:		"TestDataSetColumnHeader"
	width:		600
	height:		200
	when:		windowShown

	property var headerHolder: null

	function makeHeader()
	{
		var qml = `
			import QtQuick
			import "qrc:/components/JASP/Widgets"

			Item
			{
				width:	600
				height:	40

				//The context objects and context properties the header reads (normally registered
				//by MainWindow, see mainwindow.cpp). As ids of this file they are in scope for the
				//components instantiated here.
				QtObject { id: ribbonModel;		objectName: "ribbonModelStub";	property bool dataMode: false }
				QtObject { id: columnModel;		objectName: "columnModelStub";	property int chosenColumn: -1;		property bool visible: false }
				QtObject
				{
					id: dataSetModel
					function columnTypesWithIcons()
					{
						//an entry for the stub column's type so the type icon (and thus colIconArea,
						//and thus the type-icon MouseArea inside it) has geometry to click on
						var icons = {};
						icons[columnTypeCurrency] = "variable-currency.svg";
						return icons;
					}
					function columnCount()			{ return 1 }
				}
				QtObject
				{
					id: dataTableView
					property real	contentX: 0
					property real	width: 600
					property real	x: 0
					property QtObject view: QtObject
					{
						property point selectionMin: Qt.point(-1, -1)
						property point selectionMax: Qt.point(-1, -1)
						function setColumnType(column, type) {}
						function select(row, column, shift, control) {}
						function selectHover(row, column) {}
					}
					function showPopupMenu(parent, globalPos, row, column) {}
				}

				//The scene item and the context objects the real CustomMenu reads when it opens:
				//sceneWidth/sceneHeight bind to mainWindowRoot, onPropsChanged touches
				//resultMenuModel and resultsJsInterface. preferencesModel (uiScale) is read by
				//the header's __iconDim; the real app registers it as a context property.
				Item		{ id: mainWindowRoot;		width: 600;		height: 200;	visible: false }
				QtObject	{ id: resultMenuModel }
				QtObject	{ id: resultsJsInterface;	function runJavaScript(script) {} }
				QtObject	{ id: preferencesModel;		property real uiScale: 1 }

				//The real menu, like MainWindow.qml instantiates it, plus the hideMenus helper
				//MainWindow adds to it and the objectName the tests find it by.
				CustomMenu
				{
					id:			customMenu
					objectName:	"customMenuStub"

					function hideMenus()
					{
						customMenu.hide();
					}
				}

				QtObject
				{
					id: columnTypesModel
					function getType(index) { return 1 }
				}

				//The context ints and context properties the header reads:
				property int	baseBlockDim:					20
				property int	columnIndex:					0
				property int	columnType:						columnTypeCurrency
				property string	columnCurrencySymbol:			""
				property string	headerText:						"TestColumn"
				property string	columnTitle:					""
				property string	columnDescription:				""
				property bool	columnIsComputed:				false
				property bool	columnIsInvalidated:			false
				property bool	columnIsFiltered:				false
				property string	columnError:					""
				property int	computedColumnType:				0
				property int	computedColumnTypeAnalysis:		3	//computedColumnType::analysis
				property bool	virtual:						false

				DataTableViewColumnHeader
				{
					id:			headerRoot
					objectName:	"headerRoot"
					width:		600
					height:		40
				}
			}
		`;

		//columnTypeCurrency is the context int the harness registers (testqml.cpp); the enums are
		//plain ints to QML, so the stub above can bind to it directly.
		var created = Qt.createQmlObject(qml, this, "tst_datasetcolumnheader_stub");
		verify(created !== null, "the header stub tree did not load");
		return created;
	}

	function theHeader()
	{
		return headerHolder.children.find(function(child) { return child.objectName === "headerRoot"; });
	}

	function theMenu()
	{
		return headerHolder.children.find(function(child) { return child.objectName === "customMenuStub"; });
	}

	function findDoubleClickMouseArea(header)
	{
		//The double-click MouseArea is a direct child of the header root; the type-icon MouseArea
		//lives inside colIconArea.
		for(var i = 0; i < header.children.length; i++)
			if(String(header.children[i]).indexOf("MouseArea") !== -1)
				return header.children[i];
		return null;
	}

	function findTypeIconMouseArea(header)
	{
		//The type-icon MouseArea is not a direct child of the header root: it lives inside
		//colIconArea (the plain Item that holds the symbol glyph and the icon image).
		for(var i = 0; i < header.children.length; i++)
		{
			var child = header.children[i];
			if(String(child).indexOf("MouseArea") !== -1 || child.children === undefined)
				continue;
			for(var j = 0; j < child.children.length; j++)
				if(String(child.children[j]).indexOf("MouseArea") !== -1)
					return child.children[j];
		}
		return null;
	}

	function test_icon_of_computed_column_data()
	{
		return [
			{ tag: "fine",		error: "",	invalidated: false,	icon: "computed.png",	spinner: false	},
			{ tag: "computing",	error: "",	invalidated: true,	icon: "",				spinner: true	},
			{ tag: "failed",	error: "x",	invalidated: true,	icon: "error.png",		spinner: false	}
		]
	}

	function test_icon_of_computed_column(data)
	{
		headerHolder.columnIsComputed		= true
		headerHolder.columnError			= data.error
		headerHolder.columnIsInvalidated	= data.invalidated

		const icon = findChild(headerHolder, "computedColumnIcon")
		verify(icon)
		compare(String(icon.source).split("/").pop(), data.icon)
		compare(findChild(icon, "computedColumnSpinner").visible, data.spinner)
	}

	function init()
	{
		headerHolder = makeHeader();
	}

	function cleanup()
	{
		if(headerHolder)
			headerHolder.destroy();
		headerHolder = null;
	}

	//Fixed in this PR: the MouseArea anchors to colIconArea.right (a legal sibling anchor), like
	//headerTextItem does. If this fails again, the nephew anchor to colIcon.right crept back in:
	//QML silently ignores it, the MouseArea gets no geometry and the double-click is dead
	//everywhere on the header.
	function test_doubleclick_mousearea_has_geometry()
	{
		var header = theHeader();
		verify(header !== undefined, "the header did not instantiate");
		var area = findDoubleClickMouseArea(header);
		verify(area !== null, "the double-click MouseArea should be a direct child of the header root");

		verify(area.width > 0,	"the double-click MouseArea has width " + area.width
								+ ": its anchors.left targets colIcon, which is a child of colIconArea"
								+ " (a nephew), so QML silently ignores the anchor and the MouseArea gets no geometry"
								+ " - double-clicking a column header no longer opens/closes the variable window");
		verify(area.height > 0,	"the double-click MouseArea has height " + area.height);
	}

	//Same repro through the user-visible effect: a double-click on the header body must toggle
	//columnModel.visible. With zero width the event never reaches the MouseArea.
	function test_doubleclick_toggles_variable_window()
	{
		var header = theHeader();
		verify(header !== undefined);
		var area = findDoubleClickMouseArea(header);
		verify(area !== null);
		verify(area.width > 0, "the double-click MouseArea has no geometry, so a double-click cannot reach it");

		//The stubs are QtObjects: they are resources of the holder, not visual children (those are
		//the only things Item.children holds), so look in data, which has both.
		var columnModel = headerHolder.data.find(function(child) { return child.objectName === "columnModelStub"; });
		verify(columnModel !== undefined, "the columnModel stub is gone");
		columnModel.chosenColumn	= -1;
		columnModel.visible			= false;

		//The qmltest runner leaves the test root item hidden, and hit-testing skips hidden items:
		//no synthesized mouse event can land anywhere. Show it, or the double-click goes nowhere
		//even with perfect geometry.
		visible = true;

		//Qt 6 TestCase has no mouseDoubleClick: the double-click is one sequence, so onClicked
		//fires for the first release and onDoubleClicked for the sequence.
		mouseDoubleClickSequence(area, area.width / 2, area.height / 2);
		compare(columnModel.visible, true, "a double-click on the header must open the variable window");

		mouseDoubleClickSequence(area, area.width / 2, area.height / 2);
		compare(columnModel.visible, false, "a second double-click must close the variable window again");
	}

	//A click on the type icon must open the type menu through the REAL CustomMenu: the icon
	//MouseArea is enabled, its geometry covers the icon, and openTypeMenu() reaches toggle()
	//without a QML error (which would leave the menu closed with no visible complaint).
	function test_icon_click_opens_the_type_menu()
	{
		var header		= theHeader();
		var menu		= theMenu();
		verify(header !== undefined, "the header did not instantiate");
		verify(menu !== undefined, "the real CustomMenu did not instantiate");

		var iconArea = findTypeIconMouseArea(header);
		verify(iconArea !== null, "the type-icon MouseArea (inside colIconArea) was not found");
		verify(iconArea.enabled, "the type-icon MouseArea is disabled: computedColumnType/virtual do not resolve in the delegate context");
		verify(iconArea.width > 0 && iconArea.height > 0, "the type-icon MouseArea has no geometry ("
				+ iconArea.width + "x" + iconArea.height + "): the icon Source/area collapsed, so a click cannot reach it");

		//The qmltest runner leaves the test root item hidden, and hit-testing skips hidden items.
		visible = true;

		mouseClick(iconArea, iconArea.width / 2, iconArea.height / 2);

		//CustomMenu.show() defers the visibility flip through Qt.callLater, so give the event
		//loop a moment before concluding the click did nothing.
		tryVerify(function() { return menu.showMe === true; }, 2000,
				  "clicking the type icon must open the type menu (customMenu.showMe stayed false: openTypeMenu() threw or toggle() was never reached)");
		compare(menu.sourceItem, header, "the menu must be anchored to the clicked header");

		//...and it must STAY open: CustomMenu closes itself on active-focus loss (_hadFocus
		//logic), so a focus thief right after the click would flash it shut again.
		wait(300);
		verify(menu.showMe === true, "the type menu closed again immediately after opening (focus stolen or close-on-focus-loss fired)");
	}

	//The CustomMenu role must be a role that actually exists on Qt 6.12: Accessible.Menu was
	//undefined there (the enum carries PopupMenu instead), so the old assignment threw a
	//ReferenceError at every instantiation and the menu ended up without a role.
	function test_custom_menu_role_is_popup_menu()
	{
		var menu = theMenu();
		verify(menu !== undefined, "the real CustomMenu did not instantiate");
		compare(menu.Accessible.role, Accessible.PopupMenu,
				"CustomMenu must expose Accessible.PopupMenu (Accessible.Menu does not exist on Qt 6.12)");
	}
}
