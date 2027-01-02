import QtQuick
import QtTest
import JASP
import "qrc:/components/JASP/Widgets" //See tst_datasetcolumnheader.qml

//A menu that does not fit below the place it belongs to moves up, until all of it shows or it reaches the ribbon
Item
{
	id:		root
	width:	800
	height:	600

	function mod(a, n) { return ((a % n) + n) % n }

	//What the menu expects around it, see MainWindow.qml
	Item		{ id: mainWindowRoot;	width: 800; height: 600 }
	QtObject	{ id: resultMenuModel }
	QtObject	{ id: resultsJsInterface;	function runJavaScript(script) {} }
	QtObject	{ id: preferencesModel;	property real uiScale: 1 }

	Item		{ id: anchorItem;		width: 50; height: 20 }
	CustomMenu	{ id: menu;				sceneTop: 100 }

	TestCase
	{
		name:	"TestCustomMenuPlace"
		when:	windowShown

		function initTestCase() //The theme of the tests has no sizes
		{
			jaspTheme.contentMargin		= 5
			jaspTheme.menuItemHeight	= 25
			jaspTheme.menuSpacing		= 2
		}

		function test_place_data()
		{
			return [
				{ tag: "fits",						entries: 3,		y: 200,	below: true		},
				{ tag: "moves up",					entries: 3,		y: 570,	below: false	},
				{ tag: "higher than the window",	entries: 40,	y: 300,	below: false	},
				{ tag: "opened from the ribbon",	entries: 40,	y: 50,	below: true		}
			]
		}

		function test_place(data)
		{
			anchorItem.y = data.y

			const names = []
			for(let i = 0; i < data.entries; i++)
				names.push("Entry " + i)

			menu.show(anchorItem, { model: names, functionCall: function(index) {}, hasIcons: false }, 0, 0)
			tryVerify(() => menu.showMe && menu.currentIndex === 0) //The first entry is chosen when it is open
			tryVerify(() => menu.height > 50 && menu.y + menu.height <= root.height + 1)

			if(data.below)	tryVerify(() => menu.y === menu.wantedY)
			else			tryVerify(() => menu.y >= menu.sceneTop && Math.abs(menu.y + menu.height - root.height) <= 1)

			menu.hide()
		}

		function test_scrolls_when_the_window_gets_smaller()
		{
			jaspTheme.contentMargin		= 5.5 //Like with another scale of the interface
			jaspTheme.menuItemHeight	= 27.5
			jaspTheme.menuSpacing		= 2.2

			const names = []
			for(let i = 0; i < 80; i++)
				names.push("Entry " + i)

			menu.show(anchorItem, { model: names, functionCall: function(index) {}, hasIcons: false }, 0, 0)
			tryVerify(() => menu.currentIndex === 0 && menu.currentMenuItem(79))
			for(let i = 0; i < 45; i++)
				keyClick(Qt.Key_Down)

			const flickable = findChild(menu, "menuFlickable")
			for(let i = 1; i <= 100; i++)
			{
				const height = flickable.height
				mainWindowRoot.height -= i < 100 ? 1 : 100
				tryVerify(() => flickable.height !== height)
			}

			const entry = menu.currentMenuItem(45), y = entry.mapToItem(flickable, 0, 0).y
			verify(y >= 0 && y + entry.height <= flickable.height, "it is at " + y)

			menu.hide()
			mainWindowRoot.height = 600
			initTestCase()
		}

		function test_scrolls_while_entries_are_loaded()
		{
			anchorItem.y = 50

			const names = []
			for(let i = 0; i < 80; i++)
				names.push("Entry " + i)

			menu.show(anchorItem, { model: names, functionCall: function(index) {}, hasIcons: false }, 0, 0)
			tryVerify(() => menu.currentIndex === 0)
			keyClick(Qt.Key_Up)
			compare(menu.currentIndex, 79)

			const flickable = findChild(menu, "menuFlickable")
			tryVerify(() => menu.currentMenuItem(79))
			tryVerify(() =>
			{
				const entry = menu.currentMenuItem(79), y = entry.mapToItem(flickable, 0, 0).y
				return y >= 0 && y + entry.height <= flickable.height
			})

			flickable.contentY = 100 //Like the mouse wheel or the scroll bar
			const height = flickable.height
			mainWindowRoot.height -= 10
			tryVerify(() => flickable.height !== height)
			compare(flickable.contentY, 100)
			mainWindowRoot.height += 10

			menu.hide()
		}

		function test_keys_skip_separators()
		{
			const names = ["a", "---", "b", "---"]
			menu.show(anchorItem, { model: names, functionCall: function(index) {}, hasIcons: false }, 0, 0)
			tryVerify(() => menu.currentIndex === 0)
			for(let i = 0; i < names.length; i++)
				tryVerify(() => menu.currentMenuItem(i))

			keyClick(Qt.Key_Down)
			compare(menu.currentIndex, 2)
			keyClick(Qt.Key_Down)
			compare(menu.currentIndex, 0)
			keyClick(Qt.Key_Up)
			compare(menu.currentIndex, 2)

			menu.hide()
		}

		function test_keys_skip_separators_that_are_not_loaded()
		{
			const names = ["---"]
			for(let i = 0; i < 200; i++)
				names.push("Entry " + i)
			names.push("---")

			menu.show(anchorItem, { model: names, functionCall: function(index) {}, hasIcons: false }, 0, 0)
			tryVerify(() => menu.currentIndex !== -1)
			compare(menu.currentIndex, 1)
			keyClick(Qt.Key_Up)
			compare(menu.currentIndex, 200)

			menu.hide()
		}

		function test_scrolls_with_keys()
		{
			anchorItem.y = 50

			const names = []
			for(let i = 0; i < 40; i++)
				names.push("Entry " + i)

			menu.show(anchorItem, { model: names, functionCall: function(index) {}, hasIcons: false }, 0, 0)
			tryVerify(() => menu.showMe && menu.currentIndex === 0)

			const flickable = findChild(menu, "menuFlickable")
			verify(flickable)
			tryVerify(() => menu.currentMenuItem(39)) //They are loaded one after another

			function checkEntry(index)
			{
				compare(menu.currentIndex, index)
				const entry = menu.currentMenuItem(index)
				const y		= entry.mapToItem(flickable, 0, 0).y
				verify(y >= 0 && y + entry.height <= flickable.height, "entry " + index + " is at " + y)
			}

			for(let i = 1; i < 40; i++)
			{
				keyClick(Qt.Key_Down)
				checkEntry(i)
			}

			keyClick(Qt.Key_Down) //Around to the first one
			checkEntry(0)
			compare(flickable.contentY, 0)

			keyClick(Qt.Key_Up)
			checkEntry(39)

			for(let i = 38; i >= 0; i--)
			{
				keyClick(Qt.Key_Up)
				checkEntry(i)
			}

			menu.hide()
		}
	}
}
