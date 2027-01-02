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
	}
}
