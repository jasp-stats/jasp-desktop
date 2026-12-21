import QtQuick
import QtQuick.Layouts
import QtQuick.Controls as QtC
import QtQuick.Dialogs // ColorPicker (JASP.Controls) uses its ColorDialog
import JASP
import JASP.Controls
 
 // This file is here to trigger qml imports: with static Qt libraries, qt_import_qml_plugins only links the QML plugins imported here.
 // So import here every Qt module that a JASP control imports (see QMLComponents/components), otherwise a form using that control cannot be created.
 
RowLayout
{
	Text { text: "hallo" }
	CheckBox { id: check}
	QtC.CheckBox { id: sss }
	Label
	{
		text: "Hallo" + (check.checked ? " clicked" : "")

		Component.onCompleted: console.log("HALLO")
	}
}
