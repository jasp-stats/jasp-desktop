//
// Copyright (C) 2013-2018 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//


import QtQuick
import QtQuick.Layouts



/*!
    \qmltype Divider
    \inqmlmodule JASP.Controls 1.0
    \brief A horizontal line separator with an optional centered label.

    Renders a thin horizontal rule across the full form width. When a label is provided,
    it is centered over the line with a background fill to create a visual break between sections.

    \note Divider does not bind to R options. It is a layout-only control.

    \section1 Properties

    \list
    \li \b label (string) - Text displayed centered on the divider line. Default: "" (no label).
    \endlist

    \section1 Example

    \qml
    Divider { label: qsTr("Advanced Options") }
    \endqml
*/
Item
{
	property alias label: titleText.text

	Layout.columnSpan: parent && parent.columns !== undefined ? parent.columns : 1
	implicitWidth: parent.width
	implicitHeight: separator.height

	Rectangle
	{
		id: separator
		border.width: 1
		height: 2
		width: parent.implicitWidth
		border.color: jaspTheme.gray
	}

	Rectangle
	{
		id: title
		anchors.centerIn: separator
		height: titleText.implicitWidth
		width: titleText.implicitWidth + 6
		color: jaspTheme.analysisBackgroundColor
		visible: label !== ''
		Text
		{
			id: titleText
			font: jaspTheme.fontLabel
			anchors.centerIn: parent
		}
	}
}
