//
// Copyright (C) 2013-2022 University of Amsterdam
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
import JASP.Widgets
import QtQuick.Controls as QC
import JASP.Controls
import QtQuick.Layouts as LQ
import JASP

QC.ScrollView
{
    id:						scrollDB
    focus:					true
	onActiveFocusChanged:	if(activeFocus) dbDriver.forceActiveFocus();
    Keys.onLeftPressed:		fileMenu.focusSelectedResourceButton();
    contentWidth:           availableWidth
    contentHeight:          colDB.height

    Column
    {
        id:             colDB
        width:			scrollDB.width
        spacing:		jaspTheme.rowSpacing

        MenuHeader
        {
            id:             menuHeader
            headertext:     qsTr("Database")
            helpMD:         allHelp.Database
            addMargin:      false
            width:			scrollDB.width - (2 * jaspTheme.generalMenuMargin)
            x:				jaspTheme.generalMenuMargin

			activeFocusOnTab: true
        }

		ErrorMessage
        {
			id:						warning
			warning:				true
			visible:				preferencesModel.dbShowWarning && fileMenuModel.database.rememberMe
			dontShowAgain:			preferencesModel.dbShowWarning
			onDontShowAgainClicked: preferencesModel.dbShowWarning = false
			text:					qsTr(
"<i>Warning!</i>
<br><br>
JASP stores the password to your database in jasp-files, while not directly readable it is easy to extract.
If you <b>share this file</b> that means the recipients and whoever they share the file with could extract the password with some effort.
<br><br>
In case you are trying to connect to a production or even just network-accessible database:
<br>
We <b>strongly urge</b> you to make a special user for JASP in your database with as <i>few permissions</i> as needed.
<br><br>
For a local or toy database this is probably overkill, but use your own judgement."
    )

            anchors
            {
                left:		parent.left
                right:		parent.right
                margins:	jaspTheme.generalAnchorMargin
            }
        }

        PrefsGroupRect
        {
			id:		databaseGroup

			title:	qsTr("Select database")


            Item
            {
                anchors.left:		parent.left;
                anchors.right:		parent.right;
                height:				Math.max(dbDriverLabel.contentHeight, dbDriver.implicitHeight)

                Text
                {
                    id:						dbDriverLabel
					text:					qsTr("DB driver")

                    anchors.verticalCenter: parent.verticalCenter
                    width:					dbHostnameLabel.width
                }


				DropDown
				{
					id:							dbDriver
					x:							dbHostnameLabel.width
					width:						dbHostnameInput.width
					values:		 				fileMenuModel.database.dbTypes
					startValue:				 	fileMenuModel.database.dbTypes[0]
					onValueChanged:				fileMenuModel.database.setDbTypeFromIndex(currentIndex);
					KeyNavigation.tab:			dbHostnameInput

					function showDbType()		{ currentIndex = fileMenuModel.database.dbTypeIndex }
					Component.onCompleted:		showDbType()

					Connections
					{
						target:						fileMenuModel.database
						function onDbTypeChanged()	{ dbDriver.showDbType() }
					}
				}
            }

            Item
            {
                id:					dbHostnameItem
                anchors.left:		parent.left;
                anchors.right:		parent.right;
                height:				Math.max(dbHostnameLabel.contentHeight, dbHostnameInput.implicitHeight)

                Text
                {
                    id:						dbHostnameLabel
                    text:					qsTr("Hostname")

                    anchors.verticalCenter: parent.verticalCenter
                    width:					jaspTheme.generalAnchorMargin + Math.max(contentWidth, dbPortLabel.contentWidth, dbNameLabel.contentWidth, dbUsernameLabel.contentWidth, dbPasswordLabel.contentWidth, dbDriverLabel.contentWidth)
                }

                PrefsTextInput
                {
					id:					dbHostnameInput
					nextEl:				dbPortInput.textInput
					text:				fileMenuModel.database.hostname
					onEditingFinished:	fileMenuModel.database.hostname = text;

					x:					dbHostnameLabel.width
					width:				parent.width - dbHostnameLabel.width
                }
            }

            Item
            {
                anchors.left:		parent.left;
                anchors.right:		parent.right;
                height:				dbHostnameItem.height

                Text
                {
                    id:						dbPortLabel
                    text:					qsTr("Port")
                    width:					dbHostnameLabel.width
                    anchors.verticalCenter: parent.verticalCenter
                }


                PrefsTextInput
                {
					id:						dbPortInput
					nextEl:					dbNameInput.textInput
					text:					fileMenuModel.database.port
					onEditingFinished:		fileMenuModel.database.port = parsePortNum(text)
					textInput.validator:	JASPDoubleValidator { id: intValidator; bottom: 0; top: 9999999999999; decimals: 0 }

                    x:				dbHostnameLabel.width
                    width:			dbHostnameInput.width

					function parsePortNum(value)
					{
						let num = parseInt(value);
						return  (isNaN(num) || num >= 2 ** 16) ? 0 : num; //2**16-1 is the maximum port num
					}
                }
            }

            Item
            {
                anchors.left:		parent.left;
                anchors.right:		parent.right;
                height:				dbHostnameItem.height

                Text
                {
                    id:						dbNameLabel
                    text:					qsTr("Name")
                    width:					dbHostnameLabel.width
                    anchors.verticalCenter: parent.verticalCenter
                }

                PrefsTextInput
                {
					id:					dbNameInput
					nextEl:				browseDbButton
					text:				fileMenuModel.database.database
					onEditingFinished:	fileMenuModel.database.database = text;

					x:					dbHostnameLabel.width
					width:				dbHostnameInput.width - (!browseDbButton.enabled ? 0 : browseDbButton.width + jaspTheme.generalAnchorMargin)
                }

				RoundedButton
				{
					id:					browseDbButton
					text:				qsTr("Browse")
					KeyNavigation.tab:	dbUsernameInput.textInput
					enabled:			fileMenuModel.database.dbMaybeFile
					visible:			enabled
					onClicked:			fileMenuModel.database.browseDbFile();
					anchors.right:		parent.right
					activeFocusOnTab:	enabled
				}
            }

            Item
            {
                anchors.left:		parent.left;
                anchors.right:		parent.right;
                height:				dbHostnameItem.height

                Text
                {
                    id:						dbUsernameLabel
                    text:					qsTr("Username")
                    width:					dbHostnameLabel.width
                    anchors.verticalCenter: parent.verticalCenter
                }

                PrefsTextInput
                {
					id:					dbUsernameInput
					nextEl:				dbPasswordInput.textInput
					text:				fileMenuModel.database.username
					onEditingFinished:	fileMenuModel.database.username = text;

					x:					dbHostnameLabel.width
					width:				dbHostnameInput.width
                }
            }

            Item
            {
                anchors.left:		parent.left;
                anchors.right:		parent.right;
                height:				dbHostnameItem.height

                Text
                {
                    id:						dbPasswordLabel
                    text:					qsTr("Password")
                    width:					dbHostnameLabel.width
                    anchors.verticalCenter: parent.verticalCenter
                }

                PrefsTextInput
                {
                    id:						dbPasswordInput
					nextEl:					rememberMe
                    text:					fileMenuModel.database.password
					onEditingFinished:		fileMenuModel.database.password = text;

                    textInput.echoMode:		TextInput.Password

                    x:						dbHostnameLabel.width
                    width:					dbHostnameInput.width
                }
            }

			Item
			{
				anchors.left:		parent.left;
				anchors.leftMargin: dbPasswordInput.x
				anchors.right:		parent.right;
				height:				Math.max(rememberMe.height, connectButton.height)

				CheckBox
				{
					id:					rememberMe
					KeyNavigation.tab:	connectButton
					label:				qsTr("Remember me")
					checked:			fileMenuModel.database.rememberMe
					onCheckedChanged:	fileMenuModel.database.rememberMe = checked;
				}

				RoundedButton
				{
					id:					connectButton
					text:				qsTr("Connect to database")
					onClicked:			fileMenuModel.database.connect();
					KeyNavigation.tab:	dbQuery.textInput
					activeFocusOnTab:	true
					anchors.right:		parent.right
				}
			}

            RowLayout
            {
                width:						parent.width

                enabled:					fileMenuModel.database.connected

                Text
                {
                    id:						dbQueryLabel
                    text:					qsTr("Query")
                    width:					implicitWidth + jaspTheme.generalAnchorMargin
                    //anchors.verticalCenter: parent.verticalCenter
                }

                PrefsTextInput
                {
                    id:						dbQuery
                    nextEl:					runQuery
                    text:					fileMenuModel.database.query
					onEditingFinished:		fileMenuModel.database.query = text
                    LQ.Layout.fillWidth:	true
                }

                RoundedButton
                {
                    id:						runQuery
                    text:					qsTr("Execute")
                    onClicked:				fileMenuModel.database.runQuery();
                    KeyNavigation.tab:		loadResults
					activeFocusOnTab:		true
                }
            }

        }

        PrefsGroupRect
        {
            id:			previewGroup
            title:		qsTr("Preview data")
            enabled:	fileMenuModel.database.connected && fileMenuModel.database.resultsOK

            Item
            {
                height:			childrenRect.height
                anchors
                {
                    left:		parent.left
                    right:		parent.right
                    margins:	jaspTheme.generalAnchorMargin
                }

                RoundedButton
                {
                    id:						loadResults
                    text:					qsTr("Load into JASP")
                    onClicked:				fileMenuModel.database.importResults();
                    KeyNavigation.tab:		intervalSpinner
                    anchors.left:			parent.left
					activeFocusOnTab:		true
                }

                SpinBox
                {
                    id:					intervalSpinner
                    value:				fileMenuModel.database.interval
                    onValueChanged:		if(value != "") fileMenuModel.database.interval = value
                    from:				0
                    //to:					24 * 60 * 7 // do we want to allow for an interval bigger than a week?
                    defaultValue:		0
                    stepSize:			1
                    text:				qsTr("Synching interval in minutes: ")
                    toolTip:			qsTr("0 means no automatic synching, but you can still synch manually by pressing %1").arg(fileMenuModel.syncShortcut)
                    anchors.right:		parent.right

                    Connections
                    {
                        target:						fileMenuModel.database
                        function onIntervalChanged()	{ intervalSpinner.value = fileMenuModel.database.interval }
                    }
                }
            }


			Rectangle
			{
				border.color:	jaspTheme.borderColor
				border.width:	1
				radius:			jaspTheme.borderRadius
				color:			fileMenuModel.database.connected || fileMenuModel.database.lastError == "" ?jaspTheme.white : jaspTheme.controlErrorBackgroundColor
				width:			parent.width
				height:			sqlOutput.height

				QC.TextArea
				{
					id:				sqlOutput
					height:			contentHeight < 100 ? 100 : contentHeight
					text:			fileMenuModel.database.connected ? fileMenuModel.database.queryResult : fileMenuModel.database.lastError
					font:			jaspTheme.font
					color:			fileMenuModel.database.connected ?jaspTheme.textEnabled : fileMenuModel.database.lastError != "" ? jaspTheme.controlErrorTextColor : jaspTheme.textDisabled
					width:			parent.width
					wrapMode:		TextEdit.Wrap
					readOnly:		true
					selectByMouse:	true
				}
			}
        }
    }

    MouseArea
    {
        z:				-5
        anchors.fill:	parent
        onClicked:		scrollDB.forceActiveFocus()
    }
}
