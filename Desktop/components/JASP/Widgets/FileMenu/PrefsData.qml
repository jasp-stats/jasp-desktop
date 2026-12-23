import QtQuick
import QtQuick.Controls as QTC
import JASP.Widgets
import JASP.Controls


PrefsScrollView
{
	id:                     scrollPrefs

	MenuHeader
	{
		id:			menuHeader
		headertext:	qsTr("Data Preferences")
		helpMD:		allHelp.PrefsData
		addMargin:	false
	}

	PrefsGroupRect
	{
		title:			qsTr("Data synchronization")

		Item
		{
			height:		editCustomEditor.y + editCustomEditor.height
			width:		parent.width

			CheckBox
			{
				id:                     useDefaultEditor

				label:                  qsTr("Use default as external spreadsheet editor.")
				checked:                LINUX || preferencesModel.useDefaultEditor
				onCheckedChanged:       preferencesModel.useDefaultEditor = checked
				enabled:                !LINUX && !preferencesModel.settingIsForced("useDefaultSpreadsheetEditor")
				focus:					true
				KeyNavigation.tab:      editCustomEditor
			}

			Label
			{
				id:					linuxInfo
				text:				qsTr("<i>On Linux the default spreadsheet editor is always used.</i>")
				visible:			LINUX
				textFormat:			Text.StyledText

				anchors
				{
					top:			useDefaultEditor.bottom
					left:			useDefaultEditor.left
					leftMargin:		jaspTheme.subOptionOffset
				}
			}

			Item
			{
				id:					editCustomEditor
				enabled:			!LINUX && !preferencesModel.useDefaultEditor
				width:				parent.width
				height:				browseEditorButton.height
				anchors.top:		useDefaultEditor.bottom

				RoundedButton
				{
					id:					browseEditorButton
					enabled:			!preferencesModel.settingIsForced("spreadsheetEditorName")
					text:				qsTr("Select custom editor")
					onClicked:			preferencesModel.browseSpreadsheetEditor()
					anchors.left:		parent.left
					anchors.leftMargin: jaspTheme.subOptionOffset

					KeyNavigation.tab:      customEditorText
					activeFocusOnTab:		true
				}

				Rectangle
				{
					anchors
					{
						left:			browseEditorButton.right
						right:			parent.right
						top:			parent.top
						bottom:			parent.bottom
					}

					height:				browseEditorButton.height
					color:				jaspTheme.white
					border.color:		jaspTheme.buttonBorderColor
					border.width:		1

					TextInput
					{
						id:					customEditorText
						enabled:			!preferencesModel.settingIsForced("spreadsheetEditorName")
						text:				preferencesModel.customEditor
						clip:				true
						font:				jaspTheme.font
						onTextChanged:		preferencesModel.customEditor = text
						color:				jaspTheme.textEnabled

						KeyNavigation.tab:	syncWhenDroppedDatafile

						anchors
						{
							left:			parent.left
							right:			parent.right
							verticalCenter:	parent.verticalCenter
							margins:		jaspTheme.generalAnchorMargin
						}

						Connections
						{
							target:					preferencesModel
							function onCustomEditorChanged(customEditor) { customEditorText.text = customEditor; }
						}
					}
				}
			}
		}

		CheckBox
		{
			id:						syncWhenDroppedDatafile
			enabled:				!preferencesModel.settingIsForced("syncDroppedDatafile")
			label:					qsTr("Synchronize when a new data file is dropped into JASP")
			checked:				preferencesModel.syncDroppedDatafile
			onCheckedChanged:       preferencesModel.syncDroppedDatafile = checked

			KeyNavigation.tab:      autoSave
		}
	}

	PrefsGroupRect
	{
		id:				savingRect
		title:			qsTr("Save settings")

		CheckBox
		{
			id:					autoSave
			enabled:			!preferencesModel.settingIsForced("autoSaveOn")
			label:				qsTr("Automatically save a backup of your workspace")
			checked:			preferencesModel.autoSaveAtAll
			onCheckedChanged:	preferencesModel.autoSaveAtAll = checked
			toolTip:			qsTr("When enabled this will save a copy of your workspace in a folder next to the logs. If JASP crashes with otherwise unsaved changes this backup will make sure you don't lose all your work.")

			KeyNavigation.tab:	autoSaveInterval
		}

		SpinBox
		{
			id:					autoSaveInterval
			enabled:			!preferencesModel.settingIsForced("autoSaveInterval")
			text:				qsTr("Autosave interval in minutes")
			value:				preferencesModel.autoSaveIntervalSec / 60
			onValueChanged:		preferencesModel.autoSaveIntervalSec = (value  * 60)
			from:				1

			KeyNavigation.tab:	askRecoveryFiles

			toolTip:	qsTr("Interval in minutes between autosaves.")
		}

		CheckBox
		{
			id:					askRecoveryFiles
			enabled:			!preferencesModel.settingIsForced("askRecoveryFiles")
			label:				qsTr("Ask to recover unsaved files at startup")
			checked:			preferencesModel.askRecoveryFiles
			onCheckedChanged:	preferencesModel.askRecoveryFiles = checked
			toolTip:			qsTr("When enabled JASP offers to recover autosaved files from a previous session at startup. Turning this off also hides the 'Don't show again' prompt.")

			KeyNavigation.tab:	orderByDefault
		}

	}


	PrefsGroupRect
	{
		id:				importRect
		title:			qsTr("Import settings")

		CheckBox
		{
			id:					orderByDefault
			enabled:			!preferencesModel.settingIsForced("orderByValueByDefault")
			label:				qsTr("Order labels by value by default")
			checked:			preferencesModel.orderByValueByDefault
			onCheckedChanged:	preferencesModel.orderByValueByDefault = checked
			toolTip:			qsTr("This might incur a slowdown while loading very large datasets with lots of scalars. Think 1 million+ rows of random floating point numbers.\nIf you find that loading of such a file is slow you can disable this option.")

			KeyNavigation.tab:	thresholdScale
		}


		SpinBox
		{
			id:					thresholdScale
			enabled:			!preferencesModel.settingIsForced("ThresholdScale")
			text:				qsTr("Threshold for Scale")
			value:				preferencesModel.thresholdScale
			onValueChanged:		preferencesModel.thresholdScale = value

			KeyNavigation.tab:	resetDataWithThresholdButton

			toolTip:	qsTr("If a variable has more distinct integer values than this it will be interpreted as scale.")

			Button
			{
				id:				resetDataWithThresholdButton
				label:			qsTr("Reset types of loaded variables")
				visible:		mainWindow.dataAvailable
				onClicked:		mainWindow.resetVariableTypes()
				anchors
				{
					top:		thresholdScale.top
					left:		thresholdScale.right
					leftMargin: jaspTheme.generalAnchorMargin
				}

				KeyNavigation.tab:	maxScaleLevels
			}
		}

		SpinBox
		{
			id:					maxScaleLevels
			enabled:			!preferencesModel.settingIsForced("maxScaleLevels")
			text:				qsTr("Maximum allowed levels for scale when used as nominal/ordinal")
			value:				preferencesModel.maxScaleLevels
			onValueChanged:		preferencesModel.maxScaleLevels = value

			KeyNavigation.tab:	missingValueDataLabelInput

			toolTip:	qsTr("For analysis accepting only nominal or ordinal for some variables, if a scale variable is used, JASP checks whether the number of levels of this variable exceeds this maximum.")
		}

	}


	PrefsGroupRect
	{
		id:				missingValuesSettings
		title:			qsTr("Missing values setting")

		Item
		{
			id:				missingValueDataLabelItem
			height:			missingValueDataLabelInput.height
			width:			parent.width

			Label
			{
				id:					missingValueDataLabelLabel
				text:				qsTr("Show missing values as: ")

				anchors
				{
					left:			parent.left
					verticalCenter:	parent.verticalCenter
				}
			}

			PrefsTextInput
			{
				id:					missingValueDataLabelInput
				enabled:			!preferencesModel.settingIsForced("dataNALabel")

				text:				preferencesModel.dataLabelNA
				onEditingFinished:	preferencesModel.dataLabelNA = text
				nextEl:				missingValuesList

				anchors
				{
					left:		missingValueDataLabelLabel.right
					right:		parent.right
				}
			}
		}

		Item
		{
			width:			parent.width
			height:			missingValuesList.height

			PrefsMissingValues
			{
				id:							missingValuesList
				model:						preferencesModel
				valuesEditable:				!preferencesModel.settingIsForced("MissingValueList")
				showResetWorkspaceButton:	true
				resetButtonLabel:			qsTr("Reset with standard values")
				resetButtonTooltip:			qsTr("Reset missing values with the standard JASP missing values")
				KeyNavigation.tab:			WINDOWS ? noBomNative : useDefaultEditor
			}
		}
	}

	PrefsGroupRect
	{
		visible:	WINDOWS
		enabled:	WINDOWS
		title:		qsTr("Windows workaround")

		CheckBox
		{
			id:					noBomNative
			enabled:			!preferencesModel.settingIsForced("WindowsNoBomNative")
			label:				qsTr("Assume CSV is the selected codepage, when no BOM is specified.")
			checked:			preferencesModel.windowsNoBomNative
			onCheckedChanged:	preferencesModel.windowsNoBomNative = checked
			toolTip:			qsTr("See documentation for more information ")

			KeyNavigation.tab:		codePageSelection
		}



		DropDown
		{
			id:			 			codePageSelection
			enabled:				preferencesModel.windowsNoBomNative && WINDOWS //&& !windowsCodePagesHelper.error
			toolTip:				qsTr("See documentation for more information ")
			values:			 		WINDOWS ? windowsCodePagesHelper.codePageIDs : []
			addEmptyValue:			true
			showEmptyValueAsNormal:	true
			addLineAfterEmptyValue:	true
			placeholderText:		qsTr("Choose codepage here")
			startValue:				WINDOWS ? windowsCodePagesHelper.codePageID : ""
			onValueChanged: 		if(WINDOWS) windowsCodePagesHelper.codePageID = value

			KeyNavigation.tab:		useDefaultEditor
		}
	}
}
