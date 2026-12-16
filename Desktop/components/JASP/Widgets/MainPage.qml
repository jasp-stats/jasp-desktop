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
import QtWebEngine
import QtWebChannel
import JASP
import QtQuick.Controls
import JASP.Controls		as JC

Item
{
	id: splitViewContainer

	Accessible.role:	Accessible.Pane
	Accessible.name:	qsTr("Main Page")

	// The MainPage has 3 panels: Data, Analyses form and Results.
	// There are 3 configurations: only data, only analyses with results or all 3 panels.
	// Between these 3 panels, there are 2 handles: handleBetweenDataAndAnalyses & handleBetweenAnalysesAndResults: if there are only data
	// then no handle is displayed, if there are only analyses with results, then only handleBetweenAnalysesAndResults is displayed, and if
	// there are data and analyses, then both handles are displayed.
	// We cannot use the QML SplitView, since we cannot use click events on the handles (since Qt 6.3.2),
	// so to simulate the handles between the panels, we just use rectangles that can be dragged on the X axe.
	// The Analyses form panel has always the same width, so if we drag the first handle, the second handle should move at the same pace.
	// To coordinate the panels in function of the handles movement, all positions and widths of the panels are deduced from the position
	// of handleBetweenDataAndAnalyses (except when handleBetweenAnalysesAndResults is dragged, then this handle determine temporary the
	// position of the rest)

	property bool hasData:		mainWindow.dataAvailable
	property bool hasAnalysis:	mainWindow.analysesAvailable && !ribbonModel.dataMode
	property bool keepDataPanelMaximised: false

	function minimizeDataPanel()
	{
		handleDataAnalyses.x = 0
		keepDataPanelMaximised = false
	}

	function maximizeDataPanel()
	{
		handleDataAnalyses.x = splitViewContainer.width - (hasAnalysis ? handleAnalysesResults.width : 0)
	}

	function changeFocusToDataViewer()
	{
		maximizeDataPanel();
		dataPanel.focusDataTableView();
	}

	Connections
	{
		target:		analysesModel
		function onAnalysisAdded()
		{
			// When adding an analysis, if the analyses pane is cut or the results pane has not enough space, hide the data panel
			if (resultsPane.width < jaspTheme.resultWidth || analysesPane.x < 0)
				minimizeDataPanel()
		}
	}

	Connections
	{
		target:		mainWindow
		function	onHideDataPanel() { minimizeDataPanel() }
	}

	onHasDataChanged:
	{
		if (hasData && !hasAnalysis)	maximizeDataPanel()
		else							minimizeDataPanel()
	}

	onWidthChanged:
	{
		if (keepDataPanelMaximised || (handleDataAnalyses.visible && handleDataAnalyses.x > (width - handleDataAnalyses.width))) maximizeDataPanel()
	}

	DataPanel
	{
		id:						dataPanel
		visible:				hasData
		width:					hasAnalysis ? handleDataAnalyses.x + 1 : parent.width // -1 is for the border to the right
		height:					parent.height
	}

	JASPSplitHandle
	{
		id:					handleDataAnalyses
		x:					0 // All other items are depending on this point
		visible:			hasData && hasAnalysis
		onArrowClicked:
		{
			if (pointingLeft) minimizeDataPanel()
			else
			{
				maximizeDataPanel()
				keepDataPanelMaximised = true
			}
		}
		pointingLeft:		x > 0
		toolTipArrow:		pointingLeft ? qsTr("Hide data")  : qsTr("Show data")
		toolTipDrag:		pointingLeft ? qsTr("Resize data/results") : qsTr("Drag to show data")
		onXChanged:			checkPosition(false)
		onDraggingChanged:	{ checkPosition(true); keepDataPanelMaximised = false }

		JC.ALTNavigation.enabled:				true
		JC.ALTNavigation.onTagMatch:			{ arrowClicked(); }
		JC.ALTNavigation.requestedPostfix:		"D"
		JC.ALTNavigation.y:					height / 2 - 25 * jaspTheme.uiScale

		function checkPosition(forceCheck)
		{
			if (forceCheck || !dragging)
			{
				// When there is no data, the handle is not visible, but is still used to position the other items: then this handle might be negative.
				// Also when the analysesPane is open, then you may drag this handle outside at the left of the container.
				if (x < 0 && !analysesModel.visible && hasData)
					x = 0

				else if (x + width > parent.width)
					x = parent.width - width // Take care that this handle is always inside the container
			}
		}
	}

	Item
	{
		id:				analysesPane
		anchors.left:	handleDataAnalyses.right
		width:			analysesForm.width + extraBorder.width
		height:			parent.height

		Rectangle
		{
			// When there is an analysis without data, add an axtra border at the left side of the analysis form
			id:						extraBorder
			width:					visible ? jaspTheme.splitHandleWidth : 0
			visible:				!hasData && hasAnalysis && analysesModel.visible
			color:					jaspTheme.uiBackground
			border.width:			1
			border.color:			jaspTheme.uiBorder
			anchors
			{
				top:				parent.top
				bottom:				parent.bottom
				left:				parent.left
				leftMargin:			-1
				topMargin:			-1
				bottomMargin:		-1
			}

		}

		AnalysisForms
		{
			id:						analysesForm
			visible:				hasAnalysis && analysesModel.visible
			width:					hasAnalysis ? implicitWidth : 0
			height:					parent.height
			x:						extraBorder.width
		}
	}


	JASPSplitHandle
	{
		id:						handleAnalysesResults
		anchors.left:			!dragging ? analysesPane.right : undefined
		visible:				hasAnalysis && !ribbonModel.dataMode
		pointingLeft:			analysesModel.visible
		onArrowClicked:			analysesModel.visible = !analysesModel.visible
		toolTipDrag:			hasData	? (handleAnalysesResults.pointingLeft	? qsTr("Resize data/results")	: qsTr("Drag to show data")) : ""
		toolTipArrow:			analysesModel.visible							? qsTr("Hide input options")	: qsTr("Show input options")
		removeLeftBorder:		true //!analysesModel.visible

		Binding
		{
			// When dragging, the handleDataAnalyses must follow the movement of handleAnalysesResults
			target:			handleDataAnalyses
			property:		"x"
			value:			handleAnalysesResults.x + handleAnalysesResults.dragX - handleDataAnalyses.width - analysesPane.width
			when:			handleAnalysesResults.dragging
			restoreMode:	Binding.RestoreNone
		}

		onDraggingChanged:
		{
			if (dragging)
				return

			if (!hasData && !analysesModel.visible && x > 0)
				analysesModel.visible = true

			checkPosition(true)

		}

		onXChanged: checkPosition(false)

		function checkPosition(forceCheck)
		{
			if((!visible || dragging) && !forceCheck)
				return

			if (x < 0)
			{
				// We have moved the handle outside the container to the left: the analyses form panel must be hidden, and take care that the handleDataAnalyses appears.
				//analysesModel.visible = false
				handleDataAnalyses.x = - (handleDataAnalyses.width + analysesPane.width)
			}
			else if (!hasData && x > analysesPane.width)
				// If there is no data, the handle should not move more to the right than the widh of the analyses form panel.
				handleDataAnalyses.x = - handleDataAnalyses.width
		}

	}

	Rectangle
	{
		id:						resultsPane
		anchors
		{
			top:				parent.top
			left:				handleAnalysesResults.right
			right:				parent.right
			bottom:				parent.bottom
		}
		visible:				hasAnalysis && !ribbonModel.dataMode
		color:					analysesModel.currentAnalysisIndex !== -1 ? jaspTheme.uiBackground : jaspTheme.white

		JC.ALTNavigation.enabled:				true
		JC.ALTNavigation.requestedPostfix:		"R"
		JC.ALTNavigation.onTagMatch:			{ resultsView.forceActiveFocus(); }

		Rectangle
		{
			id:						searchRectangle
			height:					searchBar.height + 2*jaspTheme.generalAnchorMargin
			z:						1
			anchors
			{
				left:			parent.left
				right:			parent.right
				bottom:			parent.bottom
			}
			visible:			false
			color:				jaspTheme.uiBackground
			border.color:		jaspTheme.uiBorder
			border.width:		1

			JC.TextField
			{
				id:						searchBar
				placeholderText:		qsTr("Search in results:")
				value:					""
				Keys.onEscapePressed:	searchRectangle.visible = false
				Keys.onReturnPressed:	search(displayValue)
				onValueChanged:			search(displayValue)
				onDisplayValueChanged:	search(displayValue)
				onVisibleChanged:		search("")
				moveFocusOnEdit:		false

				function startSearching()
				{
					searchRectangle.visible = true
					forceActiveFocus();
				}

				//The one Ctrl+F of the main window. Both this results search and the data view's find bar want
				//it, and two enabled shortcuts on one key cancel each other out (Qt reports them as ambiguous and
				//runs neither), so this shortcut decides: the results search when there are results to search
				//and the focus is not in the data panel, the data find bar otherwise - also when nothing in the
				//data view has the focus yet, e.g. right after loading data or clicking the ribbon.
				//On macOS "Ctrl" is Cmd, the platform's find key; the physical Control key (Meta) is accepted too.
				Shortcut
				{
					sequences:		MACOS ? ["Ctrl+F", "Meta+F"] : ["Ctrl+F"]
					onActivated:
					{
						if(hasAnalysis && !focusIsInside(dataPanel.Window.activeFocusItem, dataPanel))
							searchBar.startSearching()
						else if(dataPanel.visible)
							dataPanel.openDataFind()
					}
					
					function focusIsInside(focusItem, container) { for(var item = focusItem; item; item = item.parent) if(item === container) return true; return false }
				}

				function search(thisText) { if(resultsView) resultsView.findText(thisText); }

				anchors
				{
					left:			parent.left
					right:			closeButton.left
					bottom:			parent.bottom
					margins:		jaspTheme.generalAnchorMargin
				}
				fieldWidth:				parent.width - (jaspTheme.scrollbarBoxWidthBig + closeButton.width)
			}

			JC.MenuButton
			{
				id:					closeButton
				anchors
				{
					right:			searchRectangle.right
					verticalCenter: searchBar.verticalCenter
					margins:		jaspTheme.generalAnchorMargin
				}
				height:				searchBar.height
				width:				height
				iconSource:			jaspTheme.iconPath + "close-button.png"
				onClicked:			searchRectangle.visible = false
				toolTip:			qsTr("Close search bar")
				radius:				height
			}
		}

		WebEngineView
		{
			id:						resultsView
			clip:                   true
			anchors.fill:			parent
			anchors.leftMargin:		1

			focus:					true
			activeFocusOnTab:		true

			Accessible.role:			Accessible.WebDocument
			Accessible.name:			qsTr("Results")
			Accessible.description:		qsTr("Results")
			

			url:					resultsJsInterface.resultsPageUrl

			zoomFactor:				resultsJsInterface.zoom

			onContextMenuRequested: (request) => request.accepted = true

			backgroundColor:		jaspTheme.uiBackground

			Keys.onPressed: (event) =>
			{
				switch(event.key)
				{
				case Qt.Key_PageDown:	resultsView.runJavaScript("window.pageDown();");	event.accepted=true; break;
				case Qt.Key_PageUp:		resultsView.runJavaScript("window.pageUp();");		event.accepted=true; break;
				}
			}

			property var urlWhitelist : ['www.youtube.com', 'www.youtu.be'] //'*.vimeo.com', '*.vimeocdn.com', '*.akamaized.net', '*.bilibili.com', '*.hdslb.com', '*.qq.com', '*.smtcdns.com'];

			function isURLInWhitelist(hostname)
			{
				for (var i = 0; i < urlWhitelist.length; i++)
				{
					var pattern = urlWhitelist[i];
					if (pattern === hostname)
					{
						return true;
					}
					else if (pattern.indexOf('*') !== -1)
					{
						var regex = new RegExp(`^${pattern.replace(/\./g, '\\.').replace(/\*/g, '.*')}$`);
						if (regex.test(hostname))
						{
							return true;
						}
					}
				}
				return false;
			}

			onFullScreenRequested: function(request)
			{
				request.accept()

				if(request.toggleOn)
				{
					analysesModel.visible = false
					minimizeDataPanel()
				}
			}

			onNavigationRequested: (request)=>
			{
				var requestedURL = new URL(request.url);

				if(request.navigationType === WebEngineNavigationRequest.ReloadNavigation || request.url == resultsJsInterface.resultsPageUrl)
				{
					request.accept()
				}
				else if(request.navigationType === WebEngineNavigationRequest.LinkClickedNavigation)
				{
					Qt.openUrlExternally(request.url);
					request.reject();
				}
				else if(isURLInWhitelist(requestedURL.hostname))
				{
					request.accept();
					console.log("Navigation requested accepted:", requestedURL.hostname)
				}
				else
				{
					request.reject();
					console.log("Navigation requested rejected:", requestedURL.hostname)
				}
			}

			onLoadingChanged: (loadRequest)=>
			{
				resultsJsInterface.resultsLoaded = loadRequest.status === WebEngineView.LoadSucceededStatus;
				setTranslatedResultsString();
				if(resultsJsInterface.resultsLoaded)
					runJavaScript(`window.sendUrlWhitelist(${JSON.stringify(urlWhitelist)})`); //sent urlWhitelist to js side
			}

			//Show the tooltips of the results ourselves, because the one webengine falls back on waits a
			//full second before it appears, which is a long time to hover over a button in a plot toolbar
			//just to find out what it does. Accepting the request is what keeps that default away.
			onTooltipRequested: (request) =>
			{
				if(request.type === TooltipRequest.Show)
				{
					resultsToolTip.text = request.text;

					//Place it ourselves and keep it inside the results. Qt slides a popup that does not fit
					//back in on its own, and because a tooltip may be as wide as jaspTheme.tooltipMaxWidth
					//that slide throws it far away from the cursor when hovering near the right hand side.
					let tipWidth	= resultsToolTip.implicitWidth,
						tipHeight	= resultsToolTip.implicitHeight,
						margin		= 6,
						below		= request.y + 20; //next to the cursor instead of underneath it

					resultsToolTip.x = Math.max(margin, Math.min(request.x, resultsView.width - tipWidth - margin));

					//And above the cursor when there is no room for it below
					resultsToolTip.y = below + tipHeight + margin <= resultsView.height
									 ? below
									 : Math.max(margin, request.y - tipHeight - margin);

					resultsToolTip.visible = true;
				}
				else
					resultsToolTip.visible = false;

				request.accepted = true;
			}

			ToolTip
			{
				id:			resultsToolTip
				delay:		100
				timeout:	5000
			}



			Connections
			{
				target:		resultsJsInterface
				function onRunJavaScriptSignal(js)			{ resultsView.runJavaScript(js); }
				function onScrollAtAllChanged(scrollAtAll)	{ resultsView.runJavaScript("window.setScrollAtAll("+(scrollAtAll ? "true" : "false")+")"); }

				function onExportToPDF(pdfPath)
				{
					resultsView.printToPdf(pdfPath, preferencesModel.pdfPageSize, preferencesModel.pdfLandscape ? WebEngineView.Landscape : WebEngineView.Portrait);
				}

				function onPrepForExport()
				{
					//set light theme and unselect
					resultsView.runJavaScript("window.unselect(); window.setTheme(\"lightTheme\");", function() { resultsJsInterface.exportPrepFinished(); });
				}
			}
			onPdfPrintingFinished: (filePath, ok)=>
			{
				if(preferencesModel.currentThemeName !== "lightTheme")
					resultsJsInterface.setThemeCss(preferencesModel.currentThemeName);

				resultsJsInterface.pdfPrintingFinished(filePath, ok);
			}

			webChannel.registeredObjects:	[ resultsJsInterfaceInterface ]

			property string resultsString:	qsTr("Results")
			onResultsStringChanged:			setTranslatedResultsString();

			// Defined the elements that need to be translated in the html/js interface
			// where use i18n(...) to return  translations
			property var i18nObject:
			{
				"Bold":					qsTr("Bold"),					"Italic":			qsTr("Italic"),			"Underline":		qsTr("Underline"),			"Link":						qsTr("Link"),
				"Formula":				qsTr("Formula"),				"Font Color":		qsTr("Font Color"),		"Add Indent":		qsTr("Add Indent"),			"Embed web video" :			qsTr("Embed web video"),
				"Code Block":			qsTr("Code Block"),				"Header":			qsTr("Header"),			"Ordered List":		qsTr("Ordered List"),		"Unordered List":			qsTr("Unordered List"),
				"Background Color":		qsTr("Background Color"),		"Subscript":		qsTr("Subscript"),		"Superscript":		qsTr("Superscript"),		"Blockquote":				qsTr("Blockquote"),
				"Remove Indent":		qsTr("Remove Indent"),			"Font Size":		qsTr("Font Size"),		"Clear Formatting":	qsTr("Clear Formatting"),	"Click here to add text" :	qsTr("Click here to add text"),
				"Copied to clipboard":	qsTr("Copied to clipboard"),	"Introduction:":	qsTr("Introduction:"),	"Conclusion:" :		qsTr("Conclusion:"),		"Image" :					qsTr("Image"),

				"Unsupported video services":			qsTr("Unsupported video services"),			"Input LaTeX here:":				qsTr("Input LaTeX here:"),
				"Press `Cmd/Ctrl + Enter` to apply;":	qsTr("Press `Cmd/Ctrl + Enter` to apply;"),	"Click to apply formula":			qsTr("Click to apply formula"),
				"Click to edit this formula":			qsTr("Click to edit this formula"),			"Citations copied to clipboard":	qsTr("Citations copied to clipboard"),
				"LaTeX code copied to clipboard":		qsTr("LaTeX code copied to clipboard"),		"Remove this note":					qsTr("Remove this note"),

				"JASP only allows the following videoservices:":								qsTr("JASP only allows the following videoservices:"),
				"Contact the JASP team to request adding another videoservice to the list." :	qsTr("Contact the JASP team to request adding another videoservice to the list."),
				"Markdown \u2022 click away or Ctrl+Enter to save \u2022 Esc to cancel" 	:	qsTr("Markdown \u2022 click away or Ctrl+Enter to save \u2022 Esc to cancel"),

			}

			function setTranslatedResultsString()
			{
				if(resultsJsInterface.resultsLoaded)
				{
					runJavaScript("window.setAnalysesTitle(\"" + resultsString + "\");");

					// To parse the QML i18n object to js object
					// will also make the js i18n follow changes of JASP GUI language
					runJavaScript(`window.setI18nStrings(${JSON.stringify(i18nObject)})`)
				}
			}

			QtObject
			{
				id:				resultsJsInterfaceInterface
				WebChannel.id:	"jasp"

				property bool reportingVisible: preferencesModel.reportingMode

				onReportingVisibleChanged: mainWindow.reloadResults()

				// Yeah I know this "resultsJsInterfaceInterface" looks a bit stupid but this honestly seems like the best way to make the current resultsJsInterface functions available to javascript without rewriting (more of) the structure of Desktop right now.
				// It would be much better to have resultsJsInterface be passed directly though..
				// It also gives you an overview of the functions used in results html

				function jsLog(msg)									{ resultsJsInterface.jsLog(msg)									}
				function openFileTab()								{ resultsJsInterface.openFileTab()                              }
				function saveTextToFile(fileName, html)				{ resultsJsInterface.saveTextToFile(fileName, html)             }
				function analysisUnselected()						{ resultsJsInterface.analysisUnselected()                       }
				function analysisSelected(id)						{ resultsJsInterface.analysisSelected(id)                       }
				function analysisChangedDownstream(id, model)		{ resultsJsInterface.analysisChangedDownstream(id, model)       }
				function analysisTitleChangedInResults(id, title)	{ resultsJsInterface.analysisTitleChangedInResults(id, title)	}
				function analysisSaveImage(id, options)				{ resultsJsInterface.analysisSaveImage(id, options)				}
				function analysisEditImage(id, options)				{ resultsJsInterface.analysisEditImage(id, options)				}
				function removeAnalysisRequest(id)					{ resultsJsInterface.removeAnalysisRequest(id)					}
				function pushToClipboard(mime, raw, coded)			{ resultsJsInterface.pushToClipboard(mime, raw, coded)			}
				function pushImageToClipboard(raw, coded)			{ resultsJsInterface.pushImageToClipboard(raw, coded)			}
				function saveTempImage(index, path, base64)			{ resultsJsInterface.saveTempImage(index, path, base64)			}
				function getImageInBase64(index, path)				{ resultsJsInterface.getImageInBase64(index, path)				}
				function resultsDocumentChanged()					{ resultsJsInterface.resultsDocumentChanged()					}
				function displayMessageFromResults(msg)				{ resultsJsInterface.displayMessageFromResults(msg)				}
				function setAllUserDataFromJavascript(json)			{ resultsJsInterface.setAllUserDataFromJavascript(json)			}
				function setResultsMetaFromJavascript(json)			{ resultsJsInterface.setResultsMetaFromJavascript(json)			}
				function duplicateAnalysis(id)						{ resultsJsInterface.duplicateAnalysis(id)						}
				function showDependenciesInAnalysis(id, optName)	{ resultsJsInterface.showDependenciesInAnalysis(id, optName)	}
				function showRSyntaxInResults(show)					{ resultsJsInterface.showRSyntaxInResults(show)					}

				function showAnalysesMenu(options)
				{
					// FIXME: This is a mess
					// TODO:  1. remove redundant computations
					//        2. move everything to one place :P

					var optionsJSON  = JSON.parse(options);
					var functionCall = function (index)
					{
						var name		= customMenu.props['model'].getName(index);
						var jsfunction	= customMenu.props['model'].getJSFunction(index);

						customMenu.hideMenus()

						if (name === 'hasExportResults')
						{
							if (optionsJSON['_analysisId'] !== undefined)
								resultsJsInterface.exportAnalysisHTML(optionsJSON['_analysisId']);
							else
								fileMenuModel.exportResultsInteractive();
							return;
						}
						if (name === 'hasRefreshAllAnalyses')			{ resultsJsInterface.refreshAllAnalyses();		return;	}
						if (name === 'hasRemoveAllAnalyses')			{ resultsJsInterface.removeAllAnalyses();		return; }
						if (name === 'hasCopy' || name === 'hasCite')	  resultsJsInterface.purgeClipboard();

						resultsJsInterface.runJavaScript(jsfunction);

						if (name === 'hasEditTitle' || name === 'hasNotes')
							resultsJsInterface.packageModified();

					}

					var selectedOptions = []
					for (var key in optionsJSON)
						if (optionsJSON.hasOwnProperty(key) && optionsJSON[key] === true)
							selectedOptions.push(key)

					resultMenuModel.setOptions(options, selectedOptions);

					var props = {
						"model"			: resultMenuModel,
						"functionCall"	: functionCall
					};

					customMenu.toggle(resultsView, props, (optionsJSON['rXright'] + 10 ) * preferencesModel.uiScale, optionsJSON['rY'] * preferencesModel.uiScale)

					customMenu.scrollOri		= resultsView.scrollPosition;
					customMenu.menuScroll.x		= Qt.binding(function() { return -1 * (resultsView.scrollPosition.x - customMenu.scrollOri.x) / resultsView.zoomFactor; });
					customMenu.menuScroll.y		= Qt.binding(function() { return -1 * (resultsView.scrollPosition.y - customMenu.scrollOri.y) / resultsView.zoomFactor; });
					customMenu.menuMinIsMin		= true
				}
			}
		}
	}
}
