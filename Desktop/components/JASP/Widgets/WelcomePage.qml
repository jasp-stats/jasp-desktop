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
import QtQuick.Controls
import QtQuick.Layouts
import JASP.Widgets

FocusScope
{
	id:		welcomeRoot

	Accessible.role:	Accessible.Client
	Accessible.name:	qsTr("Welcome Page")

	property real scaler: Math.max(0.85, Math.min(2, 0.85 * Math.min(welcomeRoot.width / info.baseWidth, welcomeRoot.height / info.baseHeight)))

	Rectangle
	{
		id:					centerPiece
		color:				jaspTheme.white
		height:				400 * welcomeRoot.scaler
		anchors
		{
			verticalCenter:	parent.verticalCenter
			left:			parent.left
			right:			parent.right
		}

		Item
		{
			id:					info
			z:					1
			anchors.centerIn:	parent
			height:				baseHeight * welcomeRoot.scaler
			width:				baseWidth  * welcomeRoot.scaler

			property int baseWidth:		700
			property int baseHeight:	500

			
		
			Text
			{
				id:				welcomeToJASP
				text:			! PRO? qsTr("Welcome to JASP").replace(/, /g, ",&nbsp;") : qsTr("Welcome to JASP Enterprise").replace(/, /g, ",&nbsp;")
				color:			jaspTheme.white
				font.family:	jaspTheme.font.family
				font.pixelSize: 30 * welcomeRoot.scaler
				font.weight:	Font.Bold
				renderType:		Text.QtRendering
				textFormat:		Text.StyledText

				anchors
				{
					horizontalCenter:	parent.horizontalCenter
				}
			}
			
			//Text
			//{
			//	id:				scg
			//	text:			company name
			//	color:			jaspTheme.white
			//	font.family:	jaspTheme.font.family
			//	font.pixelSize: 20 * welcomeRoot.scaler
			//	font.weight:	Font.Medium
			//	renderType:		Text.QtRendering
			//	textFormat:		Text.StyledText

			//	anchors
			//	{
			//		horizontalCenter:	parent.horizontalCenter
			//		top:				welcomeToJASP.bottom
			//		topMargin:			height * 2
			//	}
			//}



			Rectangle
			{
				id:			jaspRuler
				color:		jaspTheme.white
				opacity:	0.5
				height:		4 * welcomeRoot.scaler
				anchors
				{
					top:		welcomeToJASP.bottom
					left:		parent.left
					right:		parent.right
					topMargin:	jaspTheme.generalAnchorMargin
				}
			}

			Text
			{
				id:				freshAndFunky
				text:			(!PRO ? qsTr("A Fresh Way to Do Statistics: Free, Friendly, and Flexible") : qsTr("Open-Source Support for Enterprise Success")).replace(/, /g, ",&nbsp;")
				color:			jaspTheme.white
				font.family:	jaspTheme.font.family
				font.pixelSize: 16 * welcomeRoot.scaler
				font.weight:	Font.Normal
				renderType:		Text.QtRendering
				textFormat:		Text.StyledText

				anchors
				{
					top:				jaspRuler.bottom
					topMargin:			jaspRuler.anchors.topMargin
					horizontalCenter:	parent.horizontalCenter
				}
			}

			Component
			{
				id:					orangeDot

				Image
				{
					Layout.topMargin: 6 * welcomeRoot.scaler
					Layout.alignment:	Qt.AlignLeft | Qt.AlignTop
					source:		jaspTheme.iconPath + "ul-orange-dot.png"
					height:		8 * welcomeRoot.scaler
					width:		8 * welcomeRoot.scaler
					mipmap:		true
				}
			}

			Component
			{
				id:					blueKeyword

				Text
				{
					Layout.alignment:	Qt.AlignLeft | Qt.AlignTop
					text:				modelData
					font.family:		jaspTheme.font.family
					font.pixelSize:		freshAndFunky.font.pixelSize
					//font.weight:		Font.Bold
					verticalAlignment:	Text.AlignVCenter
					renderType:			Text.QtRendering
					textFormat:			Text.StyledText
					color:				"#23a1df"
				}
			}

			Component
			{
				id:						explanationElement

				Text
				{
					id:						explanationText
					Layout.leftMargin:		10
					Layout.alignment:		Qt.AlignLeft | Qt.AlignTop
					text:					modelData
					font.family:			jaspTheme.font.family
					font.pixelSize:			freshAndFunky.font.pixelSize
					Layout.preferredWidth:	560 * welcomeRoot.scaler
					//font.weight:			Font.Thin
					opacity:				0.7
					verticalAlignment:		Text.AlignVCenter
					color:					jaspTheme.black
					linkColor:				jaspTheme.jaspBlue
					wrapMode:				Text.WordWrap
					renderType:				Text.QtRendering
					textFormat:				Text.StyledText
					onLinkActivated:		mainWindow.showCommunity()

					Accessible.role:			Accessible.Link
					Accessible.name:			text
					Accessible.onPressAction:	mainWindow.showCommunity()

					MouseArea
					{
						anchors.fill:		parent
						acceptedButtons:	Qt.NoButton
						cursorShape:		explanationText.hoveredLink !== "" ? Qt.PointingHandCursor : Qt.ArrowCursor
					}
				}
			}

			GridLayout
			{
				id:							bulletPoints
				width:						parent.widthOverflowers
				columns:					3
				rows:						3
				flow:						GridLayout.TopToBottom
				rowSpacing:					8 //* preferencesModel.uiScale
				columnSpacing:				10
				anchors.horizontalCenter:	parent.horizontalCenter
				y:							(parent.height / 2) - (height / 2) - (20 * welcomeRoot.scaler)

				Repeater
				{
					model:		3
					delegate:	orangeDot
				}
				Repeater
				{
					model:		!PRO ? [qsTr("Free:"), qsTr("Friendly:"), qsTr("Flexible:")] : [ "Open:", "Secure:", "Effective:" ]
					delegate:	blueKeyword

				}
				Repeater
				{
					model:		!PRO ?
								[
									qsTr("JASP is an open-source project with structural support from the <a href=\"dummyLink\">University of Amsterdam &amp; others</a>.").replace(/, /g, ",&nbsp;"),
									qsTr("JASP has an intuitive interface that was designed with the user in mind.").replace(/, /g, ",&nbsp;"),
									qsTr("JASP offers standard analysis procedures in both their classical and Bayesian manifestations.").replace(/, /g, ",&nbsp;")
								]
								:
								[ 
										"Our source code will always be open and available", 
										"Sandboxing keeps supply-chain attacks contained",
										"Used world-wide for quality control and statistics" 
								];
					delegate:	explanationElement
				}

			}

			// Company logo (enterprise branding) in the spot the "Get started"
			// link used to occupy — that link is not needed on enterprise builds,
			// the logo takes its place below the bullet points.
			// `companyLogoPath` is resolved by MainWindow::companyLogoUrl(); empty
			// or missing file hides it.
			Image
			{
				id:					companyLogo
				visible:			mainWindow.companyLogoUrl !== ""
				source:				mainWindow.companyLogoUrl
				fillMode:			Image.PreserveAspectFit
				horizontalAlignment:	Image.AlignHCenter
				verticalAlignment:	Image.AlignVCenter
				height:				mainWindow.companyLogoHeight * welcomeRoot.scaler
				width:				Math.min(implicitHeight > 0 ? implicitWidth * height / implicitHeight : 0, 480 * welcomeRoot.scaler)
				sourceSize.height:	2 * mainWindow.companyLogoHeight * welcomeRoot.scaler	// 2x for crispness

				anchors
				{
					horizontalCenter:	parent.horizontalCenter
					top:				bulletPoints.bottom
					topMargin:		35 * welcomeRoot.scaler
				}
			}
			
			Rectangle
			{
				id:					downloadNewJASPButton
				color:				jaspTheme.blue
				radius:				height / 2
				height:				downloadNewJASP.height * 1.5
				width:				downloadNewJASP.width  * 1.2
				visible:			mainWindow.downloadNewJASPUrl !== "" && !PRO
				z: 					1
				activeFocusOnTab:	visible

				Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(mainWindow.downloadNewJASPUrl)
				Keys.onEnterPressed:		Qt.openUrlExternally(mainWindow.downloadNewJASPUrl)
				Keys.onSpacePressed:		Qt.openUrlExternally(mainWindow.downloadNewJASPUrl)

				Accessible.role:			Accessible.Button
				Accessible.name:			downloadNewJASP.text
				Accessible.onPressAction:	Qt.openUrlExternally(mainWindow.downloadNewJASPUrl)

				anchors
				{
					horizontalCenter:		parent.horizontalCenter
					//The old "openADataFile" item these anchors referenced was deleted (17e9d6397);
					//chain below the company logo when it is shown, else sit under the bullets.
					top:					companyLogo.visible ? companyLogo.bottom : bulletPoints.bottom
					topMargin:				(companyLogo.visible ? 12 : 35) * welcomeRoot.scaler
				}

				Text
				{
					id:						downloadNewJASP
					anchors.centerIn:		parent
					text:					qsTr("Click to get latest version").replace(/, /g, ",&nbsp;")
					font.family:			jaspTheme.font.family
					font.pixelSize:			14 * welcomeRoot.scaler + (downloadMouseArea.containsMouse ? 4 * welcomeRoot.scaler : 0)
					font.weight:			Font.Bold
					color:					jaspTheme.white
					horizontalAlignment:	Text.AlignHCenter
					verticalAlignment:		Text.AlignVCenter
					renderType:				Text.QtRendering
					textFormat:				Text.StyledText
				}

				MouseArea
				{
					id:						downloadMouseArea
					hoverEnabled:			true
					onClicked:				Qt.openUrlExternally(mainWindow.downloadNewJASPUrl);
					anchors.fill:			parent
					cursorShape:			Qt.PointingHandCursor
					focus:					true
				}
			}

			property int widthOverflowers:	!PRO ? width * 0.9 : width * 0.7

			Supporters
			{
				width:					parent.widthOverflowers
				// a configured company logo takes this spot instead
				visible:				!PRO && mainWindow.companyLogoUrl === ""

				anchors
				{
					bottom:				parent.bottom
					bottomMargin:		-20
					horizontalCenter:	parent.horizontalCenter
				}
			}
			
		}


		Image
		{
			id:						blueWave
			fillMode:				Image.TileHorizontally
			horizontalAlignment:	Image.AlignHCenter
			height:					sourceSize.height //200  * welcomeRoot.scaler
			sourceSize.width:		1400 * welcomeRoot.scaler
			sourceSize.height:		86 * welcomeRoot.scaler
			source:					jaspTheme.iconPath + (!PRO ? "jasp-wave-down-blue-120.svg" : "jasp-wave-down-pro-120.svg")
			cache:					false
			anchors
			{
				top:				parent.top
				left:				parent.left
				right:				parent.right
			}
		}

		Image
		{
			id:						greenWave
			fillMode:				blueWave.fillMode
			horizontalAlignment:	Image.AlignHCenter
			height:					blueWave.height
			sourceSize.width:		blueWave.sourceSize.width
			sourceSize.height:		blueWave.sourceSize.height
			source:					jaspTheme.iconPath + (!PRO ? "jasp-wave-up-green-120.svg" : "jasp-wave-up-pro-120.svg")
			cache:					false
			anchors
			{
				left:				parent.left
				right:				parent.right
				bottom:				parent.bottom
			}
		}
	}

	Rectangle
	{
		id:			blueBackgroundTop
		property color jaspProBackGroundTop:  "#007f8f"
		
		z:			-1
		color:		!PRO ? jaspTheme.jaspBlue : jaspProBackGroundTop
		anchors
		{
			top:	parent.top
			left:	parent.left
			right:	parent.right
			bottom:	parent.verticalCenter
		}
		
		Image
		{
			id:				jaspLogo
			source:			jaspTheme.iconPath + (!PRO ? "jasp-logo.svg" : "jasp-logo-pro.svg")
			width:			(190 / 40) * height
			height:			info.height / 14
			mipmap:			true
			activeFocusOnTab:			logoMouse.visible
			sourceSize
			{
				width:		jaspLogo.width  * 2
				height:		jaspLogo.height * 2
			}
			scale:			logoMouse.containsMouse ? 1.05 : 1

			Keys.onReturnPressed:		if (logoMouse.visible) Qt.openUrlExternally(jaspStatsMouseArea.websiteUrl)
			Keys.onEnterPressed:		if (logoMouse.visible) Qt.openUrlExternally(jaspStatsMouseArea.websiteUrl)
			Keys.onSpacePressed:		if (logoMouse.visible) Qt.openUrlExternally(jaspStatsMouseArea.websiteUrl)

			Accessible.role:			Accessible.Button
			Accessible.name:			qsTr("Visit the JASP website")
			Accessible.onPressAction:	if (logoMouse.visible) Qt.openUrlExternally(jaspStatsMouseArea.websiteUrl)

			anchors
			{
				top:		parent.top
				left:		parent.left
				margins:	jaspUrl.anchors.margins
			}
			
			MouseArea
			{
				id:						logoMouse
				hoverEnabled:			true
				// Only clickable in community builds when external links are enabled;
				// PRO/enterprise builds keep the logo non-clickable.
				visible:				!PRO && mainWindow.externalLinksEnabled
				onClicked:				Qt.openUrlExternally(jaspStatsMouseArea.websiteUrl);
				anchors.fill:			parent
				cursorShape:			Qt.PointingHandCursor
			}
		}
		
		Text
		{
			id:				version
			text:			mainWindow.versionString()
			color:			jaspTheme.white
			font.family:	jaspTheme.font.family
			font.pixelSize: 14 * welcomeRoot.scaler
			font.weight:	Font.Normal
			font.underline: versionMouseArea.containsMouse || activeFocus
			renderType:		Text.QtRendering
			activeFocusOnTab:			versionMouseArea.visible

			Keys.onReturnPressed:		if (versionMouseArea.visible) Qt.openUrlExternally(aboutModel.commitUrl)
			Keys.onEnterPressed:		if (versionMouseArea.visible) Qt.openUrlExternally(aboutModel.commitUrl)
			Keys.onSpacePressed:		if (versionMouseArea.visible) Qt.openUrlExternally(aboutModel.commitUrl)

			Accessible.role:			Accessible.Link
			Accessible.name:			text
			Accessible.onPressAction:	if (versionMouseArea.visible) Qt.openUrlExternally(aboutModel.commitUrl)

			anchors
			{
				top:		parent.top
				right:		parent.right
				margins:	jaspUrl.anchors.margins
			}
			
			MouseArea
			{
				id:						versionMouseArea
				hoverEnabled:			true
				// Only clickable in community builds when external links are enabled;
				// PRO/enterprise builds show static version text, not a commit link.
				visible:				!PRO && mainWindow.externalLinksEnabled
				onClicked:				Qt.openUrlExternally(aboutModel.commitUrl);
				anchors.fill:			parent
				cursorShape:			Qt.PointingHandCursor
			}
		}
	}

	Rectangle
	{
		id:			greenBackgroundTop
		z:			-1
		property color jaspProBackGroundBottom: "#FF007F8F"
		color:		!PRO ? jaspTheme.jaspGreen : jaspProBackGroundBottom
		anchors
		{
			top:	parent.verticalCenter
			left:	parent.left
			right:	parent.right
			bottom:	parent.bottom
		}
		
		Text
		{
			id:						jaspUrlBug
			visible:				(mainWindow.externalLinksEnabled || PRO) && mainWindow.contactUrlBugs !== ""
			text:					qsTr("Report bugs")
			color:					jaspTheme.white
			font.family:			jaspTheme.font.family
			font.pixelSize:			14 * welcomeRoot.scaler
			font.weight:			Font.Normal
			font.underline:			bugsMouseArea.containsMouse || activeFocus
			renderType:				Text.QtRendering
			textFormat:				Text.StyledText
			horizontalAlignment:	Text.AlignRight
			activeFocusOnTab:		visible

			Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(mainWindow.contactUrlBugs)
			Keys.onEnterPressed:		Qt.openUrlExternally(mainWindow.contactUrlBugs)
			Keys.onSpacePressed:		Qt.openUrlExternally(mainWindow.contactUrlBugs)

			Accessible.role:			Accessible.Link
			Accessible.name:			text
			Accessible.onPressAction:	Qt.openUrlExternally(mainWindow.contactUrlBugs)

			anchors
			{
				left:				parent.left
				// collapse onto the bottom edge when the link below is hidden
				// (an invisible item still occupies its anchored geometry)
				bottom:				jaspUrlFeatures.visible ? jaspUrlFeatures.top : parent.bottom
				leftMargin:			10 * welcomeRoot.scaler
				bottomMargin:	(jaspUrlFeatures.visible ? 4 : 10) * welcomeRoot.scaler
			}
			
			JASPMouseAreaToolTipped
			{
				id:						bugsMouseArea
				hoverEnabled:			true
				onClicked:				Qt.openUrlExternally(mainWindow.contactUrlBugs);
				anchors.fill:			parent
				cursorShape:			Qt.PointingHandCursor
				toolTipText:			mainWindow.contactUrlBugs
			}
		}
		
		
		Text
		{
			id:						jaspUrlFeatures
			text:					qsTr("Request features")
			visible:				(mainWindow.externalLinksEnabled || PRO) && mainWindow.contactUrlFeatures !== ""
			color:					jaspTheme.white
			font.family:			jaspTheme.font.family
			font.pixelSize:			jaspUrlBug.font.pixelSize
			font.weight:			Font.Normal
			font.underline:			featureMouseArea.containsMouse || activeFocus
			renderType:				Text.QtRendering
			textFormat:				Text.StyledText
			horizontalAlignment:	Text.AlignRight
			activeFocusOnTab:		visible

			Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(mainWindow.contactUrlFeatures)
			Keys.onEnterPressed:		Qt.openUrlExternally(mainWindow.contactUrlFeatures)
			Keys.onSpacePressed:		Qt.openUrlExternally(mainWindow.contactUrlFeatures)

			Accessible.role:			Accessible.Link
			Accessible.name:			text
			Accessible.onPressAction:	Qt.openUrlExternally(mainWindow.contactUrlFeatures)

			anchors
			{
				left:				parent.left
				bottom:				parent.bottom
				margins:			10 * welcomeRoot.scaler
			}
			
			JASPMouseAreaToolTipped
			{
				id:						featureMouseArea
				hoverEnabled:			true
				onClicked:				Qt.openUrlExternally(mainWindow.contactUrlFeatures);
				anchors.fill:			parent
				cursorShape:			Qt.PointingHandCursor
				toolTipText:			mainWindow.contactUrlFeatures
			}
		}
		
		Text
		{
			id:						jaspUrlQuestions
			text:					qsTr("Ask a question")
			visible:				(mainWindow.externalLinksEnabled || PRO) && mainWindow.questionsUrl !== ""
			color:					jaspTheme.white
			font.family:			jaspTheme.font.family
			font.pixelSize:			jaspUrlBug.font.pixelSize
			font.weight:			Font.Normal
			font.underline:			jaspQuestionsMouseArea.containsMouse || activeFocus
			renderType:				Text.QtRendering
			textFormat:				Text.StyledText
			horizontalAlignment:	Text.AlignRight
			activeFocusOnTab:		visible

			Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(mainWindow.questionsUrl)
			Keys.onEnterPressed:		Qt.openUrlExternally(mainWindow.questionsUrl)
			Keys.onSpacePressed:		Qt.openUrlExternally(mainWindow.questionsUrl)

			Accessible.role:			Accessible.Link
			Accessible.name:			text
			Accessible.onPressAction:	Qt.openUrlExternally(mainWindow.questionsUrl)

			anchors
			{
				right:				parent.right
				// collapse past hidden rows — an invisible item still occupies its
				// anchored geometry — and stack on the topmost visible one
				bottom:				jaspUrl.visible ? jaspUrl.top
								: jaspUrlHowToUse.visible ? jaspUrlHowToUse.top
								: jaspUrlBv.visible ? jaspUrlBv.top
								: parent.bottom
				rightMargin:			10 * welcomeRoot.scaler
				bottomMargin:		(jaspUrl.visible || jaspUrlHowToUse.visible || jaspUrlBv.visible ? 4 : 10) * welcomeRoot.scaler
			}
			
			JASPMouseAreaToolTipped
			{
				id:						jaspQuestionsMouseArea
				hoverEnabled:			true
				onClicked:				Qt.openUrlExternally(mainWindow.questionsUrl);
				anchors.fill:			parent
				cursorShape:			Qt.PointingHandCursor
				toolTipText:			mainWindow.questionsUrl
			}
		}
		
		Text
		{
			id:						jaspUrl
			text:					qsTr("Visit the website")
			visible:				mainWindow.externalLinksEnabled
			color:					jaspTheme.white
			font.family:			jaspTheme.font.family
			font.pixelSize:			jaspUrlBug.font.pixelSize
			font.weight:			Font.Normal
			font.underline:			jaspStatsMouseArea.containsMouse || activeFocus
			renderType:				Text.QtRendering
			textFormat:				Text.StyledText
			horizontalAlignment:	Text.AlignRight
			activeFocusOnTab:		visible

			Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(jaspStatsMouseArea.websiteUrl)
			Keys.onEnterPressed:		Qt.openUrlExternally(jaspStatsMouseArea.websiteUrl)
			Keys.onSpacePressed:		Qt.openUrlExternally(jaspStatsMouseArea.websiteUrl)

			Accessible.role:			Accessible.Link
			Accessible.name:			text
			Accessible.onPressAction:	Qt.openUrlExternally(jaspStatsMouseArea.websiteUrl)

			anchors
			{
				right:				parent.right
				// stack on the topmost visible footer row below us (How to Use
				// and/or Enterprise Support); only pin to the page bottom when
				// neither is visible
				bottom:				jaspUrlHowToUse.visible ? jaspUrlHowToUse.top
								: (jaspUrlBv.visible ? jaspUrlBv.top : parent.bottom)
				margins:			10 * welcomeRoot.scaler
				bottomMargin:		(jaspUrlHowToUse.visible || jaspUrlBv.visible ? 4 : 10) * welcomeRoot.scaler
			}
			
			JASPMouseAreaToolTipped
			{
				id:							jaspStatsMouseArea
				hoverEnabled:				true
				property url websiteUrl:	!PRO ? "https://www.jasp-stats.org" : "https://www.jasp-services.com/"
				onClicked:					Qt.openUrlExternally(websiteUrl);
				anchors.fill:				parent
				cursorShape:				Qt.PointingHandCursor
				toolTipText:				websiteUrl
			}
		}
		
		Text
		{
			id:						jaspUrlBv
			text:					qsTr("Enterprise Support")
			color:					jaspTheme.white
			font.family:			jaspTheme.font.family
			font.pixelSize:			jaspUrlBug.font.pixelSize
			font.weight:			Font.Normal
			font.underline:			jaspStatsMouseArea2.containsMouse || activeFocus
			renderType:				Text.QtRendering
			textFormat:				Text.StyledText
			horizontalAlignment:	Text.AlignRight
			visible:				mainWindow.externalLinksEnabled && mainWindow.enterpriseSupportUrl !== ""
			activeFocusOnTab:		visible

			Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(jaspStatsMouseArea2.websiteUrl)
			Keys.onEnterPressed:		Qt.openUrlExternally(jaspStatsMouseArea2.websiteUrl)
			Keys.onSpacePressed:		Qt.openUrlExternally(jaspStatsMouseArea2.websiteUrl)

			Accessible.role:			Accessible.Link
			Accessible.name:			text
			Accessible.onPressAction:	Qt.openUrlExternally(jaspStatsMouseArea2.websiteUrl)

			anchors
			{
				right:				parent.right
				bottom:				parent.bottom
				margins:			10 * welcomeRoot.scaler
			}
			
			JASPMouseAreaToolTipped
			{
				id:						jaspStatsMouseArea2
				hoverEnabled:			true
				property url websiteUrl:	mainWindow.enterpriseSupportUrl
				onClicked:				Qt.openUrlExternally(websiteUrl);
				anchors.fill:			parent
				cursorShape:			Qt.PointingHandCursor
				toolTipText:			websiteUrl
				visible:			mainWindow.externalLinksEnabled && mainWindow.enterpriseSupportUrl !== ""
			}
		}
		
		Text
		{
			id:						jaspUrlHowToUse
			text:					qsTr("How to Use")
			color:					jaspTheme.white
			font.family:			jaspTheme.font.family
			font.pixelSize:			14 * welcomeRoot.scaler
			font.weight:			Font.Normal
			font.underline:			jaspHowToUseMouseArea.containsMouse || activeFocus
			renderType:				Text.QtRendering
			textFormat:				Text.StyledText
			horizontalAlignment:	Text.AlignRight
			visible:				mainWindow.howToUseUrl !== ""
			activeFocusOnTab:		visible

			Keys.onReturnPressed:		(event)=>	Qt.openUrlExternally(jaspHowToUseMouseArea.websiteUrl)
			Keys.onEnterPressed:		Qt.openUrlExternally(jaspHowToUseMouseArea.websiteUrl)
			Keys.onSpacePressed:		Qt.openUrlExternally(jaspHowToUseMouseArea.websiteUrl)

			Accessible.role:			Accessible.Link
			Accessible.name:			text
			Accessible.onPressAction:	Qt.openUrlExternally(jaspHowToUseMouseArea.websiteUrl)

			anchors
			{
				right:				parent.right
				bottom:				jaspUrlBv.visible ? jaspUrlBv.top : parent.bottom
				margins:			10 * welcomeRoot.scaler
				bottomMargin:		(jaspUrlBv.visible ? 4 : 10) * welcomeRoot.scaler
			}
			
			JASPMouseAreaToolTipped
			{
				id:						jaspHowToUseMouseArea
				hoverEnabled:			true
				property url websiteUrl:	mainWindow.howToUseUrl
				onClicked:				Qt.openUrlExternally(websiteUrl);
				anchors.fill:			parent
				cursorShape:			Qt.PointingHandCursor
				toolTipText:			websiteUrl
				visible:			mainWindow.howToUseUrl !== ""
			}
		}
		

	}

	AnimatedImage
	{
		id:					easterEgg

		property var date:	new Date();

		visible:			!PRO && date.getMonth() === 11 && date.getDay() > 21 //11 is december and winter starts on the 21st
		playing:			visible
		source:				visible ? "qrc:/html/img/snow.gif" : ""
		fillMode:			Image.TileHorizontally
		z:					8
		anchors
		{
			left:			parent.left
			right:			parent.right
			bottom:			parent.bottom
		}
	}
}
