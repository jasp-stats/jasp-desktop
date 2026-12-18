import QtQuick
import JASP
import JASP.Controls


FocusScope
{
	id:				analysisFormsFocusScope

	Accessible.role:	Accessible.Pane
	Accessible.name:	qsTr("Analysis Forms")

	implicitWidth:	analysesModel.visible ? jaspTheme.formWidth + 1 + (2 * formsBackground.border.width) + verticalScrollbar.visibleBreadth : 0

	Behavior on width { enabled: preferencesModel.animationsOn; PropertyAnimation { duration: jaspTheme.fileMenuSlideDuration; easing.type: Easing.OutCubic  } }


	Rectangle
	{
		id:				formsBackground
	//	z:				0
		color:			jaspTheme.uiBackground
		anchors.fill:	parent

		property real singleButtonHeight: jaspTheme.formExpanderHeaderHeight + 2 * jaspTheme.formMargin + analysesColumn.spacing

		Item
		{
			id:				scrollAnalyses
			visible:		analysisFormsFocusScope.width > 0
			z:				2
			clip:			true

			anchors
			{
				top:		parent.top
				left:		parent.left
				right:		parent.right
				bottom:		parent.bottom
			}

			JASPScrollBar
			{
				id:				verticalScrollbar
				vertical:		true
				flickable:		analysesFlickable
				manualAnchor:	true
				bigBar:			true
				anchors
				{
					top:		parent.top
					right:		parent.right
					bottom:		parent.bottom
				}
			}

			Flickable
			{
				id:				analysesFlickable
				contentWidth:	analysesColumn.width
				contentHeight:	analysesColumn.height
				boundsBehavior: Flickable.StopAtBounds

				anchors
				{
					//fill:			parent
					//rightMargin:	verticalScrollbar.width
					top:			parent.top
					left:			parent.left
					right:			verticalScrollbar.left
					bottom:			parent.bottom
				}

				Behavior on contentY
				{
					id:			contentYBehaviour
					enabled:	!(analysesFlickable.flicking || analysesFlickable.moving) && preferencesModel.animationsOn;
					PropertyAnimation { duration: 200; easing.type: Easing.OutQuad;   }
				}


				function scrollToElement(targetItem, margin = 0)
				{
					verticalScrollbar.scrollToElement(targetItem, margin, contentYBehaviour)
				}

				Column
				{
					id:				analysesColumn
					width:			analysesFlickable.width
					spacing:		0

					ALTNavigation.enabled:				true
					ALTNavigation.scopeOnly:			true
					ALTNavigation.strategy:				AssignmentStrategy.INDEXED
					ALTNavigation.requestedPostfix:		"A"

					move: Transition
					{
						// This animation may interfere during the Analysis expanding animation.
						// So ensure that it is enabled only when an analysis is dragging
						enabled:	analysesModel.moving && preferencesModel.animationsOn
						NumberAnimation { properties: "y"; easing.type: Easing.OutQuad }
					}

					Repeater
					{
						id:			formRepeater
						model:		analysesModel

						delegate: AnalysisFormExpander
						{
							myIndex:				index
							myAnalysis:				model.analysis
							myAnalysisId:			model.analysisID
							backgroundFlickable:	analysesFlickable

							ALTNavigation.enabled:		true
							ALTNavigation.index:		index
							ALTNavigation.onTagMatch:	{ expand(); }
						}
					}
				}
			}
			
			ScrollMoreIndicator 
			{
				id: 		scrollingGuideBottom
				
				anchors
				{
					left: 	parent.left
					right: 	verticalScrollbar.left
					bottom: parent.bottom
				}
				
				extraSpace: analysesFlickable.contentHeight - (analysesFlickable.contentY + analysesFlickable.height)
			}

			ScrollMoreIndicator 
			{
				id: 		scrollingGuideTop
				anchors
				{
					left: 	parent.left
					right: 	verticalScrollbar.left
					top:	parent.top
				}
				
				upsideDown:	true
				extraSpace: analysesFlickable.contentY
			}

			MouseArea
			{
				id:					catchMouseEvents
				z:					-10
				onWheel:			(wheel)=>{ wheel.accepted = true; }
				onPositionChanged:	(mouse)=>{ mouse.accepted = true; }
				anchors
				{
					fill:			parent
					leftMargin:		-1
					rightMargin:	-1
				}
				hoverEnabled:		true
			}
		}
	}
}
