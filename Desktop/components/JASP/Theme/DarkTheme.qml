import QtQuick

Theme
{
	themeName:							"darkTheme"
	isDark:								true

	//Color definitions:
	white:								"#141414"
	whiteBroken:						"#050505"
	black:								"#EEE"

	grayDarker:							"#747677"
	gray:								"#5c5c5c"
	grayLighter:						"#404040"
	grayMuchLighter:					"#212121"
	grayVeryMuchLighter:				"#1A1A1A"

	blueDarker:							"#ACC1DB"
	blue:								jaspBlue//"#4784B2"
	blueLighter:						"#015BA9"
	blueMuchLighter:					"#0069D9"

	red:								"#CD0A0A"
	redDarker:							"#FC625D"

	green:								"#36CE4C"
	yellowLight:						"#553"
	findMatchColor:						"#806000"

	rose:								"#AF707B"
	roseLight:							"#AE919C"

	cyan:								"#196EA9"

	shadow:								"#BB000000"

	jaspBlue:							"#0481c3"
	jaspGreen:							"#7ca61e"

	controlErrorBackgroundColor:		"#800"
	controlErrorTextColor:				redDarker
	controlWarningBackgroundColor:		"#620"
	controlWarningTextColor:			"#FFD45C" //amber on dark brown (same family as the light theme's findMatchColor): ~8.7:1, the old "#B80" was ~3.7:1

	textDisabled:						gray
	buttonColorDisabled:				grayLighter
	buttonBorderColorHovered:			black
}
