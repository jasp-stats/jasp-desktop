import QtQuick
import JASP.Module

// The Data Library of JASP: the examples of the modules are described in the DataLibrary.qml of each module.
// The files of the books are in the modules: a DataFile with a module gets its name and description from that module.
DataLibrary
{
	DataFolder
	{
		name: qsTr("Books")

		DataFolder
		{
			name:			"Field - Discovering Statistics"
			description:	qsTr("This folder contains the data sets from Field, A. P. (2017). <i>Discovering Statistics Using IBM SPSS Statistics</i> (5th ed.). London: Sage. These data sets were constructed by Andy Field who therefore owns the copyright. Andy Field generously agreed that we can include these data sets in the JASP data library. These data sets are also publicly available on the website that accompanies Andy Field's book: https://edge.sagepub.com/field5e. Without Andy Field's explicit consent, these data sets may not be distributed for commercial purposes, these data sets may not be edited, and these data sets may not be presented without acknowledging their source (i.e., the terms of  a CC BY-NC-ND license <br><br>")

			DataFile { module: "jaspRegression"; path: "Album Sales.jasp" }
			DataFile { module: "jaspAnova"; path: "Alcohol Attitudes.jasp" }
			DataFile { module: "jaspAnova"; path: "Beer Goggles.jasp" }
			DataFile { module: "jaspAnova"; path: "Bush Tucker Food.jasp" }
			DataFile { module: "jaspFrequencies"; path: "Dancing Cats.jasp" }
			DataFile { module: "jaspFrequencies"; path: "Dancing Cats and Dogs.jasp" }
			DataFile { module: "jaspRegression"; path: "Exam Anxiety.jasp" }
			DataFile { module: "jaspReliability"; path: "Fear of Statistics.jasp" }
			DataFile { module: "jaspTTests"; path: "Invisibility Cloak.jasp" }
			DataFile { module: "jaspAnova"; path: "Looks or Personality.jasp" }
			DataFile { module: "jaspRegression"; path: "The Biggest Liar.jasp" }
			DataFile { module: "jaspAnova"; path: "Viagra.jasp" }
		}

		DataFolder
		{
			name:			"Moore, McCabe, & Craig - Introduction to the Practice of Statistics"
			description:	qsTr("This folder contains the data sets from Moore, D. S., McCabe, G. P., & Craig, B. A. (2012). <i>Introduction to the Practice of Statistics</i> (7th ed.). New York: W. H. Freeman and Company. Moore, McCabe, and Craig generously agreed that we can include the data sets in the JASP data library. These data sets are also publicly available on the website that accompanies their book: whfreeman.com/ips7e. Without the authors' explicit consent, these data sets may not be distributed for commercial purposes, these data sets may not be edited, and these data sets may not be presented without acknowledging their source (i.e., the terms of a CC BY-NC-ND license <br><br>")

			DataFile { module: "jaspRegression"; path: "College Success.jasp" }
			DataFile { module: "jaspTTests"; path: "Directed Reading Activities.jasp" }
			DataFile { module: "jaspAnova"; path: "Facebook Friends.jasp" }
			DataFile { module: "jaspRegression"; path: "Fidgeting and Fat Gain.jasp" }
			DataFile { module: "jaspFrequencies"; path: "Health Habits.jasp" }
			DataFile { module: "jaspAnova"; path: "Heart Rate.jasp" }
			DataFile { module: "jaspTTests"; path: "Moon and Aggression.jasp" }
			DataFile { module: "jaspRegression"; path: "Physical Activity and BMI.jasp" }
			DataFile { module: "jaspAnova"; path: "Response to Eye Color.jasp" }
			DataFile { module: "jaspTTests"; path: "Weight Gain.jasp" }
		}
	}

	DataFile
	{
		name:			"Debug Dataset (JASP Team, 2017)"
		description:	"For testing, also for R unit-tests, comma separated data. Readme: is.gd/jaspdata"
		path:			"debug.csv"
		debug:			true
	}

	DataFile
	{
		name:			"GUI Debug Dataset (JASP Team, 2024)"
		description:	"For testing csv import of JASP, it has some strange combination of comma and dot in floats, semicolon separated. Readme: is.gd/jaspdata"
		path:			"gui-debug.csv"
		debug:			true
	}
}
