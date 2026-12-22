import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("El Nino")
		description:	qsTr("Wind direction measurements in Hawaii during the months August, July, and September. <br><br> The example JASP file demonstrates the use of circular descriptives and comparison of multiple circular variables. <br><br> <i>Fictional data from Aaron Bahde under CC-BY 4.0 license.</i>")
		path:			"examples/El Nino.jasp"
		dataFile:		"examples/El Nino.csv"
	}
}
