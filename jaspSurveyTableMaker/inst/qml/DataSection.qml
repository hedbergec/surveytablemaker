import QtQuick
import QtQuick.Layouts
import JASP.Controls
import JASP

// Where the data come from. Used by every analysis of the module.
Section
{
	title:		qsTr("Data")
	expanded:	true
	columns:	1

	RadioButtonGroup
	{
		id:		dataSource
		name:	"dataSource"
		title:	qsTr("Where the data are")
		info:	qsTr("The data open in JASP, or a file that the analysis reads itself. Large survey files, such as ACS PUMS files with their replicate weights, are best read from the file.")
		RadioButton { value: "jasp"; label: qsTr("The data open in JASP"); checked: true }
		RadioButton { value: "file"; label: qsTr("A file on this computer") }
	}

	FileSelector
	{
		name:				"filePath"
		save:				false
		filter:				"Data files (*.csv *.tsv *.txt *.gz *.rds *.sav *.dta *.sas7bdat *.xlsx *.xls *.dat)"
		label:				dataSource.value === "file" ? qsTr("Path of the file") : qsTr("Path of the file, for the R script")
		placeholderText:	qsTr("For example C:/data/psam_p04.csv")
		fieldWidth:			420
		info:				qsTr("The file the analysis reads, or, for the data open in JASP, the file they came from. The R script reads this file. Separate several ACS files with a semicolon.")
	}

	DropDown
	{
		id:			fileKind
		name:		"fileKind"
		label:		qsTr("Kind of file")
		visible:	dataSource.value === "file"
		values:
		[
			{ label: qsTr("Data file (.csv, .tsv, .txt, .rds, .sav, .dta, .sas7bdat, .xlsx)"),	value: "other"	},
			{ label: qsTr("ACS PUMS person files from the Census Bureau (.csv)"),				value: "acs"	},
			{ label: qsTr("IPUMS CPS extract (fixed-width .dat with its .xml)"),					value: "cps"	}
		]
		info:		qsTr("ACS PUMS files get a YEAR variable from SERIALNO. IPUMS CPS extracts need their DDI file (.xml), and the March supplement records are dropped.")
	}

	FileSelector
	{
		name:		"ddiPath"
		save:		false
		filter:		"IPUMS DDI files (*.xml)"
		label:		qsTr("Path of the IPUMS DDI file (.xml)")
		visible:	dataSource.value === "file" && fileKind.value === "cps"
		fieldWidth:	420
	}

	TextField
	{
		name:				"cpsStates"
		label:				qsTr("State FIPS codes to keep")
		visible:			dataSource.value === "file" && fileKind.value === "cps"
		placeholderText:	qsTr("Empty for all, or for example 4, 6")
		fieldWidth:			200
	}
}
