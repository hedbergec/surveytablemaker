import QtQuick
import QtQuick.Layouts
import JASP.Controls
import JASP

// Create variables and keep records. Used by every analysis of the module.
Section
{
	title:		qsTr("Create Variables and Keep Records")
	expanded:	true
	columns:	1

	TextArea
	{
		name:				"createVariables"
		title:				qsTr("Create variables (dplyr mutate statements)")
		height:				140
		placeholderText:	"# One statement per line, or separated by commas\nAdult = AGEP >= 18\nDegree = as.numeric(SCHL >= 20)"
		info:				qsTr("Each statement is a name, =, and how to compute the new variable from variables in the data, such as Degree = as.numeric(SCHL >= 20). Every dplyr function works, such as case_when() and if_else(). Comments that start with # are kept in the R script.")
	}

	TextArea
	{
		name:				"keepRecords"
		title:				qsTr("Keep only the records where")
		height:				60
		placeholderText:	"STATE == 4"
		info:				qsTr("Drops records before the sample design is made. Use it for whole parts of the sample, such as other states. To estimate for a subgroup, such as adults, use 'Estimate for the records where' instead.")
	}

	TextField
	{
		name:				"keepVariables"
		label:				qsTr("Keep only these variables")
		placeholderText:	qsTr("Empty for all, or names separated by commas")
		fieldWidth:			420
	}

	CheckBox
	{
		name:	"savePrepared"
		label:	qsTr("Save the prepared data as a CSV file, with its R script")
		info:	qsTr("Writes the data after these steps, and the R script that makes them from the original file.")

		FileSelector
		{
			name:				"preparedPath"
			save:				true
			filter:				"CSV files (*.csv)"
			label:				qsTr("Path of the CSV file")
			placeholderText:	qsTr("For example C:/data/prepared.csv")
			fieldWidth:			380
		}
	}
}
