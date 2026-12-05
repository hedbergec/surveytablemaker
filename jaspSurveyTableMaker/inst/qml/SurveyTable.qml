import QtQuick
import QtQuick.Layouts
import JASP.Controls
import JASP

Form
{
	info: qsTr("Makes a table of survey estimates: row groups against column groups, with a standard error, confidence interval, relative standard error, margin of error, design effect, N and weighted N in every cell. Uses the R packages survey and surveytablemaker. Every result comes with an R script, with comments, that makes it again outside JASP.")

	DataSection {}
	PrepareSection {}
	DesignSection {}

	Section
	{
		title:		qsTr("Table")
		expanded:	true
		columns:	1

		TextField
		{
			name:				"rows"
			label:				qsTr("Row variables")
			placeholderText:	qsTr("Names separated by commas")
			fieldWidth:			300
			info:				qsTr("Each variable is a block of rows, one row per value. Make groups with a mutate statement first, such as AgeGroup = case_when(AGEP < 25 ~ 'Under 25', TRUE ~ '25 and over').")
		}
		CheckBox
		{
			name:		"rowTotal"
			label:		qsTr("Add a row with everyone, labeled")
			checked:	true
			childrenOnSameRow: true
			TextField { name: "rowTotalLabel"; defaultValue: qsTr("Total"); fieldWidth: 160 }
		}

		TextField
		{
			name:				"columns"
			label:				qsTr("Column variables")
			placeholderText:	qsTr("Names separated by commas")
			fieldWidth:			300
		}
		CheckBox
		{
			name:		"colTotal"
			label:		qsTr("Add a column with everyone, labeled")
			checked:	true
			childrenOnSameRow: true
			TextField { name: "colTotalLabel"; defaultValue: qsTr("Total"); fieldWidth: 160 }
		}

		DropDown
		{
			id:		statistic
			name:	"statistic"
			label:	qsTr("Statistic")
			values:
			[
				{ label: qsTr("Proportion or mean"),		value: "mean"		},
				{ label: qsTr("Percent in each category"),	value: "percent"	},
				{ label: qsTr("Number of people"),			value: "count"		},
				{ label: qsTr("Row proportions (each row adds to 1)"),			value: "row_proportion"	},
				{ label: qsTr("Row percents (each row adds to 100)"),			value: "row_percent"	},
				{ label: qsTr("Column proportions (each column adds to 1)"),	value: "col_proportion"	},
				{ label: qsTr("Column percents (each column adds to 100)"),		value: "col_percent"	},
				{ label: qsTr("Total of a variable"),		value: "total"		},
				{ label: qsTr("Median"),					value: "median"		},
				{ label: qsTr("Other quantile"),			value: "quantile"	},
				{ label: qsTr("Ratio of two variables"),	value: "ratio"		},
				{ label: qsTr("Variance"),					value: "variance"	},
				{ label: qsTr("Another survey function"),	value: "function"	}
			]
		}

		TextField
		{
			name:				"variables"
			label:				qsTr("Estimate the statistic from")
			visible:			["count", "row_proportion", "row_percent", "col_proportion", "col_percent"].indexOf(statistic.value) < 0
			placeholderText:	qsTr("Names separated by commas; each gets its own table")
			fieldWidth:			300
		}
		TextField
		{
			name:		"denominator"
			label:		qsTr("Divided by")
			visible:	statistic.value === "ratio"
			fieldWidth:	200
		}
		DoubleField
		{
			name:			"quantile"
			label:			qsTr("Quantile (0 to 1)")
			visible:		statistic.value === "quantile"
			defaultValue:	0.25
			min:			0.01
			max:			0.99
			decimals:		3
		}
		TextField
		{
			name:			"statFunction"
			label:			qsTr("Function of the survey package, used with svyby()")
			visible:		statistic.value === "function"
			defaultValue:	"svyciprop"
			fieldWidth:		200
		}
		TextField
		{
			name:				"statArgs"
			label:				qsTr("Its other arguments")
			visible:			statistic.value === "function"
			placeholderText:	"method = \"beta\""
			fieldWidth:			300
		}

		TextArea
		{
			name:				"filter"
			title:				qsTr("Estimate for the records where (the whole design is kept)")
			height:				60
			placeholderText:	"AGEP >= 25 & AGEP <= 64"
			info:				qsTr("A subgroup (domain) of the sample. The design keeps all records, so the standard errors are right for a subgroup.")
		}

		CIField { name: "confLevel"; label: qsTr("Confidence level") }

		DropDown
		{
			name:	"ciMethod"
			label:	qsTr("Intervals for proportions")
			values:
			[
				{ label: qsTr("Estimate plus and minus the margin of error"),	value: "wald"		},
				{ label: qsTr("Logit"),											value: "logit"		},
				{ label: qsTr("Likelihood"),									value: "likelihood"	},
				{ label: qsTr("Beta (Korn and Graubard)"),						value: "beta"		},
				{ label: qsTr("Arcsine"),										value: "asin"		},
				{ label: qsTr("Mean"),											value: "mean"		},
				{ label: qsTr("xlogit"),										value: "xlogit"		}
			]
		}
	}

	Section
	{
		title:		qsTr("Output")
		columns:	1

		Group
		{
			title: qsTr("Tables of")
			CheckBox { name: "showEstimates";	label: qsTr("Estimates");					checked: true }
			CheckBox { name: "showSE";			label: qsTr("Standard errors");				checked: true }
			CheckBox { name: "showCI";			label: qsTr("Confidence intervals")			}
			CheckBox { name: "showRSE";			label: qsTr("Relative standard errors")		}
			CheckBox { name: "showMOE";			label: qsTr("Margins of error")				}
			CheckBox { name: "showDeff";		label: qsTr("Design effects")				}
			CheckBox { name: "showN";			label: qsTr("N (unweighted records)");		checked: true }
			CheckBox { name: "showWeightedN";	label: qsTr("Weighted N");					checked: true }
			CheckBox { name: "showClusters";	label: qsTr("Number of clusters")			}
		}

		Group
		{
			title: qsTr("Also show")
			CheckBox { name: "markFlags";		label: qsTr("Mark cells that meet a flag");		checked: true }
			CheckBox { name: "showAllCells";	label: qsTr("All cells, with their flags")		}
			CheckBox { name: "showCheck";		label: qsTr("Counts of the new variables")		}
			CheckBox { name: "showScript";		label: qsTr("R script");						checked: true }
		}
	}

	Section
	{
		title:		qsTr("Save")
		columns:	1

		CheckBox
		{
			name:	"saveResults"
			label:	qsTr("Save the Excel file and the R script")
			info:	qsTr("Writes an Excel workbook with every table and every cell, and the R script that makes them again. Files with the same name are replaced.")

			FileSelector { name: "saveFolder"; label: qsTr("Folder"); directory: true; placeholderText: qsTr("Empty: your Documents folder"); fieldWidth: 380 }
			TextField { name: "saveName";	label: qsTr("File name");	defaultValue: "survey_table";						fieldWidth: 200 }
		}
	}
}
