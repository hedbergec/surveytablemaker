import QtQuick
import QtQuick.Layouts
import JASP.Controls
import JASP

Form
{
	info: qsTr("Runs any function of the R survey package, such as svyglm() for regression or svychisq() for a test of independence, on the design of the records chosen. Shows a table of the estimates, the output the survey package prints, and the R script, with comments, that makes them again outside JASP.")

	DataSection {}
	PrepareSection {}
	DesignSection {}

	Section
	{
		title:		qsTr("Survey Function")
		expanded:	true
		columns:	1

		DropDown
		{
			id:		fun
			name:	"fun"
			label:	qsTr("Function of the survey package")
			values:
			[
				{ label: qsTr("svyglm: regression (linear, logistic, Poisson)"),	value: "svyglm"			},
				{ label: qsTr("svychisq: test of independence in a table"),			value: "svychisq"		},
				{ label: qsTr("svyttest: difference of two means"),					value: "svyttest"		},
				{ label: qsTr("svymean: means and proportions"),					value: "svymean"		},
				{ label: qsTr("svytotal: totals"),									value: "svytotal"		},
				{ label: qsTr("svyquantile: quantiles"),							value: "svyquantile"	},
				{ label: qsTr("svyratio: ratios"),									value: "svyratio"		},
				{ label: qsTr("svyby: any statistic by groups"),					value: "svyby"			},
				{ label: qsTr("svyciprop: proportion with an interval"),			value: "svyciprop"		},
				{ label: qsTr("svyvar: variances"),									value: "svyvar"			},
				{ label: qsTr("svytable: weighted counts"),							value: "svytable"		},
				{ label: qsTr("svyolr: ordinal regression"),						value: "svyolr"			},
				{ label: qsTr("svycoxph: proportional hazards"),					value: "svycoxph"		},
				{ label: qsTr("svyranktest: rank tests"),							value: "svyranktest"	},
				{ label: qsTr("svyloglin: log-linear models"),						value: "svyloglin"		},
				{ label: qsTr("Another function (type its name)"),					value: "other"			}
			]
		}

		TextField
		{
			name:		"funOther"
			label:		qsTr("Its name")
			visible:	fun.value === "other"
			fieldWidth:	200
		}

		TextField
		{
			name:				"formula"
			label:				qsTr("Formula")
			placeholderText:	"Degree ~ Female + AGEP"
			fieldWidth:			420
			info:				qsTr("As in R: outcome ~ predictors for models, ~ var1 + var2 for tables and tests, ~ var for means and quantiles.")
		}

		TextArea
		{
			name:				"args"
			title:				qsTr("Other arguments")
			height:				60
			placeholderText:	"family = quasibinomial()"
			info:				qsTr("As they would appear in R, separated by commas, such as family = quasibinomial() for svyglm, quantiles = c(0.25, 0.5) for svyquantile, or by = ~SEX, FUN = svymean for svyby.")
		}

		TextArea
		{
			name:				"filter"
			title:				qsTr("Estimate for the records where (the whole design is kept)")
			height:				60
			placeholderText:	"AGEP >= 25 & AGEP <= 64"
		}

		TextArea
		{
			name:				"then"
			title:				qsTr("Then run, on the result called fit (optional)")
			height:				60
			placeholderText:	"regTermTest(fit, ~Female)"
			info:				qsTr("R code that uses the result, such as regTermTest(fit, ~Female) or svycontrast(fit, c(Female = 1)).")
		}

		CIField { name: "confLevel"; label: qsTr("Confidence level") }

		RunButton { label: qsTr("Run: run the function") }
	}

	Section
	{
		title:		qsTr("Output")
		columns:	1

		CheckBox { name: "showOutput";	label: qsTr("What the survey package prints");	checked: true }
		CheckBox { name: "showScript";	label: qsTr("R script");						checked: true }
	}

	Section
	{
		title:		qsTr("Save")
		columns:	1

		CheckBox
		{
			name:	"saveResults"
			label:	qsTr("Save the Excel file and the R script")
			info:	qsTr("Saved when Run is pressed. Files with the same name are replaced.")

			FileSelector { name: "saveFolder"; label: qsTr("Folder"); directory: true; placeholderText: qsTr("Empty: your Documents folder"); fieldWidth: 380 }
			TextField { name: "saveName";	label: qsTr("File name");	defaultValue: "survey_results";						fieldWidth: 200 }
		}
	}
}
