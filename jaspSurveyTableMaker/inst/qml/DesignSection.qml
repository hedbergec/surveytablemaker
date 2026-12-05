import QtQuick
import QtQuick.Layouts
import JASP.Controls
import JASP

// The sample design: weights and how standard errors are computed. Used by every analysis of the module.
Section
{
	title:		qsTr("Weights and Standard Errors")
	expanded:	true
	columns:	1

	DropDown
	{
		id:		design
		name:	"design"
		label:	qsTr("Standard errors from")
		values:
		[
			{ label: qsTr("Strata, clusters and weights (Taylor series)"),			value: "taylor"		},
			{ label: qsTr("Replicate weights"),										value: "replicate"	},
			{ label: qsTr("ACS PUMS person files: 80 replicate weights"),			value: "acs"		},
			{ label: qsTr("CPS March supplement (ASEC): 160 replicate weights"),	value: "asec"		}
		]
		info:	qsTr("Check the documentation of your survey, for each year you use, for its weights and sample design.")
	}

	TextField
	{
		name:		"weight"
		label:		qsTr("Weight variable")
		visible:	design.value === "taylor" || design.value === "replicate"
		placeholderText: design.value === "taylor" ? qsTr("Empty for an unweighted sample") : ""
		fieldWidth:	200
	}

	Group
	{
		visible:	design.value === "taylor"

		TextField { name: "strata";		label: qsTr("Strata");								placeholderText: qsTr("Names, one per stage, separated by commas");	fieldWidth: 300 }
		TextField { name: "clusters";	label: qsTr("Clusters (primary sampling units first)");	placeholderText: qsTr("Names, one per stage, separated by commas");	fieldWidth: 300 }
		TextField { name: "fpc";		label: qsTr("Finite population corrections");			placeholderText: qsTr("Names, one per stage, separated by commas");	fieldWidth: 300 }
		CheckBox  { name: "nest";		label: qsTr("Cluster codes repeat in different strata (nest)");	checked: true }

		DropDown
		{
			name:	"lonelyPsu"
			label:	qsTr("Strata with one cluster")
			values:
			[
				{ label: qsTr("Stop with a message"),			value: "fail"		},
				{ label: qsTr("Center at the grand mean"),		value: "adjust"		},
				{ label: qsTr("Average of the other strata"),	value: "average"	},
				{ label: qsTr("Remove the stratum"),			value: "remove"		},
				{ label: qsTr("Sampled with certainty"),		value: "certainty"	}
			]
		}
	}

	Group
	{
		visible:	design.value === "replicate"

		TextField { name: "repWeights";	label: qsTr("Replicate weight names (pattern)");	defaultValue: "REPWT[0-9]+";	fieldWidth: 200 }

		DropDown
		{
			name:	"repType"
			label:	qsTr("Method")
			values:	["successive-difference", "JK1", "JKn", "JK2", "BRR", "Fay", "bootstrap", "ACS", "other"]
		}

		TextField { name: "repScale";	label: qsTr("Scale");				placeholderText: qsTr("Empty: from the method");	fieldWidth: 120 }
		TextField { name: "repRho";		label: qsTr("Fay coefficient (rho)");	fieldWidth: 120 }
		CheckBox  { name: "repMse";		label: qsTr("Deviations from the full-sample estimate (mse)");	checked: true }
	}

	TextField
	{
		name:				"yearVariable"
		label:				qsTr("Variable whose values are separate samples")
		placeholderText:	qsTr("Such as YEAR, or empty")
		fieldWidth:			200
		info:				qsTr("For files that stack several years: each year gets its own design and its own estimates.")
	}
}
