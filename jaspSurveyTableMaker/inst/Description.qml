import QtQuick
import JASP.Module

Description
{
	name:			"jaspSurveyTableMaker"
	title:			qsTr("Survey Tables")
	description:	qsTr("Survey estimates with the R survey package: create variables, keep records, describe the sample design, and make tables of estimates with standard errors, or run any survey function. Every result comes with an R script that makes it again.")
	version:		"0.2.0"
	author:			"Eric Hedberg, Design Effects, LLC"
	maintainer:		"Eric Hedberg <hedbergec@gmail.com>"
	website:		"https://github.com/hedbergec/surveytablemaker"
	license:		"MIT"
	icon:			"surveytable.svg"
	requiresData:	false
	preloadData:	false
	hasWrappers:	false

	Analysis
	{
		title:	qsTr("Survey Table")
		func:	"SurveyTable"
		qml:	"SurveyTable.qml"
	}

	Analysis
	{
		title:	qsTr("Any Survey Function")
		func:	"SurveyFunction"
		qml:	"SurveyFunction.qml"
	}
}
