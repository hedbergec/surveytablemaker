import QtQuick
import QtQuick.Layouts
import JASP.Controls
import JASP

// The Run button. JASP runs an analysis again whenever an option changes; the module estimates only when this button
// flips the hidden check box runNow, so that typing in a box does nothing until Run is pressed.
Group
{
	property alias label: runButton.label

	Button
	{
		id:		runButton
		label:	qsTr("Run")
		info:	qsTr("Makes the results with the settings above. They are not made again until Run is pressed again.")
		onClicked:
		{
			runButton.forceActiveFocus();		// the box being typed in keeps what was typed
			runNow.checked = !runNow.checked
		}
	}
	CheckBox { id: runNow; name: "runNow"; visible: false }
}
