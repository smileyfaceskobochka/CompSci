. "$PSScriptRoot\lib.ps1"
function T($m) { Add-Content -Path "$PSScriptRoot\trace.txt" -Value $m -Encoding UTF8 }
Set-Content -Path "$PSScriptRoot\trace.txt" -Value 'x'
Add-Type -AssemblyName UIAutomationClient
Add-Type -AssemblyName UIAutomationTypes
$AE = [System.Windows.Automation.AutomationElement]
$root = $AE::RootElement
$kids = $root.FindAll([System.Windows.Automation.TreeScope]::Children, [System.Windows.Automation.Condition]::TrueCondition)
foreach ($w in $kids) {
    try {
        if ($w.Current.ClassName -like 'WindowsForms10.Window*') {
            $all = $w.FindAll([System.Windows.Automation.TreeScope]::Descendants, [System.Windows.Automation.Condition]::TrueCondition)
            foreach ($e in $all) {
                try {
                    if ($e.Current.Name -eq $S.ERR) {
                        T ("UIA found err element, class=" + $e.Current.ClassName)
                        $tp = $null
                        try { $tp = $e.GetCurrentPattern([System.Windows.Automation.TogglePattern]::Pattern); T ("toggle pattern, state=" + $tp.Current.ToggleState) } catch { T ('no toggle pattern') }
                        try { $sp = $e.GetCurrentPattern([System.Windows.Automation.SelectionItemPattern]::Pattern); T ('has selectionitem; selected=' + $sp.Current.IsSelected) } catch { T 'no selectionitem' }
                        try { $lp = $e.GetCurrentPattern([System.Windows.Automation.LegacyIAccessiblePattern]::Pattern); T ('legacy state=' + $lp.Current.State + ' value=' + $lp.Current.Value) } catch { T 'no legacy' }
                        $r = $e.Current.BoundingRectangle
                        T ("rect L=$($r.Left) T=$($r.Top) R=$($r.Right) B=$($r.Bottom)")
                    }
                } catch {}
            }
        }
    } catch {}
}
