$ErrorActionPreference='Stop'
[Console]::OutputEncoding=[Text.Encoding]::UTF8
$ErrText = @(Get-Content -Path "$PSScriptRoot\strings_ru.txt" -Encoding UTF8)[1]
Add-Type -AssemblyName UIAutomationClient
Add-Type -AssemblyName UIAutomationTypes

$p = Get-Process -Name 'SyncLab VS12' | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
$main = $p.MainWindowHandle
$root = [System.Windows.Automation.AutomationElement]::FromHandle($main)
$cond = New-Object System.Windows.Automation.PropertyCondition([System.Windows.Automation.AutomationElement]::NameProperty, $ErrText)
$chk = $root.FindFirst([System.Windows.Automation.TreeScope]::Descendants, $cond)
if (-not $chk) { Write-Host 'checkbox not found by UIA'; exit 1 }
Write-Host ("found: {0} / {1}" -f $chk.Current.ControlType.ProgrammaticName, $chk.Current.Name)
$tp = $chk.GetCurrentPattern([System.Windows.Automation.TogglePattern]::Pattern)
Write-Host ("toggle state: {0}" -f $tp.Current.ToggleState)
for ($i = 0; $i -lt 4; $i++) {
  $tp.Toggle()
  Start-Sleep -Milliseconds 100
  Write-Host ("after toggle {0}: {1}" -f $i, $tp.Current.ToggleState)
}
