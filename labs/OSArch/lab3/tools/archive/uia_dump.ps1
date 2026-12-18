$ErrorActionPreference='Stop'
[Console]::OutputEncoding=[Text.Encoding]::UTF8
$ErrText = @(Get-Content -Path "$PSScriptRoot\strings_ru.txt" -Encoding UTF8)[1]
Add-Type -AssemblyName UIAutomationClient
Add-Type -AssemblyName UIAutomationTypes

$p = Get-Process -Name 'SyncLab VS12' | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
$root = [System.Windows.Automation.AutomationElement]::FromHandle($p.MainWindowHandle)
$all = $root.FindAll([System.Windows.Automation.TreeScope]::Descendants, [System.Windows.Automation.Condition]::TrueCondition)
Write-Host ("descendants: {0}" -f $all.Count)
for ($i = 0; $i -lt $all.Count; $i++) {
  $e = $all.Item($i)
  $n = $e.Current.Name
  if ($n -eq $ErrText -or $e.Current.ControlType -eq [System.Windows.Automation.ControlType]::CheckBox) {
    Write-Host ("[{0}] type={1} name='{2}' enabled={3} offscreen={4} hwnd=0x{5:X}" -f $i, $e.Current.ControlType.ProgrammaticName, $n, $e.Current.IsEnabled, $e.Current.IsOffscreen, [int64]$e.Current.NativeWindowHandle)
    $pats = $e.GetSupportedPatterns()
    Write-Host ("    patterns: {0}" -f (($pats | ForEach-Object { $_.ProgrammaticName }) -join ', '))
    $kids = $e.FindAll([System.Windows.Automation.TreeScope]::Children, [System.Windows.Automation.Condition]::TrueCondition)
    for ($j = 0; $j -lt $kids.Count; $j++) {
      $k = $kids.Item($j)
      Write-Host ("    child[{0}] type={1} name='{2}' pats={3}" -f $j, $k.Current.ControlType.ProgrammaticName, $k.Current.Name, (($k.GetSupportedPatterns() | ForEach-Object { $_.ProgrammaticName }) -join ','))
    }
  }
}
