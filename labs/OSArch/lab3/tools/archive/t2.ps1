. "$PSScriptRoot\lib.ps1"
$L = "$PSScriptRoot\trace.txt"
function T($m) { Add-Content -Path $L -Value ("$(Get-Date -f HH:mm:ss) $m") -Encoding UTF8 }
Set-Content -Path $L -Value 'start'
Scan
T ("scan done, event=" + (GetEvent))
ErrFlag $false
T 'errflag done'
SetNum 'flag[0]' 0 | Out-Null
T 'num0 done'
SetNum 'turn' 0 | Out-Null
T 'turn done'
SetCombo (RowCombo 'P[0]') $S.A | Out-Null
T 'combo0 done'
SetCombo (RowCombo 'P[1]') $S.A | Out-Null
T 'combo1 done'
ClickCtl (Btn $S.NEXT) | Out-Null
T 'click done'
Start-Sleep -Milliseconds 400
T ("event after: " + (GetEvent))
T ("list: " + ((ListEvents) -join ' | '))
