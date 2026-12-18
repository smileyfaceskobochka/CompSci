. "$PSScriptRoot\lib.ps1"
$L = "$PSScriptRoot\trace.txt"
function T($m) { Add-Content -Path $L -Value $m -Encoding UTF8 }
Set-Content -Path $L -Value 'x'
Scan
T ("event=" + (GetEvent))
ErrFlag $false
SetNum 'flag[0]' 1 | Out-Null
SetNum 'flag[1]' 0 | Out-Null
SetNum 'turn' 0 | Out-Null
SetCombo (RowCombo 'P[0]') $S.W | Out-Null
SetCombo (RowCombo 'P[1]') $S.W | Out-Null
T ("readback: f0=" + (GetNum 'flag[0]') + " f1=" + (GetNum 'flag[1]') + " t=" + (GetNum 'turn') + " p0=" + (ComboSel (RowCombo 'P[0]')) + " p1=" + (ComboSel (RowCombo 'P[1]')))
T ("errflag state=" + [int][B]::SendMessage((Btn $S.ERR).H, 0x00F0, [IntPtr]::Zero, [IntPtr]::Zero))
ClickCtl (Btn $S.NEXT) | Out-Null
Start-Sleep -Milliseconds 600
$d = GetDialog
T ("dialog=" + $(if ($d) { 'YES ' + $d.Text } else { 'no' }))
T ("event after=" + (GetEvent))
T ("list=" + ((ListEvents) -join ' | '))
