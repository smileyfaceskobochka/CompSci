. "$PSScriptRoot\lib.ps1"
Scan
Write-Output ("event before: " + (GetEvent))
ErrFlag $false
SetNum 'flag[0]' 0 | Out-Null
SetNum 'flag[1]' 0 | Out-Null
SetNum 'turn' 0 | Out-Null
SetCombo (RowCombo 'P[0]') $S.A | Out-Null
SetCombo (RowCombo 'P[1]') $S.A | Out-Null
Write-Output ("state: " + (GetNum 'flag[0]') + "," + (GetNum 'flag[1]') + "," + (GetNum 'turn') + " p0=" + (ComboSel (RowCombo 'P[0]')) + " p1=" + (ComboSel (RowCombo 'P[1]')))
ClickCtl (Btn $S.NEXT) | Out-Null
Start-Sleep -Milliseconds 400
Write-Output ("dlg: " + ((GetDialog).Text))
Write-Output ("event after: " + (GetEvent))
Write-Output ("list: " + ((ListEvents) -join ' | '))
# try BM_CLICK variant
[B]::SendMessage((Btn $S.NEXT).H, 0x00F5, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
Start-Sleep -Milliseconds 400
Write-Output ("event after BM_CLICK: " + (GetEvent))
Write-Output ("list: " + ((ListEvents) -join ' | '))
