. "$PSScriptRoot\app.ps1"
Refresh
Write-Output ("title: " + (Get-Title))
Write-Output ("event: " + (Get-Event))
Write-Output ("status: " + (Get-Status))
# init step: both processes active, params zero
Set-Num 'flag[0]' 0 | Out-Null
Set-Num 'flag[1]' 0 | Out-Null
Set-Num 'turn' 0 | Out-Null
Set-Combo (Row-Combo 'P[0]') 'Активен' | Out-Null
Set-Combo (Row-Combo 'P[1]') 'Активен' | Out-Null
Refresh
Write-Output ("state: flag0=" + (Get-Num 'flag[0]') + " flag1=" + (Get-Num 'flag[1]') + " turn=" + (Get-Num 'turn') + " P0='" + (Get-ComboSel (Row-Combo 'P[0]')) + "' P1='" + (Get-ComboSel (Row-Combo 'P[1]')) + "'")
Click-Ctrl (F-Button 'Продолжить')
Start-Sleep -Milliseconds 500
$d = Get-Dialog
if ($d) { Write-Output ("DIALOG: title='" + $d.Title + "' text='" + $d.Text + "'"); Dismiss-Dialog | Out-Null } else { Write-Output 'no dialog' }
Refresh
Write-Output ("status after: " + (Get-Status))
Write-Output ("event after: " + (Get-Event))
Write-Output ("events: " + ((Get-ListEvents) -join ' || '))
