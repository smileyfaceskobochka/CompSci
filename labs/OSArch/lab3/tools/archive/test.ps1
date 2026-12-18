. "$PSScriptRoot\app.ps1"
Refresh
Write-Output ("title: " + (Get-Title))
Write-Output ("event: " + (Get-Event))
foreach ($l in @('flag[0]', 'flag[1]', 'turn')) { Write-Output ("$l = " + (Get-Num $l)) }
foreach ($l in @('P[0]', 'P[1]')) {
    $c = Row-Combo $l
    Write-Output ("$l combo sel='" + (Get-ComboSel $c) + "' items=" + ((Get-ComboItems $c) -join '/'))
}
Write-Output ("events list: " + ((Get-ListEvents) -join ' | '))
Write-Output "--- test set ---"
Write-Output ("flag[0] -> " + (Set-Num 'flag[0]' 1))
Write-Output ("flag[0] -> " + (Set-Num 'flag[0]' 0))
$c0 = Row-Combo 'P[0]'
Write-Output ("P[0] set -> " + (Set-Combo $c0 'Активен') + " sel='" + (Get-ComboSel $c0) + "'")
Write-Output ("spin test turn -> " + (Set-Num 'turn' 1))
Write-Output ("spin test turn -> " + (Set-Num 'turn' 0))
