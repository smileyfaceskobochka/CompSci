. "$PSScriptRoot\uia.ps1"
$app = Get-App
Write-Output ("event: " + (Get-CurrentEvent))
Write-Output ("status: " + (Get-StatusText))
foreach ($lab in @('flag[0]', 'flag[1]', 'turn')) {
    Write-Output ("$lab = " + (Get-NumByLabel $lab))
}
$combos = @()
foreach ($e in (Get-All $app)) {
    try { if ($e.Current.ClassName -like '*COMBOBOX*') { $combos += $e } } catch {}
}
Write-Output ("combos: " + $combos.Count)
for ($i = 0; $i -lt $combos.Count; $i++) {
    Write-Output ("combo #{0} sel='{1}' items='{2}'" -f $i, (Get-ComboSelection $combos[$i]), ((Get-ComboItems $combos[$i]) -join '|'))
}
$lb = Find-ByClass 'WindowsForms10.LISTBOX.app.0.141b42a_r8_ad1' 0
Write-Output ("listbox items: " + ((Get-ListItems $lb) -join ' | '))
