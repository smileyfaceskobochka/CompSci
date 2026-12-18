. "$PSScriptRoot\uia.ps1"
$app = Get-App
Write-Output "--- TREE ---"
Dump-Tree
Write-Output "--- LISTBOX ---"
$lb = Find-ByClass 'WindowsForms10.LISTBOX.app.0.141b42a_r8_ad1' 0
if ($lb) { foreach ($i in (Get-ListItems $lb)) { "  * $i" } }
Write-Output "--- COMBOS ---"
$i = 0
foreach ($e in (Get-All $app)) {
    try {
        if ($e.Current.ClassName -like '*COMBOBOX*') {
            Write-Output ("combo #{0} id={1} sel='{2}'" -f $i, $e.Current.AutomationId, (Get-ComboSelection $e))
            foreach ($it in (Get-ComboItems $e)) { Write-Output ("   - $it") }
            $i++
        }
    } catch {}
}
Write-Output "--- STATUS ---"
foreach ($e in (Get-All $app)) {
    try {
        if ($e.Current.Name -and $e.Current.Name -like '*ошиб*') { Write-Output ("status: " + $e.Current.Name) }
    } catch {}
}
