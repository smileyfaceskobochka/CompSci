. "$PSScriptRoot\app.ps1"
Refresh
$l = F-Static 'flag[0]'
Write-Output ("flag[0] label rect L=$($l.L) T=$($l.T) R=$($l.R) B=$($l.B)")
foreach ($c in $script:Ctrls) {
    if ($c.T -lt $l.B -and $c.B -gt $l.T -and $c.L -ge $l.L) {
        $sb = New-Object System.Text.StringBuilder 256
        [A]::GetWindowText($c.H, $sb, 256) | Out-Null
        Write-Output ("  hwnd={0} cls={1} txt='{2}' L={3} T={4} R={5} B={6}" -f $c.H, ($c.Cls -replace '.*\.',''), $sb.ToString(), $c.L, $c.T, $c.R, $c.B)
    }
}
