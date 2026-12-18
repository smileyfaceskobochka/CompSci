. "$PSScriptRoot\app.ps1"
Add-Type @"
using System; using System.Runtime.InteropServices;
public class E { [DllImport("user32.dll")] public static extern bool IsWindowEnabled(IntPtr h); }
"@
Refresh
$e = Row-Edit 'flag[0]'
$s = Row-Spin 'flag[0]'
$c0 = Row-Combo 'P[0]'
$c1 = Row-Combo 'P[1]'
Write-Output ("edit enabled: " + [E]::IsWindowEnabled($e.H))
Write-Output ("spin enabled: " + [E]::IsWindowEnabled($s.H))
Write-Output ("combo0 enabled: " + [E]::IsWindowEnabled($c0.H))
Write-Output ("combo1 enabled: " + [E]::IsWindowEnabled($c1.H))
Write-Output ("P[0] sel=" + (Get-ComboSel $c0) + " ; P[1] sel=" + (Get-ComboSel $c1))
