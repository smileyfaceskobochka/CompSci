Add-Type @"
using System;
using System.Text;
using System.Collections.Generic;
using System.Runtime.InteropServices;
public class W32E {
    public delegate bool EnumProc(IntPtr hWnd, IntPtr lParam);
    [DllImport("user32.dll")] public static extern bool EnumChildWindows(IntPtr h, EnumProc cb, IntPtr l);
    [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetClassName(IntPtr h, StringBuilder s, int m);
    [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetWindowText(IntPtr h, StringBuilder s, int m);
    [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr h, out RECT r);
    [DllImport("user32.dll")] public static extern int GetDlgCtrlID(IntPtr h);
    [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
    [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
}
"@
$form = (Get-Process -Name 'SyncLab VS12' | Where-Object { $_.MainWindowTitle } | Select-Object -First 1)
$root = $form.MainWindowHandle
Write-Output "form hwnd=$root"
$rows = New-Object System.Collections.ArrayList
$cb = [W32E+EnumProc]{
    param($h, $l)
    $c = New-Object System.Text.StringBuilder 128
    [W32E]::GetClassName($h, $c, 128) | Out-Null
    $t = New-Object System.Text.StringBuilder 256
    [W32E]::GetWindowText($h, $t, 256) | Out-Null
    $r = New-Object W32E+RECT
    [W32E]::GetWindowRect($h, [ref]$r) | Out-Null
    [void]$rows.Add([pscustomobject]@{ H=$h; Cls=$c.ToString(); Txt=$t.ToString(); Id=[W32E]::GetDlgCtrlID($h); L=$r.Left; T=$r.Top; R=$r.Right; B=$r.Bottom; Vis=[W32E]::IsWindowVisible($h) })
    return $true
}
[W32E]::EnumChildWindows($root, $cb, [IntPtr]::Zero) | Out-Null
$rows | Sort-Object T, L | Format-Table H, Cls, Id, Txt, L, T, R, B, Vis -AutoSize
