param(
  [int]$Rva = 0x30D78,
  [int]$N = 48
)
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8

if (-not ('U' -as [type])) {
Add-Type @"
using System;
using System.Text;
using System.Runtime.InteropServices;
public class U {
  [DllImport("user32.dll")] public static extern bool EnumChildWindows(IntPtr h, EnumProc cb, IntPtr l);
  [DllImport("user32.dll")] public static extern bool EnumWindows(EnumProc cb, IntPtr l);
  public delegate bool EnumProc(IntPtr h, IntPtr l);
  [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetClassName(IntPtr h, StringBuilder s, int m);
  [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetWindowText(IntPtr h, StringBuilder s, int m);
  [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr h, out RECT r);
  [DllImport("user32.dll")] public static extern int GetDlgCtrlID(IntPtr h);
  [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern IntPtr SendMessage(IntPtr h, uint m, IntPtr w, StringBuilder l);
  [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
  [DllImport("user32.dll")] public static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
  [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
  [DllImport("user32.dll")] public static extern bool IsWindowEnabled(IntPtr h);
  [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
  public const uint WM_GETTEXT=0xD, BM_GETCHECK=0xF0;
}
"@
}
if (-not ('MemX' -as [type])) {
Add-Type @"
using System;
using System.Runtime.InteropServices;
public static class MemX {
  [DllImport("kernel32.dll", SetLastError=true)] public static extern IntPtr OpenProcess(uint a, bool i, int pid);
  [DllImport("kernel32.dll", SetLastError=true)] public static extern bool ReadProcessMemory(IntPtr h, IntPtr addr, byte[] buf, IntPtr n, out IntPtr read);
}
"@
}

$Proc = Get-Process -Name 'SyncLab VS12' | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
if (-not $Proc) { throw 'not running' }
$pid2 = $Proc.Id
$main = $Proc.MainWindowHandle
$base = [int64]$Proc.MainModule.BaseAddress
$hp = [MemX]::OpenProcess(0x0410, $false, $pid2)

Write-Host "pid=$pid2 base=0x$('{0:X}' -f $base) main=0x$('{0:X}' -f [int64]$main)"

Write-Host "`n=== TOP-LEVEL WINDOWS ==="
$cb = [U+EnumProc]{
  param($h, $l)
  $wp = [uint32]0
  [U]::GetWindowThreadProcessId($h, [ref]$wp) | Out-Null
  if ($wp -ne $pid2) { return $true }
  $c = New-Object Text.StringBuilder 128
  [U]::GetClassName($h, $c, 128) | Out-Null
  $t = New-Object Text.StringBuilder 512
  [U]::GetWindowText($h, $t, 512) | Out-Null
  $r = New-Object U+RECT
  [U]::GetWindowRect($h, [ref]$r) | Out-Null
  $vis = [U]::IsWindowVisible($h)
  $en = [U]::IsWindowEnabled($h)
  Write-Host ("h=0x{0:X} cls='{1}' vis={2} en={3} rect=({4},{5})-({6},{7}) text='{8}'" -f [int64]$h, $c.ToString(), $vis, $en, $r.Left, $r.Top, $r.Right, $r.Bottom, $t.ToString())
  return $true
}
[U]::EnumWindows($cb, [IntPtr]::Zero) | Out-Null

Write-Host "`n=== VISIBLE CHILD CONTROLS (of main form) ==="
$cb2 = [U+EnumProc]{
  param($h, $l)
  if (-not [U]::IsWindowVisible($h)) { return $true }
  $c = New-Object Text.StringBuilder 128
  [U]::GetClassName($h, $c, 128) | Out-Null
  $t = New-Object Text.StringBuilder 512
  [U]::GetWindowText($h, $t, 512) | Out-Null
  $r = New-Object U+RECT
  [U]::GetWindowRect($h, [ref]$r) | Out-Null
  $id = [U]::GetDlgCtrlID($h)
  $chk = ''
  if ($c.ToString() -like '*BUTTON*') {
    $chk = ' check=' + [int][U]::SendMessage($h, [U]::BM_GETCHECK, [IntPtr]::Zero, [IntPtr]::Zero)
  }
  Write-Host ("h=0x{0:X} id={1} cls='{2}' rect=({3},{4})-({5},{6}) text='{7}'{8}" -f [int64]$h, $id, $c.ToString(), $r.Left, $r.Top, $r.Right, $r.Bottom, $t.ToString(), $chk)
  return $true
}
[U]::EnumChildWindows($main, $cb2, [IntPtr]::Zero) | Out-Null

Write-Host "`n=== MEMORY at base+RVA (int32 x $N) ==="
$buf = New-Object byte[] ($N * 4)
$rd = [IntPtr]::Zero
if ([MemX]::ReadProcessMemory($hp, [IntPtr]($base + $Rva), $buf, [IntPtr]($N*4), [ref]$rd)) {
  for ($i = 0; $i -lt $N; $i += 8) {
    $line = @()
    for ($j = 0; $j -lt 8 -and ($i+$j) -lt $N; $j++) {
      $line += ("[{0}]={1}" -f ($i+$j), [BitConverter]::ToInt32($buf, ($i+$j)*4))
    }
    Write-Host ($line -join '  ')
  }
} else {
  Write-Host "read failed"
}
