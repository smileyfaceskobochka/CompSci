param([int]$MaxRounds = 30)
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8

if (-not ('CU' -as [type])) {
Add-Type @"
using System;
using System.Text;
using System.Runtime.InteropServices;
public class CU {
  [DllImport("user32.dll")] public static extern bool EnumWindows(EnumProc cb, IntPtr l);
  [DllImport("user32.dll")] public static extern bool EnumChildWindows(IntPtr h, EnumProc cb, IntPtr l);
  public delegate bool EnumProc(IntPtr h, IntPtr l);
  [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetClassName(IntPtr h, StringBuilder s, int m);
  [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetWindowText(IntPtr h, StringBuilder s, int m);
  [DllImport("user32.dll")] public static extern int GetDlgCtrlID(IntPtr h);
  [DllImport("user32.dll")] public static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
  [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
  [DllImport("user32.dll")] public static extern bool IsWindowEnabled(IntPtr h);
  [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
  public const uint BM_CLICK=0xF5;
}
"@
}

$Proc = Get-Process -Name 'SyncLab VS12' | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
if (-not $Proc) { throw 'not running' }
$appPid = $Proc.Id
$main = $Proc.MainWindowHandle

function GetDialogs {
  $list = New-Object System.Collections.ArrayList
  $cb = [CU+EnumProc]{
    param($h, $l)
    if (-not [CU]::IsWindowVisible($h)) { return $true }
    $c = New-Object Text.StringBuilder 64
    [CU]::GetClassName($h, $c, 64) | Out-Null
    if ($c.ToString() -ne '#32770') { return $true }
    $wp = [uint32]0
    [CU]::GetWindowThreadProcessId($h, [ref]$wp) | Out-Null
    if ($wp -ne $appPid) { return $true }
    $t = New-Object Text.StringBuilder 512
    [CU]::GetWindowText($h, $t, 512) | Out-Null
    [void]$list.Add([pscustomobject]@{ H=$h; Txt=$t.ToString(); En=[CU]::IsWindowEnabled($h) })
    return $true
  }
  [CU]::EnumWindows($cb, [IntPtr]::Zero) | Out-Null
  return $list
}

function GetButtons($dlg) {
  $btns = New-Object System.Collections.ArrayList
  $cb = [CU+EnumProc]{
    param($h, $l)
    $c = New-Object Text.StringBuilder 64
    [CU]::GetClassName($h, $c, 64) | Out-Null
    $cn = $c.ToString()
    if ($cn -like '*BUTTON*') {
      $t = New-Object Text.StringBuilder 128
      [CU]::GetWindowText($h, $t, 128) | Out-Null
      [void]$btns.Add([pscustomobject]@{ H=$h; Id=[CU]::GetDlgCtrlID($h); Txt=$t.ToString() })
    }
    return $true
  }
  [CU]::EnumChildWindows($dlg.H, $cb, [IntPtr]::Zero) | Out-Null
  return $btns
}

for ($round = 0; $round -lt $MaxRounds; $round++) {
  $dlgs = @(GetDialogs)
  if ($dlgs.Count -eq 0) { break }
  # pick the enabled one (topmost modal); if none, take the last enumerated
  $d = $dlgs | Where-Object { $_.En } | Select-Object -First 1
  if (-not $d) { $d = $dlgs[-1] }
  $btns = @(GetButtons $d)
  $b = $btns | Where-Object { $_.Id -eq 1 } | Select-Object -First 1
  if (-not $b) { $b = $btns | Where-Object { $_.Txt -match 'OK|ОК|Да|Yes' } | Select-Object -First 1 }
  if (-not $b) { $b = $btns | Select-Object -First 1 }
  Write-Host ("round {0}: close dlg=0x{1:X} '{2}' en={3} via btn='{4}' id={5}" -f $round, [int64]$d.H, $d.Txt, $d.En, $b.Txt, $b.Id)
  if (-not $b) { break }
  [CU]::SendMessage($b.H, [CU]::BM_CLICK, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
  Start-Sleep -Milliseconds 120
}

$left = @(GetDialogs)
Write-Host ("remaining dialogs: {0}" -f $left.Count)
foreach ($d in $left) { Write-Host ("  left=0x{0:X} '{1}' en={2}" -f [int64]$d.H, $d.Txt, $d.En) }
Write-Host ("main form enabled: {0}" -f [CU]::IsWindowEnabled($main))
