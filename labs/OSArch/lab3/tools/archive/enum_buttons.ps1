$ErrorActionPreference='Stop'
[Console]::OutputEncoding=[Text.Encoding]::UTF8
$ErrText = @(Get-Content -Path "$PSScriptRoot\strings_ru.txt" -Encoding UTF8)[1]
Add-Type @"
using System;
using System.Text;
using System.Runtime.InteropServices;
public class EB {
  [DllImport("user32.dll")] public static extern bool EnumChildWindows(IntPtr h, EnumProc cb, IntPtr l);
  public delegate bool EnumProc(IntPtr h, IntPtr l);
  [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetClassName(IntPtr h, StringBuilder s, int m);
  [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetWindowText(IntPtr h, StringBuilder s, int m);
  [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr h, out RECT r);
  [DllImport("user32.dll")] public static extern int GetDlgCtrlID(IntPtr h);
  [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
  [DllImport("user32.dll")] public static extern bool IsWindowEnabled(IntPtr h);
  [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
  [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
}
"@
$p = Get-Process -Name 'SyncLab VS12' | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
$main=$p.MainWindowHandle
$cb=[EB+EnumProc]{ param($h,$l)
  $c=New-Object Text.StringBuilder 128; [EB]::GetClassName($h,$c,128)|Out-Null
  if($c.ToString() -notlike '*BUTTON*'){return $true}
  $t=New-Object Text.StringBuilder 256; [EB]::GetWindowText($h,$t,256)|Out-Null
  $r=New-Object EB+RECT; [EB]::GetWindowRect($h,[ref]$r)|Out-Null
  $st=[int][EB]::SendMessage($h,0xF0,[IntPtr]::Zero,[IntPtr]::Zero)
  Write-Host ("h=0x{0:X} id={1} vis={2} en={3} check={4} rect=({5},{6})-({7},{8}) text='{9}'" -f [int64]$h,[EB]::GetDlgCtrlID($h),[EB]::IsWindowVisible($h),[EB]::IsWindowEnabled($h),$st,$r.Left,$r.Top,$r.Right,$r.Bottom,$t.ToString())
  return $true }
[EB]::EnumChildWindows($main,$cb,[IntPtr]::Zero)|Out-Null
