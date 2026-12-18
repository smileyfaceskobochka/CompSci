$ErrorActionPreference='Stop'
[Console]::OutputEncoding=[Text.Encoding]::UTF8
$ErrText = @(Get-Content -Path "$PSScriptRoot\strings_ru.txt" -Encoding UTF8)[1]
Add-Type @"
using System;
using System.Text;
using System.Runtime.InteropServices;
public class RC {
  [DllImport("user32.dll")] public static extern bool EnumChildWindows(IntPtr h, EnumProc cb, IntPtr l);
  public delegate bool EnumProc(IntPtr h, IntPtr l);
  [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetWindowText(IntPtr h, StringBuilder s, int m);
  [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr h, out RECT r);
  [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
  [DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr h);
  [DllImport("user32.dll")] public static extern bool SetCursorPos(int x, int y);
  [DllImport("user32.dll")] public static extern bool GetCursorPos(out POINT p);
  [DllImport("user32.dll")] public static extern void mouse_event(uint f, int dx, int dy, uint d, IntPtr e);
  [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
  [StructLayout(LayoutKind.Sequential)] public struct POINT { public int X, Y; }
  public const uint LDOWN=0x2, LUP=0x4;
}
"@
$p = Get-Process -Name 'SyncLab VS12' | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
$main=$p.MainWindowHandle
$script:chk=[IntPtr]::Zero
$cb=[RC+EnumProc]{ param($h,$l)
  $t=New-Object Text.StringBuilder 256; [RC]::GetWindowText($h,$t,256)|Out-Null
  if($t.ToString() -eq $ErrText){ $script:chk=$h; return $false }
  return $true }
[RC]::EnumChildWindows($main,$cb,[IntPtr]::Zero)|Out-Null
$chk=$script:chk
$r=New-Object RC+RECT; [RC]::GetWindowRect($chk,[ref]$r)|Out-Null
$cx=[int](($r.Left+$r.Right)/2); $cy=[int](($r.Top+$r.Bottom)/2)
$old=New-Object RC+POINT; [RC]::GetCursorPos([ref]$old)|Out-Null
Write-Host ("checkbox rect=({0},{1})-({2},{3}) center=({4},{5}) cursor was ({6},{7})" -f $r.Left,$r.Top,$r.Right,$r.Bottom,$cx,$cy,$old.X,$old.Y)
[RC]::SetForegroundWindow($main)|Out-Null
Start-Sleep -Milliseconds 200
for($i=0;$i -lt 4;$i++){
  $st=[int][RC]::SendMessage($chk,0xF0,[IntPtr]::Zero,[IntPtr]::Zero)
  Write-Host ("before real {0}: BM_GETCHECK={1}" -f $i,$st)
  [RC]::SetCursorPos($cx,$cy)|Out-Null
  Start-Sleep -Milliseconds 60
  [RC]::mouse_event([RC]::LDOWN,0,0,0,[IntPtr]::Zero)
  Start-Sleep -Milliseconds 40
  [RC]::mouse_event([RC]::LUP,0,0,0,[IntPtr]::Zero)
  Start-Sleep -Milliseconds 150
  $st2=[int][RC]::SendMessage($chk,0xF0,[IntPtr]::Zero,[IntPtr]::Zero)
  Write-Host ("after  real {0}: BM_GETCHECK={1}" -f $i,$st2)
}
[RC]::SetCursorPos($old.X,$old.Y)|Out-Null
