$ErrorActionPreference='Stop'
[Console]::OutputEncoding=[Text.Encoding]::UTF8
Add-Type @"
using System;
using System.Text;
using System.Runtime.InteropServices;
public class Ck {
  [DllImport("user32.dll")] public static extern bool EnumWindows(EnumProc cb, IntPtr l);
  [DllImport("user32.dll")] public static extern bool EnumChildWindows(IntPtr h, EnumProc cb, IntPtr l);
  public delegate bool EnumProc(IntPtr h, IntPtr l);
  [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetClassName(IntPtr h, StringBuilder s, int m);
  [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetWindowText(IntPtr h, StringBuilder s, int m);
  [DllImport("user32.dll")] public static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
  [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
  [DllImport("user32.dll")] public static extern bool IsWindowEnabled(IntPtr h);
  [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
  public const uint BM_GETCHECK=0xF0, BM_CLICK=0xF5;
}
"@
$ErrText = @(Get-Content -Path "$PSScriptRoot\strings_ru.txt" -Encoding UTF8)[1]
$p = Get-Process -Name 'SyncLab VS12' | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
$appPid=$p.Id; $main=$p.MainWindowHandle
# close dialogs
$cb=[Ck+EnumProc]{ param($h,$l)
  if(-not [Ck]::IsWindowVisible($h)){return $true}
  $c=New-Object Text.StringBuilder 64; [Ck]::GetClassName($h,$c,64)|Out-Null
  if($c.ToString() -ne '#32770'){return $true}
  $wp=[uint32]0; [Ck]::GetWindowThreadProcessId($h,[ref]$wp)|Out-Null
  if($wp -ne $appPid){return $true}
  $b=[Ck+EnumProc]{ param($bh,$bl)
    $bc=New-Object Text.StringBuilder 64; [Ck]::GetClassName($bh,$bc,64)|Out-Null
    if($bc.ToString() -like '*BUTTON*'){ [Ck]::SendMessage($bh,[Ck]::BM_CLICK,[IntPtr]::Zero,[IntPtr]::Zero)|Out-Null; return $false }
    return $true }
  [Ck]::EnumChildWindows($h,$b,[IntPtr]::Zero)|Out-Null
  return $true }
[Ck]::EnumWindows($cb,[IntPtr]::Zero)|Out-Null
Start-Sleep -Milliseconds 200
$chk=$null
$cb2=[Ck+EnumProc]{ param($h,$l)
  if(-not [Ck]::IsWindowVisible($h)){return $true}
  $t=New-Object Text.StringBuilder 128; [Ck]::GetWindowText($h,$t,128)|Out-Null
  if($t.ToString() -eq $ErrText){ $script:chk=$h; return $false }
  return $true }
[Ck]::EnumChildWindows($main,$cb2,[IntPtr]::Zero)|Out-Null
$chk=$script:chk
Write-Host ("checkbox h=0x{0:X} enabled={1}" -f [int64]$chk, [Ck]::IsWindowEnabled($chk))
$lp=[IntPtr]((10 -shl 16) -bor 10)
for($i=0;$i -lt 5;$i++){
  $st=[int][Ck]::SendMessage($chk,[Ck]::BM_GETCHECK,[IntPtr]::Zero,[IntPtr]::Zero)
  Write-Host ("before real click {0}: check={1}" -f $i,$st)
  [Ck]::SendMessage($chk,0x201,[IntPtr]1,$lp)|Out-Null
  Start-Sleep -Milliseconds 30
  [Ck]::SendMessage($chk,0x202,[IntPtr]0,$lp)|Out-Null
  Start-Sleep -Milliseconds 120
  $st2=[int][Ck]::SendMessage($chk,[Ck]::BM_GETCHECK,[IntPtr]::Zero,[IntPtr]::Zero)
  Write-Host ("after  real click {0}: check={1}" -f $i,$st2)
}
