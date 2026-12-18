param(
  [string]$Log = "$PSScriptRoot\solve_all.log",
  [string[]]$Only = @()
)

$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8

# ================= Win32 =================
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
  [DllImport("user32.dll")] public static extern IntPtr GetParent(IntPtr h);
  [DllImport("user32.dll")] public static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
  [DllImport("user32.dll")] public static extern bool PostMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
  [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
  [DllImport("user32.dll")] public static extern bool IsWindowEnabled(IntPtr h);
  [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
  public const uint WM_GETTEXT=0xD, WM_COMMAND=0x111, WM_CLOSE=0x10;
  public const uint WM_LBUTTONDOWN=0x201, WM_LBUTTONUP=0x202;
  public const uint CB_GETCURSEL=0x147, CB_SETCURSEL=0x14E;
  public const uint BM_GETCHECK=0xF0, BM_SETCHECK=0xF1, BM_CLICK=0xF5;
  public const int MK_LBUTTON=1;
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
  [DllImport("kernel32.dll", SetLastError=true)] public static extern bool CloseHandle(IntPtr h);
}
"@
}

# ================= setup =================
$Strings = @(Get-Content -Path "$PSScriptRoot\strings_ru.txt" -Encoding UTF8)
$NextText = $Strings[0]
$ErrText  = $Strings[1]

$Proc = Get-Process -Name 'SyncLab VS12' | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
if (-not $Proc) { throw 'SyncLab VS12 is not running' }
$script:MainForm = $Proc.MainWindowHandle
$script:AppPid   = $Proc.Id
$script:Base     = [int64]$Proc.MainModule.BaseAddress
$script:HProc    = [MemX]::OpenProcess(0x0410, $false, $script:AppPid)
if ($script:HProc -eq [IntPtr]::Zero) { throw 'OpenProcess failed' }

function Log([string]$m) {
  $ts = (Get-Date).ToString('HH:mm:ss.fff')
  $line = "[$ts] $m"
  Add-Content -Path $Log -Value $line -Encoding UTF8
  Write-Host $line
}

Log "pid=$($script:AppPid) base=0x$('{0:X}' -f $script:Base)"

# ================= memory =================
function ReadInt([int64]$off) {
  $buf = New-Object byte[] 4
  $rd = [IntPtr]::Zero
  if (-not [MemX]::ReadProcessMemory($script:HProc, [IntPtr]($script:Base + $off), $buf, [IntPtr]4, [ref]$rd)) { return $null }
  return [BitConverter]::ToInt32($buf, 0)
}
function ReadInts([int64]$off, [int]$n) {
  $buf = New-Object byte[] ($n * 4)
  $rd = [IntPtr]::Zero
  if (-not [MemX]::ReadProcessMemory($script:HProc, [IntPtr]($script:Base + $off), $buf, [IntPtr]($n * 4), [ref]$rd)) { return $null }
  $r = New-Object 'int[]' $n
  for ($i = 0; $i -lt $n; $i++) { $r[$i] = [BitConverter]::ToInt32($buf, $i * 4) }
  return ,$r
}

# ================= dialogs =================
function GetDialogs {
  $list = New-Object System.Collections.ArrayList
  $cb = [U+EnumProc]{
    param($h, $l)
    if (-not [U]::IsWindowVisible($h)) { return $true }
    $c = New-Object Text.StringBuilder 64
    [U]::GetClassName($h, $c, 64) | Out-Null
    if ($c.ToString() -ne '#32770') { return $true }
    $wp = [uint32]0
    [U]::GetWindowThreadProcessId($h, [ref]$wp) | Out-Null
    if ($wp -ne $script:AppPid) { return $true }
    $t = New-Object Text.StringBuilder 512
    [U]::GetWindowText($h, $t, 512) | Out-Null
    [void]$list.Add([pscustomobject]@{ H=$h; Txt=$t.ToString(); En=[U]::IsWindowEnabled($h) })
    return $true
  }
  [U]::EnumWindows($cb, [IntPtr]::Zero) | Out-Null
  return @($list)
}
function GetDialogButtons($dlg) {
  $btns = New-Object System.Collections.ArrayList
  $cb = [U+EnumProc]{
    param($h, $l)
    $c = New-Object Text.StringBuilder 64
    [U]::GetClassName($h, $c, 64) | Out-Null
    if ($c.ToString() -like '*BUTTON*') {
      $t = New-Object Text.StringBuilder 128
      [U]::GetWindowText($h, $t, 128) | Out-Null
      [void]$btns.Add([pscustomobject]@{ H=$h; Id=[U]::GetDlgCtrlID($h); Txt=$t.ToString() })
    }
    return $true
  }
  [U]::EnumChildWindows($dlg.H, $cb, [IntPtr]::Zero) | Out-Null
  return @($btns)
}
function CloseAllDialogs([int]$maxRounds = 40) {
  $closed = 0
  for ($r = 0; $r -lt $maxRounds; $r++) {
    $dlgs = @(GetDialogs)
    if ($dlgs.Count -eq 0) { break }
    $d = $dlgs | Where-Object { $_.En } | Select-Object -First 1
    if (-not $d) { $d = $dlgs[0] }
    $btns = @(GetDialogButtons $d)
    $b = $btns | Where-Object { $_.Id -eq 1 } | Select-Object -First 1
    if (-not $b) { $b = $btns | Where-Object { $_.Txt -match 'OK|ОК|Да|Yes' } | Select-Object -First 1 }
    if (-not $b) { $b = $btns | Select-Object -First 1 }
    if (-not $b) { break }
    [U]::SendMessage($b.H, [U]::BM_CLICK, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
    $closed++
    Start-Sleep -Milliseconds 90
  }
  return $closed
}
function MainEnabled { return [U]::IsWindowEnabled($script:MainForm) }

# ================= UI scan =================
$script:Vis = @{}
function ScanVisible {
  $script:Vis = @{}
  $cb = [U+EnumProc]{
    param($h, $l)
    if (-not [U]::IsWindowVisible($h)) { return $true }
    $c = New-Object Text.StringBuilder 128
    [U]::GetClassName($h, $c, 128) | Out-Null
    $t = New-Object Text.StringBuilder 256
    [U]::GetWindowText($h, $t, 256) | Out-Null
    $r = New-Object U+RECT
    [U]::GetWindowRect($h, [ref]$r) | Out-Null
    $script:Vis[[string]$h] = [pscustomobject]@{ H = $h; Cls = $c.ToString(); Txt = $t.ToString(); L = $r.Left; T = $r.Top; R = $r.Right; B = $r.Bottom; Id = [U]::GetDlgCtrlID($h) }
    return $true
  }
  [U]::EnumChildWindows($script:MainForm, $cb, [IntPtr]::Zero) | Out-Null
}
function GetTitle {
  $best = $null
  foreach ($c in $script:Vis.Values) {
    if ($c.Cls -like '*STATIC*' -and $c.Txt -ne '') {
      if (-not $best -or $c.T -lt $best.T) { $best = $c }
    }
  }
  if ($best) { return $best.Txt }
  return ''
}
function FindByText([string]$txt) {
  foreach ($c in $script:Vis.Values) { if ($c.Txt -eq $txt) { return $c } }
  return $null
}
function FindMenuStrip {
  foreach ($c in $script:Vis.Values) { if ($c.Txt -eq 'menuStrip1') { return $c } }
  return $null
}
function GetInputs {
  $list = @()
  foreach ($c in $script:Vis.Values) {
    if ($c.Cls -like '*COMBOBOX*' -or $c.Cls -like '*EDIT*') { $list += $c }
  }
  return @($list | Sort-Object T, L)
}
function GetPopup {
  $script:PopupH = [IntPtr]::Zero
  $cb = [U+EnumProc]{
    param($h, $l)
    if (-not [U]::IsWindowVisible($h)) { return $true }
    if ($h -eq $script:MainForm) { return $true }
    $wp = [uint32]0
    [U]::GetWindowThreadProcessId($h, [ref]$wp) | Out-Null
    if ($wp -ne $script:AppPid) { return $true }
    $c = New-Object Text.StringBuilder 128
    [U]::GetClassName($h, $c, 128) | Out-Null
    if ($c.ToString() -like 'WindowsForms10.Window*') { $script:PopupH = $h; return $false }
    return $true
  }
  [U]::EnumWindows($cb, [IntPtr]::Zero) | Out-Null
  return $script:PopupH
}

# ================= input actions =================
function ClickAt($h, [int]$x, [int]$y) {
  $lp = [IntPtr](($y -shl 16) -bor ($x -band 0xFFFF))
  [U]::PostMessage($h, [U]::WM_LBUTTONDOWN, [IntPtr]1, $lp) | Out-Null
  Start-Sleep -Milliseconds 30
  [U]::PostMessage($h, [U]::WM_LBUTTONUP, [IntPtr]0, $lp) | Out-Null
}
function SelectTask([int]$index, [string]$expectedTitle) {
  for ($attempt = 0; $attempt -lt 5; $attempt++) {
    CloseAllDialogs | Out-Null
    Start-Sleep -Milliseconds 120
    ScanVisible
    $ms = FindMenuStrip
    if (-not $ms) { Log 'menuStrip not found'; Start-Sleep -Milliseconds 250; continue }
    ClickAt $ms.H 35 12
    Start-Sleep -Milliseconds 250
    $pop = GetPopup
    if ($pop -eq [IntPtr]::Zero) { Log "popup not found (attempt $attempt)"; Start-Sleep -Milliseconds 250; continue }
    $y = [int](11 + 22.5 * $index)
    ClickAt $pop 100 $y
    Start-Sleep -Milliseconds 400
    ScanVisible
    $titleAfter = GetTitle
    if ($titleAfter -eq $expectedTitle) { return $true }
    Log "select $index failed: got '$titleAfter' (expected '$expectedTitle') attempt $attempt"
    $p2 = GetPopup
    if ($p2 -ne [IntPtr]::Zero) { [U]::PostMessage($p2, [U]::WM_CLOSE, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null }
    Start-Sleep -Milliseconds 250
  }
  return $false
}
function SetComboIdx($cb, [int]$idx) {
  [U]::SendMessage($cb.H, [U]::CB_SETCURSEL, [IntPtr]$idx, [IntPtr]::Zero) | Out-Null
}
function GetComboIdx($cb) {
  return [int][U]::SendMessage($cb.H, [U]::CB_GETCURSEL, [IntPtr]::Zero, [IntPtr]::Zero)
}
function FindSpinner($edit) {
  foreach ($c in $script:Vis.Values) {
    if ($c.Cls -like '*Window*' -and $c.L -ge $edit.R -and $c.L -le ($edit.R + 30) -and $c.T -lt $edit.B -and $c.B -gt $edit.T) { return $c }
  }
  return $null
}
function GetEditInt($edit) {
  $sb = New-Object Text.StringBuilder 64
  [U]::SendMessage($edit.H, [U]::WM_GETTEXT, [IntPtr]64, $sb) | Out-Null
  $s = $sb.ToString().Trim()
  if ($s -eq '' -or $s -eq '-') { return 0 }
  return [int]$s
}
function SpinClick($sp, [bool]$up) {
  $w = $sp.R - $sp.L; $h = $sp.B - $sp.T
  $x = [int]($w / 2)
  $y = if ($up) { [int]($h / 4) } else { [int](3 * $h / 4) }
  $lp = [IntPtr](($y -shl 16) -bor ($x -band 0xFFFF))
  [U]::SendMessage($sp.H, [U]::WM_LBUTTONDOWN, [IntPtr]1, $lp) | Out-Null
  Start-Sleep -Milliseconds 8
  [U]::SendMessage($sp.H, [U]::WM_LBUTTONUP, [IntPtr]0, $lp) | Out-Null
}
function SetUpDown($edit, [int]$target) {
  $sp = FindSpinner $edit
  if (-not $sp) { return $false }
  $cur = GetEditInt $edit
  $g = 0
  while ($cur -ne $target -and $g -lt 120) {
    SpinClick $sp ($cur -lt $target)
    $cur = GetEditInt $edit
    $g++
  }
  return ($cur -eq $target)
}
# The app reads the *managed* CheckBox.Checked. BM_GETCHECK on this control always
# returns 0, but BM_CLICK does toggle the managed value. So we track the managed
# state ourselves: one BM_CLICK only when it differs from the wanted value.
$script:ChkState = $null   # $null = unknown, $true/$false = known
function SetCheckbox([bool]$on) {
  $cb = FindByText $ErrText
  if (-not $cb) { return $false }
  if ($script:ChkState -ne $null -and $script:ChkState -eq $on) { return $true }
  [U]::SendMessage($cb.H, [U]::BM_CLICK, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
  Start-Sleep -Milliseconds 50
  $script:ChkState = $on
  return $true
}
function ClickNext {
  $b = FindByText $NextText
  if (-not $b) { return $false }
  [U]::PostMessage($b.H, [U]::BM_CLICK, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
  return $true
}
function WaitStep([int64]$stepOff, [int]$before, [int]$timeoutMs) {
  $t0 = Get-Date
  while (((Get-Date) - $t0).TotalMilliseconds -lt $timeoutMs) {
    $s = ReadInt $stepOff
    if ($s -ne $before) { return [pscustomobject]@{ changed = $true; step = $s; dialog = $null } }
    $dlgs = @(GetDialogs)
    if ($dlgs.Count -gt 0) {
      $txt = ($dlgs | ForEach-Object { $_.Txt }) -join ' | '
      CloseAllDialogs | Out-Null
      Start-Sleep -Milliseconds 120
      $s2 = ReadInt $stepOff
      return [pscustomobject]@{ changed = ($s2 -ne $before); step = $s2; dialog = $txt }
    }
    Start-Sleep -Milliseconds 25
  }
  $s = ReadInt $stepOff
  return [pscustomobject]@{ changed = ($s -ne $before); step = $s; dialog = $null }
}

# ================= task table =================
$Tasks = @(
  [pscustomobject]@{ Name='Dekker';   Rva=0x30D78; Menu=0; StepOff=4; Set2=@(80,84,88,92,96);              Err=100; Title=2 },
  [pscustomobject]@{ Name='Peterson'; Rva=0x30CF8; Menu=1; StepOff=4; Set2=@(80,84,88,92,96);              Err=100; Title=3 },
  [pscustomobject]@{ Name='Barber1';  Rva=0x30BF0; Menu=2; StepOff=8; Set2=@(72,76,80,84,68);              Err=88;  Title=4 },
  [pscustomobject]@{ Name='Barber2';  Rva=0x30AE8; Menu=3; StepOff=8; Set2=@(72,76,80,84,68);              Err=88;  Title=5 },
  [pscustomobject]@{ Name='Provider'; Rva=0x30948; Menu=4; StepOff=8; Set2=@(108,112,116,120,100,104,124); Err=128; Title=6 },
  [pscustomobject]@{ Name='Readers';  Rva=0x308B0; Menu=5; StepOff=8; Set2=@(84,88,92,96,80,76);           Err=100; Title=7 },
  [pscustomobject]@{ Name='Smokers';  Rva=0x30848; Menu=6; StepOff=8; Set2=@(76,80,84,88,92,96);           Err=100; Title=8 }
)

# ================= run =================
foreach ($t in $Tasks) {
  if ($Only.Count -gt 0 -and ($Only -notcontains $t.Name)) { continue }
  $expectedTitle = $Strings[$t.Title]
  Log "=== $($t.Name) : '$expectedTitle' ==="
  $cl = CloseAllDialogs
  if ($cl -gt 0) { Log "closed $cl leftover dialog(s)" }
  if (-not (SelectTask $t.Menu $expectedTitle)) { Log 'SELECT FAILED'; continue }

  $stepAddr = $t.Rva + $t.StepOff
  $step = ReadInt $stepAddr
  Log "start step=$step"
  if ($step -gt 25) { Log 'already done'; continue }

  $inputs = @(GetInputs)
  $sig = ($inputs | ForEach-Object { $_.Cls.Substring([Math]::Max(0, $_.Cls.Length - 12)) + '@' + $_.T }) -join ', '
  Log "inputs($($inputs.Count)): $sig"
  if ($inputs.Count -ne $t.Set2.Count) { Log "WARN input count $($inputs.Count) != expected $($t.Set2.Count)" }

  $guard = 0
  $rejects = 0
  while ($step -le 25 -and $guard -lt 120) {
    $guard++
    $cl = CloseAllDialogs
    if ($cl -gt 0) { Log "pre-step closed $cl dialog(s)" }
    if (-not (MainEnabled)) { Start-Sleep -Milliseconds 200; CloseAllDialogs | Out-Null }

    $block = ReadInts $t.Rva 36
    if (-not $block) { Log 'READ FAIL'; break }

    $vals = @()
    for ($i = 0; $i -lt $t.Set2.Count -and $i -lt $inputs.Count; $i++) {
      $v = [int]$block[[int]($t.Set2[$i] / 4)]
      $vals += $v
      $ctl = $inputs[$i]
      if ($ctl.Cls -like '*COMBOBOX*') { SetComboIdx $ctl $v } else { SetUpDown $ctl $v | Out-Null }
    }
    $errv = [int]$block[[int]($t.Err / 4)]
    SetCheckbox ($errv -eq 1) | Out-Null

    $bad = @()
    for ($i = 0; $i -lt $t.Set2.Count -and $i -lt $inputs.Count; $i++) {
      $v = [int]$block[[int]($t.Set2[$i] / 4)]
      $ctl = $inputs[$i]
      $got = if ($ctl.Cls -like '*COMBOBOX*') { GetComboIdx $ctl } else { GetEditInt $ctl }
      if ($got -ne $v) { $bad += "f$i($got!=$v)" }
    }
    $badTxt = if ($bad.Count) { ' BAD=' + ($bad -join ';') } else { '' }
    Log (("step {0} -> [{1}] err={2}{3}" -f $step, ($vals -join ','), $errv, $badTxt))

    if (-not (MainEnabled)) { CloseAllDialogs | Out-Null; Start-Sleep -Milliseconds 150 }
    if (-not (ClickNext)) { Log 'NEXT NOT FOUND'; break }
    $r = WaitStep $stepAddr $step 5000

    if ($r.changed) {
      $step = $r.step
      $rejects = 0
      if ($r.dialog) { Log "step advanced (dialog seen: '$($r.dialog)')" }
      Start-Sleep -Milliseconds 100
      if ($step -gt 25) {
        Start-Sleep -Milliseconds 300
        $cl = CloseAllDialogs
        if ($cl -gt 0) { Log "final dialog closed ($cl)" }
        break
      }
    }
    else {
      $rejects++
      $script:ChkState = $null   # we cannot be sure about the checkbox now; retry will toggle
      $dTxt = if ($r.dialog) { $r.dialog } else { '(none)' }
      Log "rejected at step $step (dialog: '$dTxt', attempt $rejects)"
      Start-Sleep -Milliseconds 150
      if ($rejects -ge 8) { Log "too many rejections at step $step"; break }
    }
  }
  Log "$($t.Name) finished at step=$step"
}

# final report
Log '--- final steps ---'
foreach ($t in $Tasks) {
  $s = ReadInt ($t.Rva + $t.StepOff)
  Log "$($t.Name): step=$s"
}
Log 'DONE'
