param([string]$Task = '', [int]$MaxSteps = 40)

# ---------- Win32 ----------
Add-Type @"
using System; using System.Text; using System.Collections.Generic; using System.Runtime.InteropServices;
public class B {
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
  [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
  public const uint WM_GETTEXT=0xD, WM_COMMAND=0x111, WM_LBUTTONDOWN=0x201, WM_LBUTTONUP=0x202;
  public const uint CB_GETCURSEL=0x147, CB_SETCURSEL=0x14E, CB_GETCOUNT=0x146, CB_GETLBTEXT=0x148;
  public const int CBN_SELCHANGE=1, MK_LBUTTON=1, LB_GETCOUNT=0x18B, LB_GETTEXT=0x189;
}
"@

# ---------- Russian strings from code points ----------
$S = @{}
$S.A   = -join @([char]0x0410,[char]0x043A,[char]0x0442,[char]0x0438,[char]0x0432,[char]0x0435,[char]0x043D)
$S.W   = -join @([char]0x041E,[char]0x0436,[char]0x0438,[char]0x0434,[char]0x0430,[char]0x043D,[char]0x0438,[char]0x0435)
$S.C   = -join @([char]0x0412,[char]0x0020,[char]0x041A,[char]0x0421)
$S.NEXT= -join @([char]0x041F,[char]0x0440,[char]0x043E,[char]0x0434,[char]0x043E,[char]0x043B,[char]0x0436,[char]0x0438,[char]0x0442,[char]0x044C)
$S.RST = -join @([char]0x0417,[char]0x0430,[char]0x043D,[char]0x043E,[char]0x0432,[char]0x043E)
$S.UNDO= -join @([char]0x041E,[char]0x0442,[char]0x043A,[char]0x0430,[char]0x0442,[char]0x0438,[char]0x0442,[char]0x044C,[char]0x0020,[char]0x043F,[char]0x043E,[char]0x0441,[char]0x043B,[char]0x0435,[char]0x0434,[char]0x043D,[char]0x044B,[char]0x0438,[char]0x0445,[char]0x0020,[char]0x0434,[char]0x0435,[char]0x0439,[char]0x0441,[char]0x0442,[char]0x0432,[char]0x0438,[char]0x044F)
$S.ERR = -join @([char]0x0414,[char]0x0435,[char]0x0439,[char]0x0441,[char]0x0442,[char]0x0432,[char]0x0438,[char]0x0435,[char]0x0020,[char]0x043E,[char]0x0448,[char]0x0438,[char]0x0431,[char]0x043E,[char]0x0447,[char]0x043D,[char]0x043E)
$S.EVT = -join @([char]0x0422,[char]0x0435,[char]0x043A,[char]0x0443,[char]0x0449,[char]0x0435,[char]0x0435,[char]0x0020,[char]0x0441,[char]0x043E,[char]0x0431,[char]0x044B,[char]0x0442,[char]0x0438,[char]0x0435)
$S.ENT = -join @([char]0x043F,[char]0x044B,[char]0x0442,[char]0x0430,[char]0x0435,[char]0x0442,[char]0x0441,[char]0x044F)
$S.OUT = -join @([char]0x0432,[char]0x044B,[char]0x0445,[char]0x043E,[char]0x0434,[char]0x0438,[char]0x0442)

# ---------- control cache ----------
$script:C = @{}

function Get-App {
    $p = Get-Process -Name 'SyncLab VS12' -ErrorAction Stop | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
    return $p.MainWindowHandle
}

function Scan {
    $script:C = @{}
    $form = Get-App
    $cb = [B+EnumProc]{
        param($h, $l)
        $c = New-Object System.Text.StringBuilder 128
        [B]::GetClassName($h, $c, 128) | Out-Null
        $t = New-Object System.Text.StringBuilder 256
        [B]::GetWindowText($h, $t, 256) | Out-Null
        $r = New-Object B+RECT
        [B]::GetWindowRect($h, [ref]$r) | Out-Null
        $script:C[[string]$h] = [pscustomobject]@{ H=$h; Cls=$c.ToString(); Txt=$t.ToString(); L=$r.Left; T=$r.Top; R=$r.Right; B=$r.Bottom; Id=[B]::GetDlgCtrlID($h) }
        return $true
    }
    [B]::EnumChildWindows($form, $cb, [IntPtr]::Zero) | Out-Null
}

function All { $script:C.Values | Sort-Object L, T }

function ByText($txt) { foreach ($c in $script:C.Values) { if ($c.Txt -eq $txt) { return $c } } return $null }
function ByCls($pat) { $o = @(); foreach ($c in $script:C.Values) { if ($c.Cls -like $pat) { $o += $c } } return $o }
function Statics { return ByCls '*STATIC*' }

function RowLabel($t) { return (Statics | Where-Object { $_.Txt -eq $t } | Select-Object -First 1) }
function RowEdit($t) {
    $l = RowLabel $t; if (-not $l) { return $null }
    foreach ($c in $script:C.Values) { if ($c.Cls -like '*EDIT*' -and $c.L -ge $l.L -and $c.T -lt $l.B -and $c.B -gt $l.T) { return $c } }
    return $null
}
function RowSpin($t) {
    $l = RowLabel $t; $e = RowEdit $t; if (-not $l -or -not $e) { return $null }
    foreach ($c in $script:C.Values) { if ($c.Cls -like '*Window*' -and $c.L -ge $e.R -and $c.L -le $e.R + 30 -and $c.T -lt $e.B -and $c.B -gt $e.T) { return $c } }
    return $null
}
function RowCombo($t) {
    $l = RowLabel $t; if (-not $l) { return $null }
    foreach ($c in $script:C.Values) { if ($c.Cls -like '*COMBOBOX*' -and $c.L -ge $l.L -and $c.T -lt $l.B -and $c.B -gt $l.T) { return $c } }
    return $null
}
function Btn($t) { return (ByCls '*BUTTON*' | Where-Object { $_.Txt -eq $t } | Select-Object -First 1) }

function GetNum($t) {
    $e = RowEdit $t; if (-not $e) { return $null }
    $sb = New-Object System.Text.StringBuilder 64
    [B]::SendMessage($e.H, [B]::WM_GETTEXT, [IntPtr]64, $sb) | Out-Null
    $v = $sb.ToString().Trim()
    if ($v -eq '') { return $null }
    return [int]$v
}

function SpinClick($sp, [bool]$up) {
    $w = $sp.R - $sp.L; $h = $sp.B - $sp.T
    $x = [int]($w / 2); $y = if ($up) { [int]($h / 4) } else { [int](3 * $h / 4) }
    $lp = [IntPtr](($y -shl 16) -bor ($x -band 0xFFFF))
    [B]::SendMessage($sp.H, [B]::WM_LBUTTONDOWN, [IntPtr][B]::MK_LBUTTON, $lp) | Out-Null
    Start-Sleep -Milliseconds 30
    [B]::SendMessage($sp.H, [B]::WM_LBUTTONUP, [IntPtr]::Zero, $lp) | Out-Null
    Start-Sleep -Milliseconds 30
}

function SetNum($t, [int]$value) {
    $sp = RowSpin $t; if (-not $sp) { return $null }
    $cur = GetNum $t; if ($null -eq $cur) { $cur = 0 }
    $g = 0
    while ($cur -ne $value -and $g -lt 60) {
        $step = if ($cur -lt $value) { 1 } else { -1 }
        $n = [math]::Abs($value - $cur)
        if ($n -gt 10) { $n = 10 }
        for ($i = 0; $i -lt $n; $i++) { SpinClick $sp ($step -gt 0) }
        Start-Sleep -Milliseconds 60
        $cur = GetNum $t; if ($null -eq $cur) { break }
        $g++
    }
    return $cur
}

function ComboItems($cb) {
    $o = @(); $n = [int64][B]::SendMessage($cb.H, [B]::CB_GETCOUNT, [IntPtr]::Zero, [IntPtr]::Zero)
    for ($i = 0; $i -lt $n; $i++) { $sb = New-Object System.Text.StringBuilder 256; [B]::SendMessage($cb.H, [B]::CB_GETLBTEXT, [IntPtr]$i, $sb) | Out-Null; $o += $sb.ToString() }
    return $o
}
function ComboSel($cb) {
    if (-not $cb) { return $null }
    $i = [int64][B]::SendMessage($cb.H, [B]::CB_GETCURSEL, [IntPtr]::Zero, [IntPtr]::Zero)
    if ($i -lt 0) { return $null }
    $it = ComboItems $cb
    if ($i -lt $it.Count) { return $it[$i] }
    return $null
}
function SetCombo($cb, $txt) {
    if (-not $cb) { return $false }
    $it = ComboItems $cb; $i = [array]::IndexOf($it, $txt)
    if ($i -lt 0) { return $false }
    [B]::SendMessage($cb.H, [B]::CB_SETCURSEL, [IntPtr]$i, [IntPtr]::Zero) | Out-Null
    $p = [B]::GetParent($cb.H)
    $wp = [IntPtr](([B]::CBN_SELCHANGE -shl 16) -bor ($cb.Id -band 0xFFFF))
    [B]::SendMessage($p, [B]::WM_COMMAND, $wp, $cb.H) | Out-Null
    return $true
}

function ClickCtl($c) {
    if (-not $c) { return $false }
    [B]::PostMessage($c.H, 0x00F5, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
    return $true
}

function ErrFlag([bool]$on) {
    $cb = Btn $S.ERR; if (-not $cb) { return }
    $st = [int][B]::SendMessage($cb.H, 0x00F0, [IntPtr]::Zero, [IntPtr]::Zero)
    if (([bool]$on -and $st -eq 0) -or (-not $on -and $st -ne 0)) {
        [B]::SendMessage($cb.H, 0x00F5, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
        Start-Sleep -Milliseconds 80
    }
}

function LiveText($c) {
    $sb = New-Object System.Text.StringBuilder 512
    [B]::SendMessage($c.H, [B]::WM_GETTEXT, [IntPtr]512, $sb) | Out-Null
    return $sb.ToString()
}

function GetEvent {
    $cap = RowLabel $S.EVT; if (-not $cap) { return $null }
    $best = $null; $bd = 1e9
    foreach ($c in (Statics)) {
        if ($c.L -ge $cap.L -and $c.T -ge $cap.B -and $c.T -le $cap.B + 60) {
            $d = $c.T - $cap.B; if ($d -lt $bd) { $bd = $d; $best = $c }
        }
    }
    if ($best) {
        $t = LiveText $best
        if ($t) { return $t }
        foreach ($c in (Statics)) {
            if ($c.L -ge $cap.L -and $c.T -ge $cap.B -and $c.T -le $cap.B + 60) {
                $t = LiveText $c
                if ($t) { return $t }
            }
        }
    }
    return $null
}

function ListEvents {
    $lb = ByCls '*LISTBOX*' | Select-Object -First 1; if (-not $lb) { return @() }
    $o = @(); $n = [int][B]::SendMessage($lb.H, [B]::LB_GETCOUNT, [IntPtr]::Zero, [IntPtr]::Zero)
    for ($i = 0; $i -lt $n; $i++) { $sb = New-Object System.Text.StringBuilder 512; [B]::SendMessage($lb.H, [B]::LB_GETTEXT, [IntPtr]$i, $sb) | Out-Null; $o += $sb.ToString() }
    return $o
}

function GetDialog {
    $script:DLG = $null
    $myPid = (Get-Process -Name 'SyncLab VS12' | Select-Object -First 1).Id
    $cb = [B+EnumProc]{
        param($h, $l)
        $c = New-Object System.Text.StringBuilder 64
        [B]::GetClassName($h, $c, 64) | Out-Null
        if ($c.ToString() -eq '#32770') {
            $wp = [uint32]0
            [B]::GetWindowThreadProcessId($h, [ref]$wp) | Out-Null
            if ($wp -eq $myPid) {
                $sb = New-Object System.Text.StringBuilder 512
                [B]::SendMessage($h, [B]::WM_GETTEXT, [IntPtr]512, $sb) | Out-Null
                $script:DLG = [pscustomobject]@{ H=$h; Text=$sb.ToString() }
                return $false
            }
        }
        return $true
    }
    [B]::EnumWindows($cb, [IntPtr]::Zero) | Out-Null
    return $script:DLG
}
function CloseDialog {
    $d = GetDialog
    if ($d) { [B]::PostMessage($d.H, 0x0010, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null; Start-Sleep -Milliseconds 200; return $true }
    return $false
}

function Restart-App {
    Get-Process -Name 'SyncLab VS12' -ErrorAction SilentlyContinue | Stop-Process -Force
    Start-Sleep -Milliseconds 800
    $exe = "C:\Users\Vlod\Documents\Vyatka State University\3_year\OS_5\lab3\syn_pr\SyncLab VS12.exe"
    Start-Process $exe
    for ($i = 0; $i -lt 40; $i++) {
        Start-Sleep -Milliseconds 250
        $p = Get-Process -Name 'SyncLab VS12' -ErrorAction SilentlyContinue | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
        if ($p) { Start-Sleep -Milliseconds 600; return $true }
    }
    return $false
}

function Log($m) {
    $ts = (Get-Date).ToString('HH:mm:ss')
    Add-Content -Path $script:LogPath -Value ("[$ts] $m") -Encoding UTF8
}

# ---------- run loop ----------
$script:LogPath = if ($env:SYNLOG) { $env:SYNLOG } else { "C:\Users\Vlod\Documents\Vyatka State University\3_year\OS_5\lab3\tools\log.txt" }

function Step-Try($cand, $labels) {
    $before = (ListEvents).Count
    $evBefore = GetEvent
    if ($cand.err) { ErrFlag $true } else { ErrFlag $false }
    foreach ($p in $cand.nums.GetEnumerator()) { SetNum $p.Key $p.Value | Out-Null }
    foreach ($p in $cand.combos.GetEnumerator()) { SetCombo (RowCombo $p.Key) $p.Value | Out-Null }
    $rb = @()
    foreach ($p in $cand.nums.GetEnumerator()) { $rb += ($p.Key + '=' + (GetNum $p.Key)) }
    foreach ($p in $cand.combos.GetEnumerator()) { $rb += ($p.Key + '=' + (ComboSel (RowCombo $p.Key))) }
    $rb += ('err=' + [int][B]::SendMessage((Btn $S.ERR).H, 0x00F0, [IntPtr]::Zero, [IntPtr]::Zero))
    $script:Readback = ($rb -join ' ')
    ClickCtl (Btn $S.NEXT) | Out-Null
    Start-Sleep -Milliseconds 400
    $d = GetDialog
    if ($d) { $script:DlgText = $d.Text; CloseDialog | Out-Null; return $false }
    $after = (ListEvents).Count
    if ($after -le $before -and (GetEvent) -eq $evBefore) { return $false }
    return $true
}
