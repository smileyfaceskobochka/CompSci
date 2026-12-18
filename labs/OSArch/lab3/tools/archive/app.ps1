Add-Type @"
using System;
using System.Text;
using System.Collections.Generic;
using System.Runtime.InteropServices;
public class A {
    [DllImport("user32.dll")] public static extern bool EnumChildWindows(IntPtr h, EnumProc cb, IntPtr l);
    [DllImport("user32.dll")] public static extern bool EnumWindows(EnumProc cb, IntPtr l);
    [DllImport("user32.dll")] public static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
    public delegate bool EnumProc(IntPtr hWnd, IntPtr lParam);
    [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetClassName(IntPtr h, StringBuilder s, int m);
    [DllImport("user32.dll", CharSet=CharSet.Auto)] public static extern int GetWindowText(IntPtr h, StringBuilder s, int m);
    [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr h, out RECT r);
    [DllImport("user32.dll")] public static extern int GetDlgCtrlID(IntPtr h);
    [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
    [DllImport("user32.dll", SetLastError=true)] public static extern IntPtr SendMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
    [DllImport("user32.dll", SetLastError=true, CharSet=CharSet.Auto)] public static extern IntPtr SendMessage(IntPtr h, uint m, IntPtr w, StringBuilder l);
    [DllImport("user32.dll")] public static extern IntPtr GetParent(IntPtr h);
    [DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr h);
    [DllImport("user32.dll")] public static extern bool PostMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
    [DllImport("user32.dll")] public static extern bool SetCursorPos(int x, int y);
    [DllImport("user32.dll")] public static extern void mouse_event(uint f, uint dx, uint dy, uint d, IntPtr e);
    [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
    public const uint WM_SETTEXT=0xC, WM_COMMAND=0x111, WM_LBUTTONDOWN=0x201, WM_LBUTTONUP=0x202, WM_LBUTTONDBLCLK=0x203;
    public const uint CB_GETCURSEL=0x147, CB_SETCURSEL=0x14E, CB_GETCOUNT=0x146, CB_GETLBTEXT=0x148, CB_GETLBTEXTLEN=0x149;
    public const int CBN_SELCHANGE=1, MK_LBUTTON=1;
}
"@

$script:Ctrls = $null

function Get-Form {
    $p = Get-Process -Name 'SyncLab VS12' -ErrorAction Stop | Where-Object { $_.MainWindowTitle } | Select-Object -First 1
    return $p.MainWindowHandle
}

function Get-Ctrls {
    $form = Get-Form
    $list = New-Object System.Collections.ArrayList
    $cb = [A+EnumProc]{
        param($h, $l)
        $c = New-Object System.Text.StringBuilder 128
        [A]::GetClassName($h, $c, 128) | Out-Null
        $t = New-Object System.Text.StringBuilder 256
        [A]::GetWindowText($h, $t, 256) | Out-Null
        $r = New-Object A+RECT
        [A]::GetWindowRect($h, [ref]$r) | Out-Null
        [void]$list.Add([pscustomobject]@{ H=$h; Cls=$c.ToString(); Txt=$t.ToString(); Id=[A]::GetDlgCtrlID($h); L=$r.Left; T=$r.Top; R=$r.Right; B=$r.Bottom })
        return $true
    }
    [A]::EnumChildWindows($form, $cb, [IntPtr]::Zero) | Out-Null
    $script:Ctrls = $list
    return $list
}

function Refresh { $null = Get-Ctrls }

function F-ByText($text) {
    foreach ($c in $script:Ctrls) { if ($c.Txt -eq $text) { return $c } }
    return $null
}

function F-ByClass($cls) {
    $out = @()
    foreach ($c in $script:Ctrls) { if ($c.Cls -like $cls) { $out += $c } }
    return $out
}

function F-Static($text) {
    foreach ($c in $script:Ctrls) { if ($c.Cls -like '*STATIC*' -and $c.Txt -eq $text) { return $c } }
    return $null
}

function F-Button($text) {
    foreach ($c in $script:Ctrls) { if ($c.Cls -like '*BUTTON*' -and $c.Txt -eq $text) { return $c } }
    return $null
}

function Row-Edit($labelText) {
    $l = F-Static $labelText
    if (-not $l) { return $null }
    foreach ($c in $script:Ctrls) {
        if ($c.Cls -like '*EDIT*' -and $c.L -ge $l.L -and $c.T -lt $l.B -and $c.B -gt $l.T) { return $c }
    }
    return $null
}

function Row-Spin($labelText) {
    $l = F-Static $labelText
    $e = Row-Edit $labelText
    if (-not $l -or -not $e) { return $null }
    foreach ($c in $script:Ctrls) {
        if ($c.Cls -like '*Window*' -and $c.L -ge $e.R -and $c.L -le $e.R + 25 -and $c.T -lt $e.B -and $c.B -gt $e.T) { return $c }
    }
    return $null
}

function Row-Combo($labelText) {
    $l = F-Static $labelText
    if (-not $l) { return $null }
    foreach ($c in $script:Ctrls) {
        if ($c.Cls -like '*COMBOBOX*' -and $c.L -ge $l.L -and $c.T -lt $l.B -and $c.B -gt $l.T) { return $c }
    }
    return $null
}

function Get-Text($ctrl) { return $ctrl.Txt }

function Get-Num($labelText) {
    $e = Row-Edit $labelText
    if (-not $e) { return $null }
    $sb = New-Object System.Text.StringBuilder 64
    [A]::SendMessage($e.H, 0x000D, [IntPtr]64, $sb) | Out-Null
    $t = $sb.ToString().Trim()
    if ($t -eq '') { return $null }
    return [int]$t
}

function Spin-Click($ctrl, [bool]$up) {
    if (-not $ctrl) { throw 'no spin control' }
    $w = $ctrl.R - $ctrl.L; $h = $ctrl.B - $ctrl.T
    $x = [int]($w / 2); $y = if ($up) { [int]($h / 4) } else { [int](3 * $h / 4) }
    $lp = [IntPtr](($y -shl 16) -bor ($x -band 0xFFFF))
    [A]::SendMessage($ctrl.H, [A]::WM_LBUTTONDOWN, [IntPtr][A]::MK_LBUTTON, $lp) | Out-Null
    Start-Sleep -Milliseconds 30
    [A]::SendMessage($ctrl.H, [A]::WM_LBUTTONUP, [IntPtr]::Zero, $lp) | Out-Null
    Start-Sleep -Milliseconds 120
    Refresh
}

function Set-Num($labelText, $value) {
    $e = Row-Edit $labelText
    $s = Row-Spin $labelText
    if (-not $e -or -not $s) { throw "no numeric control for '$labelText'" }
    $cur = Get-Num $labelText
    $guard = 0
    while ($cur -ne $value -and $guard -lt 100) {
        Spin-Click $s ($cur -lt $value)
        $cur = Get-Num $labelText
        $guard++
    }
    return $cur
}

function Get-ComboItems($combo) {
    $out = @()
    $n = [int64][A]::SendMessage($combo.H, [A]::CB_GETCOUNT, [IntPtr]::Zero, [IntPtr]::Zero)
    for ($i = 0; $i -lt $n; $i++) {
        $sb = New-Object System.Text.StringBuilder 256
        [A]::SendMessage($combo.H, [A]::CB_GETLBTEXT, [IntPtr]$i, $sb) | Out-Null
        $out += $sb.ToString()
    }
    return $out
}

function Get-ComboSel($combo) {
    $i = [int64][A]::SendMessage($combo.H, [A]::CB_GETCURSEL, [IntPtr]::Zero, [IntPtr]::Zero)
    if ($i -lt 0) { return $null }
    $items = Get-ComboItems $combo
    return $items[$i]
}

function Set-Combo($combo, $itemText) {
    $items = Get-ComboItems $combo
    $idx = [array]::IndexOf($items, $itemText)
    if ($idx -lt 0) { throw "combo item '$itemText' not found" }
    [A]::SendMessage($combo.H, [A]::CB_SETCURSEL, [IntPtr]$idx, [IntPtr]::Zero) | Out-Null
    $parent = [A]::GetParent($combo.H)
    $wparam = [IntPtr](([A]::CBN_SELCHANGE -shl 16) -bor ($combo.Id -band 0xFFFF))
    [A]::SendMessage($parent, [A]::WM_COMMAND, $wparam, $combo.H) | Out-Null
    Start-Sleep -Milliseconds 120
    return $idx
}

function Click-Ctrl($ctrl) {
    if (-not $ctrl) { throw 'null control' }
    $w = $ctrl.R - $ctrl.L; $h = $ctrl.B - $ctrl.T
    $x = [int]($w / 2); $y = [int]($h / 2)
    $lp = [IntPtr](($y -shl 16) -bor ($x -band 0xFFFF))
    [A]::SendMessage($ctrl.H, [A]::WM_LBUTTONDOWN, [IntPtr][A]::MK_LBUTTON, $lp) | Out-Null
    Start-Sleep -Milliseconds 40
    [A]::SendMessage($ctrl.H, [A]::WM_LBUTTONUP, [IntPtr]::Zero, $lp) | Out-Null
    Start-Sleep -Milliseconds 300
}

function Get-Event {
    $cap = F-Static 'Текущее событие'
    if (-not $cap) { return $null }
    $best = $null; $bd = 1e9
    foreach ($c in $script:Ctrls) {
        if ($c.Cls -like '*STATIC*' -and $c.Txt -and $c.L -ge $cap.L -and $c.T -ge $cap.B -and $c.T -le $cap.B + 60) {
            $d = $c.T - $cap.B
            if ($d -lt $bd) { $bd = $d; $best = $c }
        }
    }
    if ($best) { return $best.Txt }
    return $null
}

function Get-ListEvents {
    $lb = $null
    foreach ($c in $script:Ctrls) { if ($c.Cls -like '*LISTBOX*') { $lb = $c; break } }
    if (-not $lb) { return @() }
    $out = @()
    $n = [int][A]::SendMessage($lb.H, 0x018B, [IntPtr]::Zero, [IntPtr]::Zero)
    for ($i = 0; $i -lt $n; $i++) {
        $sb = New-Object System.Text.StringBuilder 512
        [A]::SendMessage($lb.H, 0x0189, [IntPtr]$i, $sb) | Out-Null
        $out += $sb.ToString()
    }
    return $out
}

function Get-Title {
    $best = $null; $bw = 0
    foreach ($c in $script:Ctrls) {
        if ($c.Cls -like '*STATIC*' -and $c.Txt) {
            $w = $c.R - $c.L
            if ($w -gt $bw -and $c.T -gt 250 -and $c.T -lt 350) { $bw = $w; $best = $c }
        }
    }
    if ($best) { return $best.Txt }
    return ''
}

function Get-Status {
    try {
        Add-Type -AssemblyName UIAutomationClient
        Add-Type -AssemblyName UIAutomationTypes
        $AE = [System.Windows.Automation.AutomationElement]
        $root = $AE::RootElement
        $kids = $root.FindAll([System.Windows.Automation.TreeScope]::Children, [System.Windows.Automation.Condition]::TrueCondition)
        foreach ($w in $kids) {
            try {
                if ($w.Current.ClassName -like 'WindowsForms10.Window*') {
                    $all = $w.FindAll([System.Windows.Automation.TreeScope]::Descendants, [System.Windows.Automation.Condition]::TrueCondition)
                    foreach ($e in $all) {
                        try {
                            $n = $e.Current.Name
                            if ($n -and $n.StartsWith([char]0x0427)) { return $n }
                        } catch {}
                    }
                }
            } catch {}
        }
    } catch {}
    return $null
}

function Set-ErrFlag([bool]$on) {
    $cb = F-Button 'Действие ошибочно'
    if (-not $cb) { return $null }
    $state = [int][A]::SendMessage($cb.H, 0x00F0, [IntPtr]::Zero, [IntPtr]::Zero)
    if ([bool]$on -and $state -eq 0) {
        [A]::SendMessage($cb.H, 0x00F5, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
        Start-Sleep -Milliseconds 200
    } elseif (-not $on -and $state -ne 0) {
        [A]::SendMessage($cb.H, 0x00F5, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
        Start-Sleep -Milliseconds 200
    }
    return [int][A]::SendMessage($cb.H, 0x00F0, [IntPtr]::Zero, [IntPtr]::Zero)
}

function Get-Dialog {
    $res = $null
    $script:DialogInfo = $null
    $myPid = (Get-Process -Name 'SyncLab VS12' | Select-Object -First 1).Id
    $cb = [A+EnumProc]{
        param($h, $l)
        $c = New-Object System.Text.StringBuilder 128
        [A]::GetClassName($h, $c, 128) | Out-Null
        if ($c.ToString() -eq '#32770') {
            $wpid = [uint32]0
            [A]::GetWindowThreadProcessId($h, [ref]$wpid) | Out-Null
            if ($wpid -eq $myPid) {
            $t = New-Object System.Text.StringBuilder 256
            [A]::GetWindowText($h, $t, 256) | Out-Null
            $sb = New-Object System.Text.StringBuilder 512
            [A]::SendMessage($h, 0x000D, [IntPtr]512, $sb) | Out-Null
            $kids = New-Object System.Collections.ArrayList
            $cb2 = [A+EnumProc]{
                param($h2, $l2)
                $c2 = New-Object System.Text.StringBuilder 128
                [A]::GetClassName($h2, $c2, 128) | Out-Null
                $t2 = New-Object System.Text.StringBuilder 256
                [A]::SendMessage($h2, 0x000D, [IntPtr]256, $t2) | Out-Null
                [void]$kids.Add(($c2.ToString() + ':' + $t2.ToString()))
                return $true
            }
            [A]::EnumChildWindows($h, $cb2, [IntPtr]::Zero) | Out-Null
            $script:DialogInfo = [pscustomobject]@{ H = $h; Title = $t.ToString(); Text = (($kids | Where-Object { $_ -notlike 'Button:*' }) -join ' / ') }
            return $false
            }
            return $true
        }
        return $true
    }
    $script:DialogInfo = $null
    [A]::EnumWindows($cb, [IntPtr]::Zero) | Out-Null
    return $script:DialogInfo
}

function Dismiss-Dialog {
    $d = Get-Dialog
    if ($d) {
        [A]::PostMessage($d.H, 0x0010, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
        Start-Sleep -Milliseconds 300
        return $true
    }
    return $false
}
