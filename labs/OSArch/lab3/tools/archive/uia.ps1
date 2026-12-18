Add-Type -AssemblyName UIAutomationClient
Add-Type -AssemblyName UIAutomationTypes

$script:AE   = [System.Windows.Automation.AutomationElement]
$script:TS   = [System.Windows.Automation.TreeScope]
$script:COND = [System.Windows.Automation.Condition]
$script:App  = $null

function Get-App {
    $root = $AE::RootElement
    $kids = $root.FindAll($TS::Children, $COND::TrueCondition)
    foreach ($w in $kids) {
        try {
            if ($w.Current.ClassName -like 'WindowsForms10.Window*') { $script:App = $w; return $w }
        } catch {}
    }
    throw 'App window not found'
}

function Get-All($el, [int]$depth = 0) {
    $res = New-Object System.Collections.ArrayList
    [void]$res.Add($el)
    if ($depth -lt 8) {
        $kids = $el.FindAll($TS::Children, $COND::TrueCondition)
        foreach ($k in $kids) { foreach ($x in (Get-All $k ($depth + 1))) { [void]$res.Add($x) } }
    }
    return $res
}

function Find-ByName($name, $exact = $true) {
    foreach ($e in (Get-All $script:App)) {
        try {
            $n = $e.Current.Name
            if ($exact) { if ($n -eq $name) { return $e } } else { if ($n -like "*$name*") { return $e } }
        } catch {}
    }
    return $null
}

function Find-ByClass($cls, $index = 0) {
    $i = 0
    foreach ($e in (Get-All $script:App)) {
        try {
            if ($e.Current.ClassName -eq $cls) {
                if ($i -eq $index) { return $e }
                $i++
            }
        } catch {}
    }
    return $null
}

function Get-Value($el) {
    try {
        $vp = $el.GetCurrentPattern([System.Windows.Automation.ValuePattern]::Pattern)
        return $vp.Current.Value
    } catch {}
    return $null
}

function Set-Value($el, $value) {
    $vp = $el.GetCurrentPattern([System.Windows.Automation.ValuePattern]::Pattern)
    $vp.SetValue([string]$value)
    Start-Sleep -Milliseconds 80
}

function Get-NumericEdit($pane) {
    foreach ($e in (Get-All $pane)) {
        try { if ($e.Current.ClassName -like '*EDIT*') { return $e } } catch {}
    }
    return $null
}

function Click-ByName($name) {
    $el = Find-ByName $name
    if (-not $el) { throw "no element '$name'" }
    try {
        $ip = $el.GetCurrentPattern([System.Windows.Automation.InvokePattern]::Pattern)
        $ip.Invoke()
    } catch {
        $el.SetFocus()
    }
    Start-Sleep -Milliseconds 200
}

function Set-ComboItem($combo, $itemName) {
    try {
        $ec = $combo.GetCurrentPattern([System.Windows.Automation.ExpandCollapsePattern]::Pattern)
        $ec.Expand()
    } catch {}
    Start-Sleep -Milliseconds 250
    $found = $null
    foreach ($e in (Get-All $script:App)) {
        try {
            if ($e.Current.ControlType.ProgrammaticName -match 'ListItem' -and $e.Current.Name -eq $itemName) { $found = $e; break }
        } catch {}
    }
    if (-not $found) { throw "combo item '$itemName' not found" }
    try {
        $si = $found.GetCurrentPattern([System.Windows.Automation.SelectionItemPattern]::Pattern)
        $si.Select()
    } catch { $found.SetFocus() }
    Start-Sleep -Milliseconds 150
    try {
        $ec = $combo.GetCurrentPattern([System.Windows.Automation.ExpandCollapsePattern]::Pattern)
        $ec.Collapse()
    } catch {}
    Start-Sleep -Milliseconds 100
}

function Get-ComboSelection($combo) {
    try {
        $sp = $combo.GetCurrentPattern([System.Windows.Automation.SelectionPattern]::Pattern)
        $sel = $sp.Current.GetSelection()
        if ($sel.Count -gt 0) { return $sel[0].Current.Name }
    } catch {}
    return $null
}

function Get-ComboItems($combo) {
    $out = @()
    try {
        $ec = $combo.GetCurrentPattern([System.Windows.Automation.ExpandCollapsePattern]::Pattern)
        $ec.Expand(); Start-Sleep -Milliseconds 300
        $root = $AE::RootElement
        $kids = $root.FindAll($TS::Children, $COND::TrueCondition)
        foreach ($k in $kids) {
            try {
                if ($k.Current.ClassName -like '*LISTBOX*' -or $k.Current.ClassName -eq 'ComboBox') {
                    foreach ($e in (Get-All $k)) {
                        try { if ($e.Current.ControlType.ProgrammaticName -match 'ListItem') { $out += $e.Current.Name } } catch {}
                    }
                }
            } catch {}
        }
        if ($out.Count -eq 0) {
            foreach ($e in (Get-All $script:App)) {
                try { if ($e.Current.ControlType.ProgrammaticName -match 'ListItem') { $out += $e.Current.Name } } catch {}
            }
        }
        $ec.Collapse(); Start-Sleep -Milliseconds 150
    } catch {}
    return $out
}

function Get-ListItems($listbox) {
    $out = @()
    foreach ($e in (Get-All $listbox)) {
        try {
            if ($e.Current.ControlType.ProgrammaticName -match 'ListItem') { $out += $e.Current.Name }
        } catch {}
    }
    return $out
}

function Get-Parent($el) {
    $w = [System.Windows.Automation.TreeWalker]::ControlViewWalker
    try { return $w.GetParent($el) } catch { return $null }
}

function Get-Child($el, $name) {
    foreach ($e in (Get-All $el)) {
        try { if ($e.Current.Name -eq $name) { return $e } } catch {}
    }
    return $null
}

function Get-CurrentEvent {
    $lbl = Find-ByName ([char]0x0422 + [char]0x0435 + [char]0x043A + [char]0x0443 + [char]0x0449 + [char]0x0435 + [char]0x0435 + [char]0x0435 + [char]0x0441 + [char]0x0442 + [char]0x043E + [char]0x0435 + [char]0x0432 + [char]0x0438 + [char]0x0435)
    if (-not $lbl) { return $null }
    $p = Get-Parent $lbl
    if (-not $p) { return $null }
    $pp = Get-Parent $p
    if ($pp) { $p = $pp }
    foreach ($e in (Get-All $p)) {
        try {
            if ($e.Current.ClassName -like '*STATIC*' -and $e.Current.Name -and $e.Current.Name -ne $lbl.Current.Name) {
                return $e.Current.Name
            }
        } catch {}
    }
    return $null
}

function Get-StatusText {
    foreach ($e in (Get-All $script:App)) {
        try {
            $n = $e.Current.Name
            if ($n -and $n -like ([char]0x0427 + [char]0x0438 + [char]0x0441 + [char]0x043B + [char]0x043E + [char]0x0020 + [char]0x043E + [char]0x0448 + [char]0x0438 + [char]0x0431 + [char]0x043A + [char]0x043E + [char]0x043A + [char]0x002A)) { return $n }
        } catch {}
    }
    return $null
}

function Get-EditByLabel($labelName) {
    $lbl = Find-ByName $labelName
    if (-not $lbl) { return $null }
    $lr = $lbl.Current.BoundingRectangle
    $best = $null; $bestDist = 1e9
    foreach ($e in (Get-All $script:App)) {
        try {
            if ($e.Current.ClassName -like '*EDIT*') {
                $r = $e.Current.BoundingRectangle
                $dy = [math]::Abs(($r.Top + $r.Height / 2) - ($lr.Top + $lr.Height / 2))
                $dx = $r.Left - $lr.Right
                if ($dx -ge -10 -and $dy -lt 30) {
                    $d = $dy * 1000 + [math]::Abs($dx)
                    if ($d -lt $bestDist) { $bestDist = $d; $best = $e }
                }
            }
        } catch {}
    }
    return $best
}

function Set-NumByLabel($labelName, $value) {
    $ed = Get-EditByLabel $labelName
    if (-not $ed) { throw "no edit for '$labelName'" }
    Set-Value $ed $value
}

function Get-NumByLabel($labelName) {
    $ed = Get-EditByLabel $labelName
    if ($ed) { return Get-Value $ed }
    return $null
}

function Dump-Tree {
    foreach ($e in (Get-All $script:App)) {
        try {
            $c = $e.Current
            $t = $c.ControlType.ProgrammaticName -replace 'ControlType\.', ''
            $line = "$t | name='$($c.Name)' | id='$($c.AutomationId)' | cls='$($c.ClassName)'"
            $v = Get-Value $e
            if ($v -ne $null) { $line += " | value='$v'" }
            $s = Get-ComboSelection $e
            if ($s) { $line += " | sel='$s'" }
            Write-Output $line
        } catch {}
    }
}
