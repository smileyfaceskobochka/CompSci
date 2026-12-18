param([string]$SpecFile)

. "$PSScriptRoot\app.ps1"
$spec = Get-Content -Raw -Encoding UTF8 $SpecFile | ConvertFrom-Json

function Apply-Cand($c) {
    if ($c.err -ne $null) { Set-ErrFlag ([bool]$c.err) | Out-Null }
    if ($c.nums) {
        foreach ($p in $c.nums.PSObject.Properties) {
            Set-Num $p.Name ([int]$p.Value) | Out-Null
        }
    }
    if ($c.combos) {
        foreach ($p in $c.combos.PSObject.Properties) {
            $cb = Row-Combo $p.Name
            if (-not $cb) { Write-Output ("  !! no combo for " + $p.Name); continue }
            Set-Combo $cb $p.Value | Out-Null
        }
    }
}

$stepNo = 0
foreach ($step in $spec.steps) {
    $stepNo++
    Refresh
    $ev = Get-Event
    Write-Output ("=== step $stepNo : event='$ev'")
    $ok = $false
    $ci = 0
    foreach ($cand in $step.cands) {
        $ci++
        Apply-Cand $cand
        Refresh
        Click-Ctrl (F-Button 'Продолжить')
        Start-Sleep -Milliseconds 400
        $d = Get-Dialog
        if ($d) {
            Write-Output ("  cand $ci REJECTED: " + ($d.Text -replace '/', ' | '))
            Dismiss-Dialog | Out-Null
            Start-Sleep -Milliseconds 200
        } else {
            Write-Output ("  cand $ci ACCEPTED")
            $ok = $true
            break
        }
    }
    if (-not $ok) { Write-Output ("!!! step $stepNo not solved"); break }
    Refresh
    Write-Output ("  new event: " + (Get-Event))
    Write-Output ("  events: " + ((Get-ListEvents) -join ' || '))
}
