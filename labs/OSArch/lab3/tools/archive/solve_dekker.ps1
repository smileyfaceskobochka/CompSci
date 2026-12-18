param([int]$MaxSteps = 40, [string]$Log = '')

. "$PSScriptRoot\lib.ps1"
if ($Log -ne '') { $script:LogPath = $Log }

function New-Cand($err, $f0, $f1, $t, $s0, $s1) {
    $nums = [ordered]@{}
    $nums['flag[0]'] = $f0; $nums['flag[1]'] = $f1; $nums['turn'] = $t
    $cmb = [ordered]@{}
    $cmb['P[0]'] = $s0; $cmb['P[1]'] = $s1
    return [pscustomobject]@{ err = $err; nums = $nums; combos = $cmb }
}

$flag = @(0, 0)
$turn = 0
$cs = @($false, $false)
$st = @($S.A, $S.A)

function Cands($ev) {
    $c = @()
    if ($ev -notmatch '\d') { return @((New-Cand $false 0 0 0 $S.A $S.A)) }
    if ($ev -notmatch '(\d)') { return $c }
    $i = [int]$Matches[1]; $j = 1 - $i
    $entering = $ev -like "*$($S.ENT)*"
    if ($entering) {
        if ($cs[$i]) { return @((New-Cand $true $flag[0] $flag[1] $turn $st[0] $st[1])) }
        $jStates = if ($cs[$j]) { @($S.C) } else { @($S.A, $S.W, $S.C) }
        $turns = @($turn, $j, $i) | Select-Object -Unique
        foreach ($fi in @(1, 0)) {
            $nf = @($flag[0], $flag[1]); $nf[$i] = $fi
            foreach ($t in $turns) {
                foreach ($si in @($S.W, $S.C)) {
                    foreach ($sj in $jStates) {
                        $ns = @($st[0], $st[1]); $ns[$i] = $si; $ns[$j] = $sj
                        $c += (New-Cand $false $nf[0] $nf[1] $t $ns[0] $ns[1])
                    }
                }
            }
        }
        $c += (New-Cand $true $flag[0] $flag[1] $turn $st[0] $st[1])
    } else {
        if (-not $cs[$i]) { return @((New-Cand $true $flag[0] $flag[1] $turn $st[0] $st[1])) }
        $jStates = if ($cs[$j]) { @($S.C) } else { @($S.A, $S.W, $S.C) }
        foreach ($fi in @(0, 1)) {
            $nf = @($flag[0], $flag[1]); $nf[$i] = $fi
            foreach ($t in @($j, $turn)) {
                foreach ($sj in $jStates) {
                    $ns = @($st[0], $st[1]); $ns[$i] = $S.A; $ns[$j] = $sj
                    $c += (New-Cand $false $nf[0] $nf[1] $t $ns[0] $ns[1])
                }
            }
        }
        $c += (New-Cand $true $flag[0] $flag[1] $turn $st[0] $st[1])
    }
    return $c
}

Restart-App | Out-Null
Scan
Log ("start, event=" + (GetEvent))
for ($k = 1; $k -le $MaxSteps; $k++) {
    $ev = GetEvent
    if (-not $ev) { Log "no event"; break }
    $cands = Cands $ev
    Log ("step $k : $ev  [f=$($flag[0]),$($flag[1]) t=$turn s=$($st[0])/$($st[1])]")
    $ok = $false
    foreach ($cd in $cands) {
        if (Step-Try $cd) {
            Log ("   ACCEPT err=$($cd.err) f=$($cd.nums['flag[0]']),$($cd.nums['flag[1]']) t=$($cd.nums['turn']) s=$($cd.combos['P[0]'])/$($cd.combos['P[1]'])")
            $flag[0] = $cd.nums['flag[0]']; $flag[1] = $cd.nums['flag[1]']; $turn = $cd.nums['turn']
            $st[0] = $cd.combos['P[0]']; $st[1] = $cd.combos['P[1]']
            $cs[0] = ($st[0] -eq $S.C); $cs[1] = ($st[1] -eq $S.C)
            $ok = $true; break
        } else {
            Log ("   reject err=$($cd.err) want f=$($cd.nums['flag[0]']),$($cd.nums['flag[1]']) t=$($cd.nums['turn']) s=$($cd.combos['P[0]'])/$($cd.combos['P[1]']) got: $script:Readback dlg=$script:DlgText")
        }
    }
    if (-not $ok) { Log "STEP FAILED"; break }
}
$evs = ListEvents
Log ("events: " + $evs.Count)
Log ("last: " + (($evs | Select-Object -Last 3) -join ' || '))
Log "=== Dekker done ==="
