param([int]$MaxSteps = 40, [string]$Tag = 'dekker')

. "$PSScriptRoot\lib.ps1"
$script:LogPath = "$PSScriptRoot\log_$Tag.txt"

# real mouse click (needed for the checkbox)
Add-Type @"
using System; using System.Runtime.InteropServices;
public class M { [DllImport("user32.dll")] public static extern bool SetCursorPos(int x,int y);
 [DllImport("user32.dll")] public static extern void mouse_event(uint f,uint dx,uint dy,uint d,IntPtr e);
 [DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr h); }
"@

function RealClick($c) {
    if (-not $c) { return }
    $x = [int](($c.L + $c.R) / 2); $y = [int](($c.T + $c.B) / 2)
    [M]::SetForegroundWindow((Get-App)) | Out-Null
    Start-Sleep -Milliseconds 120
    [M]::SetCursorPos($x, $y) | Out-Null
    Start-Sleep -Milliseconds 120
    [M]::mouse_event(0x0002,0,0,0,[IntPtr]::Zero)
    Start-Sleep -Milliseconds 60
    [M]::mouse_event(0x0004,0,0,0,[IntPtr]::Zero)
    Start-Sleep -Milliseconds 250
}

function ApplyErr([bool]$on) {
    if (-not $on) { return }
    $cb = Btn $S.ERR
    RealClick $cb
}

function New-Cand2($err, $nums, $combos) {
    $n = [ordered]@{}; foreach ($k in $nums.Keys) { $n[$k] = $nums[$k] }
    $c = [ordered]@{}; foreach ($k in $combos.Keys) { $c[$k] = $combos[$k] }
    return [pscustomobject]@{ err = $err; nums = $n; combos = $c }
}

# task config
$NUM = @('flag[0]', 'flag[1]', 'turn')
$COMB = @('P[0]', 'P[1]')
$NUMVALS = @{}
$NUMVALS['flag[0]'] = @(0,1); $NUMVALS['flag[1]'] = @(0,1); $NUMVALS['turn'] = @(0,1)

function All-Cands {
    $res = @()
    $states = @($S.A, $S.W, $S.C)
    foreach ($f0 in $NUMVALS['flag[0]']) {
        foreach ($f1 in $NUMVALS['flag[1]']) {
            foreach ($t in $NUMVALS['turn']) {
                foreach ($p0 in $states) {
                    foreach ($p1 in $states) {
                        if ($p0 -eq $S.C -and $p1 -eq $S.C) { continue }
                        $res += (New-Cand2 $false @{ 'flag[0]'=$f0; 'flag[1]'=$f1; 'turn'=$t } @{ 'P[0]'=$p0; 'P[1]'=$p1 })
                    }
                }
            }
        }
    }
    return $res
}

Restart-App | Out-Null
Scan
Log "=== brute $Tag start; event=" + (GetEvent)
$cands = All-Cands
Log ("candidate space: " + $cands.Count)
for ($k = 1; $k -le $MaxSteps; $k++) {
    $ev = GetEvent
    if (-not $ev) { Log 'no event'; break }
    Log ("step $k : $ev")
    $ok = $false
    $tried = 0
    foreach ($cd in $cands) {
        $tried++
        if ($cd.err) { ApplyErr $true } else { ApplyErr $false }
        foreach ($p in $cd.nums.GetEnumerator()) { SetNum $p.Key $p.Value | Out-Null }
        foreach ($p in $cd.combos.GetEnumerator()) { SetCombo (RowCombo $p.Key) $p.Value | Out-Null }
        ClickCtl (Btn $S.NEXT) | Out-Null
        Start-Sleep -Milliseconds 300
        $d = GetDialog
        if ($d) { CloseDialog | Out-Null; continue }
        $ev2 = GetEvent
        if ($ev2 -eq $ev) { continue }
        Log ("   ACCEPT#$tried err=$($cd.err) f=$($cd.nums['flag[0]']),$($cd.nums['flag[1]']) t=$($cd.nums['turn']) s=$($cd.combos['P[0]'])/$($cd.combos['P[1]']) -> next='$ev2'")
        $ok = $true
        break
    }
    if (-not $ok) {
        # try err=true variants
        foreach ($cd in $cands) {
            $tried++
            ApplyErr $true
            foreach ($p in $cd.nums.GetEnumerator()) { SetNum $p.Key $p.Value | Out-Null }
            foreach ($p in $cd.combos.GetEnumerator()) { SetCombo (RowCombo $p.Key) $p.Value | Out-Null }
            ClickCtl (Btn $S.NEXT) | Out-Null
            Start-Sleep -Milliseconds 300
            $d = GetDialog
            if ($d) { CloseDialog | Out-Null; continue }
            $ev2 = GetEvent
            if ($ev2 -eq $ev) { continue }
            Log ("   ACCEPT#$tried ERR=true f=$($cd.nums['flag[0]']),$($cd.nums['flag[1]']) t=$($cd.nums['turn']) s=$($cd.combos['P[0]'])/$($cd.combos['P[1]']) -> next='$ev2'")
            $ok = $true
            break
        }
    }
    if (-not $ok) { Log "STEP FAILED after $tried candidates"; break }
}
$evs = ListEvents
Log ("events=" + $evs.Count)
Log ("last: " + (($evs | Select-Object -Last 3) -join ' || '))
Log "=== done ==="
