. "$PSScriptRoot\lib.ps1"

# test checkbox toggling ways
function T($m) { Add-Content -Path "$PSScriptRoot\trace.txt" -Value $m -Encoding UTF8 }
Set-Content -Path "$PSScriptRoot\trace.txt" -Value 'x'
Scan
$cb = Btn $S.ERR
T ("found err btn: " + ($cb -ne $null) + " id=" + $cb.Id)
T ("state before: " + [int][B]::SendMessage($cb.H, 0x00F0, [IntPtr]::Zero, [IntPtr]::Zero))
[B]::SendMessage($cb.H, 0x00F5, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
Start-Sleep -Milliseconds 200
T ("state after BM_CLICK: " + [int][B]::SendMessage($cb.H, 0x00F0, [IntPtr]::Zero, [IntPtr]::Zero))
$w = $cb.R - $cb.L; $h = $cb.B - $cb.T
$lp = [IntPtr](([int]($h/2) -shl 16) -bor ([int]($w/2) -band 0xFFFF))
[B]::SendMessage($cb.H, [B]::WM_LBUTTONDOWN, [IntPtr][B]::MK_LBUTTON, $lp) | Out-Null
Start-Sleep -Milliseconds 40
[B]::SendMessage($cb.H, [B]::WM_LBUTTONUP, [IntPtr]::Zero, $lp) | Out-Null
Start-Sleep -Milliseconds 200
T ("state after LBUTTON: " + [int][B]::SendMessage($cb.H, 0x00F0, [IntPtr]::Zero, [IntPtr]::Zero))
