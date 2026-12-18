. "$PSScriptRoot\app.ps1"
Add-Type -AssemblyName System.Windows.Forms
Refresh
$e = Row-Edit 'flag[0]'
function Show($tag) { Refresh; Write-Output ("$tag -> " + (Get-Num 'flag[0]')) }
Show 'start'
# 1: WM_KEYDOWN UP to edit
[A]::SendMessage($e.H, 0x0100, [IntPtr]0x26, [IntPtr]::Zero) | Out-Null
[A]::SendMessage($e.H, 0x0101, [IntPtr]0x26, [IntPtr]::Zero) | Out-Null
Start-Sleep -Milliseconds 200
Show 'after WM_KEYDOWN UP'
# 2: real click on up arrow top
[A]::SetForegroundWindow((Get-Form)) | Out-Null
Start-Sleep -Milliseconds 200
foreach ($y in @(386, 390, 394, 398)) {
    [A]::SetCursorPos(502, $y) | Out-Null
    Start-Sleep -Milliseconds 150
    [A]::mouse_event(0x0002, 0, 0, 0, [IntPtr]::Zero)
    Start-Sleep -Milliseconds 60
    [A]::mouse_event(0x0004, 0, 0, 0, [IntPtr]::Zero)
    Start-Sleep -Milliseconds 250
    Show "after real click y=$y"
}
# 3: sendkeys after focusing edit
try {
    $e.SetFocus()
    Start-Sleep -Milliseconds 150
    [System.Windows.Forms.SendKeys]::SendWait('{UP}')
    Start-Sleep -Milliseconds 250
    Show 'after SendKeys UP'
} catch { Write-Output ('sendkeys failed: ' + $_.Exception.Message) }
