. "$PSScriptRoot\app.ps1"
Refresh
Write-Output ("before: flag[0]=" + (Get-Num 'flag[0]'))
$form = Get-Form
[A]::SetForegroundWindow($form) | Out-Null
Start-Sleep -Milliseconds 300
$A::MOUSE = 0
[A]::SetCursorPos(502, 387) | Out-Null
Start-Sleep -Milliseconds 250
[A]::mouse_event(0x0002, 0, 0, 0, [IntPtr]::Zero)
Start-Sleep -Milliseconds 80
[A]::mouse_event(0x0004, 0, 0, 0, [IntPtr]::Zero)
Start-Sleep -Milliseconds 400
Refresh
Write-Output ("after real click: flag[0]=" + (Get-Num 'flag[0]'))
