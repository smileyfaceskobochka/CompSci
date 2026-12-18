Add-Type -AssemblyName System.Drawing
Add-Type @"
using System; using System.Runtime.InteropServices;
public class S {
  [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr h, out RECT r);
  [DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr h);
  [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
}
"@
$out = $args[0]
$form = (Get-Process -Name 'SyncLab VS12' | Where-Object { $_.MainWindowTitle } | Select-Object -First 1).MainWindowHandle
$S::SetForegroundWindow($form) | Out-Null
Start-Sleep -Milliseconds 400
$r = New-Object S+RECT
[S]::GetWindowRect($form, [ref]$r) | Out-Null
$w = $r.Right - $r.Left; $h = $r.Bottom - $r.Top
$bmp = New-Object System.Drawing.Bitmap $w, $h
$g = [System.Drawing.Graphics]::FromImage($bmp)
$g.CopyFromScreen($r.Left, $r.Top, 0, 0, (New-Object System.Drawing.Size $w, $h))
$g.Dispose()
$crop = $bmp.Clone((New-Object System.Drawing.Rectangle 40, 80, 360, 330), $bmp.PixelFormat)
$crop.Save($out, [System.Drawing.Imaging.ImageFormat]::Png)
$bmp.Dispose()
Write-Output "saved $out ($w x $h)"
