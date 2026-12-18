# Раз в минуту сохраняет скриншот экрана в Изображения\ctfg-autosave.
# Запуск: powershell -ExecutionPolicy Bypass -File autosave-screens.ps1
Add-Type -AssemblyName System.Windows.Forms
Add-Type -AssemblyName System.Drawing

$dir = Join-Path ([Environment]::GetFolderPath('MyPictures')) 'ctfg-autosave'
New-Item -ItemType Directory -Force -Path $dir | Out-Null

$bounds = [System.Windows.Forms.Screen]::PrimaryScreen.Bounds

while ($true) {
    $stamp = Get-Date -Format 'yyyy-MM-dd_HH-mm-ss'
    $file = Join-Path $dir "screen_$stamp.png"
    $bmp = New-Object System.Drawing.Bitmap $bounds.Width, $bounds.Height
    $gfx = [System.Drawing.Graphics]::FromImage($bmp)
    $gfx.CopyFromScreen($bounds.Location, [System.Drawing.Point]::Empty, $bounds.Size)
    $bmp.Save($file, [System.Drawing.Imaging.ImageFormat]::Png)
    $gfx.Dispose()
    $bmp.Dispose()
    Start-Sleep -Seconds 60
}
