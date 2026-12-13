$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
$vbs  = Join-Path $PSScriptRoot 'launch.vbs'
$ico  = Join-Path $PSScriptRoot 'saturation-lab.ico'
$dest = Join-Path ([Environment]::GetFolderPath('Desktop')) 'Saturation Lab.lnk'
$sh = New-Object -ComObject WScript.Shell
$lnk = $sh.CreateShortcut($dest)
$lnk.TargetPath       = Join-Path $env:WINDIR 'System32\wscript.exe'
$lnk.Arguments        = '"' + $vbs + '"'
$lnk.WorkingDirectory = $root
$lnk.IconLocation     = "$ico,0"
$lnk.Description      = 'DDoS Saturation Lab (offline desktop app)'
$lnk.Save()
Write-Host "Shortcut created: $dest"
