param([switch]$Silent)
Add-Type -AssemblyName System.Windows.Forms
$Title = 'DDoS Saturation Lab'
$dir = $PSScriptRoot
if (-not $Silent) {
  $a = [System.Windows.Forms.MessageBox]::Show("Remove $Title from this computer?", $Title, 'YesNo', 'Question')
  if ($a -ne 'Yes') { exit 0 }
}

Get-CimInstance Win32_Process -Filter "Name='Rscript.exe' OR Name='R.exe' OR Name='Rterm.exe'" |
  Where-Object { $_.ExecutablePath -and $_.ExecutablePath.StartsWith($dir, 'OrdinalIgnoreCase') } |
  ForEach-Object { & taskkill.exe /PID $_.ProcessId /T /F 2>$null | Out-Null }
$edgeDir = (Join-Path $env:LOCALAPPDATA 'SaturationLab\edge').ToLower()
Get-CimInstance Win32_Process -Filter "Name='msedge.exe' OR Name='chrome.exe'" |
  Where-Object { $_.CommandLine -and $_.CommandLine.ToLower().Contains($edgeDir) } |
  ForEach-Object { & taskkill.exe /PID $_.ProcessId /F 2>$null | Out-Null }
Start-Sleep -Milliseconds 800

Remove-Item (Join-Path ([Environment]::GetFolderPath('Programs')) 'DDoS Saturation Lab.lnk') -ErrorAction SilentlyContinue
Remove-Item (Join-Path ([Environment]::GetFolderPath('Desktop')) 'Saturation Lab.lnk') -ErrorAction SilentlyContinue
Remove-Item 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Uninstall\SaturationLab' -Recurse -ErrorAction SilentlyContinue
Remove-Item (Join-Path $env:LOCALAPPDATA 'SaturationLab') -Recurse -Force -ErrorAction SilentlyContinue

Start-Process cmd.exe -ArgumentList "/c timeout /t 2 /nobreak >nul & rmdir /s /q `"$dir`"" -WindowStyle Hidden
if (-not $Silent) { [void][System.Windows.Forms.MessageBox]::Show("$Title was removed.", $Title, 'OK', 'Information') }
