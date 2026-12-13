param(
  [string]$InstallDir = (Join-Path $env:LOCALAPPDATA 'Programs\SaturationLab'),
  [switch]$Silent,
  [switch]$NoShortcuts,
  [switch]$NoLaunch
)
$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.Windows.Forms, System.Drawing, System.IO.Compression.FileSystem
[System.Windows.Forms.Application]::EnableVisualStyles()
$Here    = $PSScriptRoot
$Payload = Join-Path $Here 'payload.zip'
$Title   = 'DDoS Saturation Lab'

function Show-Msg([string]$m, [string]$icon = 'Information', [string]$buttons = 'OK') {
  if ($Silent) { Write-Host $m; return 'OK' }
  return [System.Windows.Forms.MessageBox]::Show($m, $Title, $buttons, $icon)
}

if (-not (Test-Path $Payload)) { Show-Msg "payload.zip is missing next to the installer." 'Error'; exit 1 }

$running = Get-CimInstance Win32_Process -Filter "Name='Rscript.exe' OR Name='R.exe' OR Name='Rterm.exe'" |
  Where-Object { $_.ExecutablePath -and $_.ExecutablePath.StartsWith($InstallDir, 'OrdinalIgnoreCase') }
if ($running) { Show-Msg "The lab is running. Close its window, then run the installer again." 'Warning'; exit 1 }

$form = $null
if (-not $Silent) {
  $form = New-Object System.Windows.Forms.Form
  $form.Text = "Installing $Title"; $form.Width = 460; $form.Height = 170
  $form.FormBorderStyle = 'FixedDialog'; $form.MaximizeBox = $false; $form.MinimizeBox = $false
  $form.StartPosition = 'CenterScreen'; $form.BackColor = [System.Drawing.Color]::FromArgb(246, 239, 225)
  $ico = Join-Path $Here 'saturation-lab.ico'
  if (Test-Path $ico) { $form.Icon = New-Object System.Drawing.Icon($ico) }
  $label = New-Object System.Windows.Forms.Label
  $label.Left = 20; $label.Top = 18; $label.Width = 410; $label.Height = 40
  $label.Font = New-Object System.Drawing.Font('Segoe UI', 10)
  $label.Text = 'Unpacking the lab and its own copy of R...'
  $bar = New-Object System.Windows.Forms.ProgressBar
  $bar.Left = 20; $bar.Top = 66; $bar.Width = 405; $bar.Height = 22; $bar.Minimum = 0; $bar.Maximum = 100
  $form.Controls.AddRange(@($label, $bar))
  $form.Show(); $form.Refresh()
}
function Set-Progress([int]$pct, [string]$text) {
  if ($form) { $bar.Value = [Math]::Min(100, [Math]::Max(0, $pct)); if ($text) { $label.Text = $text }; $form.Refresh(); [System.Windows.Forms.Application]::DoEvents() }
  elseif ($text) { Write-Host $text }
}

try {

  if (Test-Path $InstallDir) {
    Set-Progress 2 'Removing the previous version...'
    Remove-Item $InstallDir -Recurse -Force
  }
  New-Item -ItemType Directory -Force -Path $InstallDir | Out-Null

  $zip = [System.IO.Compression.ZipFile]::OpenRead($Payload)
  try {
    $entries = $zip.Entries; $n = $entries.Count; $i = 0
    $full = [System.IO.Path]::GetFullPath($InstallDir).TrimEnd('\') + '\'
    foreach ($e in $entries) {
      $i++
      $dest = [System.IO.Path]::GetFullPath((Join-Path $InstallDir $e.FullName))
      if (-not $dest.StartsWith($full, 'OrdinalIgnoreCase')) { throw "Unsafe path in payload: $($e.FullName)" }
      if ($e.FullName.EndsWith('/') -or $e.FullName.EndsWith('\')) { New-Item -ItemType Directory -Force -Path $dest | Out-Null; continue }
      $dir = Split-Path -Parent $dest
      if (-not (Test-Path $dir)) { New-Item -ItemType Directory -Force -Path $dir | Out-Null }
      [System.IO.Compression.ZipFileExtensions]::ExtractToFile($e, $dest, $true)
      if ($i % 150 -eq 0) { Set-Progress ([int](5 + 85 * $i / $n)) "Unpacking... $i of $n files" }
    }
  } finally { $zip.Dispose() }

  if (-not $NoShortcuts) {
    Set-Progress 92 'Adding shortcuts...'
    $vbs = Join-Path $InstallDir 'desktop\launch.vbs'
    $ico = Join-Path $InstallDir 'desktop\saturation-lab.ico'
    $sh  = New-Object -ComObject WScript.Shell
    $menu = Join-Path ([Environment]::GetFolderPath('Programs')) 'DDoS Saturation Lab.lnk'
    $desk = Join-Path ([Environment]::GetFolderPath('Desktop')) 'Saturation Lab.lnk'
    foreach ($path in @($menu, $desk)) {
      $l = $sh.CreateShortcut($path)
      $l.TargetPath = Join-Path $env:WINDIR 'System32\wscript.exe'
      $l.Arguments = '"' + $vbs + '"'
      $l.WorkingDirectory = $InstallDir
      $l.IconLocation = "$ico,0"
      $l.Description = 'DDoS Saturation Lab (offline desktop app)'
      $l.Save()
    }
    $un = Join-Path $InstallDir 'uninstall.ps1'
    $key = 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Uninstall\SaturationLab'
    New-Item -Path $key -Force | Out-Null
    $size = [int]((Get-ChildItem $InstallDir -Recurse -File | Measure-Object Length -Sum).Sum / 1KB)
    $vals = @{
      DisplayName = $Title; DisplayVersion = '1.0.0'; Publisher = 'Modern Regression, Project 3'
      DisplayIcon = $ico; InstallLocation = $InstallDir
      UninstallString = "powershell.exe -NoProfile -ExecutionPolicy Bypass -WindowStyle Hidden -File `"$un`""
    }
    foreach ($k in $vals.Keys) { New-ItemProperty -Path $key -Name $k -Value $vals[$k] -PropertyType String -Force | Out-Null }
    New-ItemProperty -Path $key -Name EstimatedSize -Value $size -PropertyType DWord -Force | Out-Null
    New-ItemProperty -Path $key -Name NoModify -Value 1 -PropertyType DWord -Force | Out-Null
    New-ItemProperty -Path $key -Name NoRepair -Value 1 -PropertyType DWord -Force | Out-Null
  }
  Set-Progress 100 'Done.'
} catch {
  if ($form) { $form.Close() }
  Show-Msg "Installation failed:`n`n$($_.Exception.Message)" 'Error'
  exit 1
}
if ($form) { $form.Close() }

if ($Silent -or $NoLaunch) { Write-Host "Installed to $InstallDir"; exit 0 }
$ans = Show-Msg "The lab is installed.`n`nOpen it from the Saturation Lab icon on your Desktop or in the Start menu. It works fully offline.`n`nOpen it now?" 'Information' 'YesNo'
if ($ans -eq 'Yes') { Start-Process (Join-Path $env:WINDIR 'System32\wscript.exe') -ArgumentList ('"' + (Join-Path $InstallDir 'desktop\launch.vbs') + '"') -WorkingDirectory $InstallDir }
exit 0
