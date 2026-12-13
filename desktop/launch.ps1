param(
  [switch]$Quiet,
  [int]$Port = 4321
)
$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.Windows.Forms
Add-Type -AssemblyName System.Drawing

$Root     = Split-Path -Parent $PSScriptRoot
$DataDir  = Join-Path $env:LOCALAPPDATA 'SaturationLab'
$EdgeDir  = Join-Path $DataDir 'edge'
$State    = Join-Path $DataDir 'state.json'
$Ready    = Join-Path $DataDir 'ready.js'
$OutLog   = Join-Path $DataDir 'app.log'
$ErrLog   = Join-Path $DataDir 'app-error.log'
$IconFile = Join-Path $PSScriptRoot 'saturation-lab.ico'
New-Item -ItemType Directory -Force -Path $DataDir, $EdgeDir | Out-Null

function Say([string]$m) { if (-not $Quiet) { Write-Host $m } }

function Fail([string]$m) {
  Write-Host "ERROR: $m"
  [void][System.Windows.Forms.MessageBox]::Show($m, 'DDoS Saturation Lab', 'OK', 'Error')
  exit 1
}

function Test-PortOpen([int]$p) {
  $c = New-Object System.Net.Sockets.TcpClient
  try {
    $iar = $c.BeginConnect('127.0.0.1', $p, $null, $null)
    if ($iar.AsyncWaitHandle.WaitOne(300) -and $c.Connected) { return $true } else { return $false }
  } catch { return $false } finally { $c.Close() }
}
function Test-PortFree([int]$p) {
  try {
    $l = New-Object System.Net.Sockets.TcpListener([System.Net.IPAddress]::Loopback, $p)
    $l.Start(); $l.Stop(); return $true
  } catch { return $false }
}

function Find-Rscript {

  $bundled = Join-Path $Root 'runtime\R\bin\Rscript.exe'
  if (Test-Path $bundled) { return $bundled }
  $c = Get-Command Rscript.exe -ErrorAction SilentlyContinue
  if ($c) { return $c.Source }
  $roots = @()
  try { $roots += (Get-ItemProperty 'HKLM:\SOFTWARE\R-core\R' -ErrorAction Stop).InstallPath } catch {}
  try { $roots += (Get-ItemProperty 'HKCU:\SOFTWARE\R-core\R' -ErrorAction Stop).InstallPath } catch {}
  foreach ($base in @($env:ProgramFiles, "$env:LOCALAPPDATA\Programs")) {
    if (Test-Path "$base\R") { $roots += (Get-ChildItem "$base\R" -Directory -Filter 'R-*' | Sort-Object Name -Descending).FullName }
  }
  foreach ($r in $roots) { if ($r -and (Test-Path "$r\bin\Rscript.exe")) { return "$r\bin\Rscript.exe" } }
  return $null
}

function Find-Browser {
  $cands = @(
    "${env:ProgramFiles(x86)}\Microsoft\Edge\Application\msedge.exe",
    "$env:ProgramFiles\Microsoft\Edge\Application\msedge.exe",
    "$env:ProgramFiles\Google\Chrome\Application\chrome.exe",
    "${env:ProgramFiles(x86)}\Google\Chrome\Application\chrome.exe"
  )
  foreach ($c in $cands) { if (Test-Path $c) { return $c } }
  return $null
}

function Get-LabBrowserProcs {
  $needle = $EdgeDir.ToLower()
  Get-CimInstance Win32_Process -Filter "Name='msedge.exe' OR Name='chrome.exe'" |
    Where-Object { $_.CommandLine -and $_.CommandLine.ToLower().Contains($needle) }
}

function Test-LabWindow {
  foreach ($b in @(Get-LabBrowserProcs)) {
    $p = Get-Process -Id $b.ProcessId -ErrorAction SilentlyContinue
    if ($p -and $p.MainWindowHandle -ne 0) { return $true }
  }
  return $false
}

function Stop-Server([int]$id) {
  if ($id -gt 0 -and (Get-Process -Id $id -ErrorAction SilentlyContinue)) {

    & taskkill.exe /PID $id /T /F | Out-Null
  }
  Remove-Item $State -ErrorAction SilentlyContinue
}

$browser = Find-Browser
if (Test-Path $State) {
  try {
    $s = Get-Content $State -Raw | ConvertFrom-Json
    $p = Get-Process -Id $s.pid -ErrorAction SilentlyContinue
    if ($p -and $p.ProcessName -match 'Rscript' -and (Test-PortOpen $s.port) -and $browser) {
      Say "The lab is already running on port $($s.port). Opening a window."
      Start-Process -FilePath $browser -ArgumentList @("--app=http://127.0.0.1:$($s.port)/?desktop=1", "--user-data-dir=$EdgeDir", '--window-size=1440,900') | Out-Null
      exit 0
    }
  } catch {}
  Remove-Item $State -ErrorAction SilentlyContinue
}

$Rscript = Find-Rscript
if (-not $Rscript) { Fail 'R was not found. Install R 4.4 or newer from https://cran.r-project.org and start the lab again.' }
$chosen = $null
for ($p = $Port; $p -lt $Port + 60; $p++) { if (Test-PortFree $p) { $chosen = $p; break } }
if (-not $chosen) { Fail "No free port found between $Port and $($Port + 59)." }
Say "Using $Rscript"
Say "Starting the app on port $chosen..."

$env:LAB_DESKTOP = '1'

$env:RENV_CONFIG_SYNCHRONIZED_CHECK = 'FALSE'
$expr = "pk <- c('shiny','bslib','bsicons','plotly','DT','mgcv','glmnet','quantreg','minpack.lm','ranger','httr2','commonmark','ggplot2'); " +
        "if (!all(nzchar(vapply(pk, function(p) system.file(package = p), character(1))))) renv::restore(prompt = FALSE); " +
        "shiny::runApp('.', host = '127.0.0.1', port = $chosen, launch.browser = FALSE)"
$srv = Start-Process -FilePath $Rscript -ArgumentList @('-e', "`"$expr`"") -WorkingDirectory $Root -WindowStyle Hidden -PassThru `
         -RedirectStandardOutput $OutLog -RedirectStandardError $ErrLog
@{ pid = $srv.Id; port = $chosen; started = (Get-Date).ToString('o') } | ConvertTo-Json | Set-Content -Path $State -Encoding ascii

try {
  $url = "http://127.0.0.1:$chosen"
  if ($browser) {

    $splash = 'file:///' + ((Join-Path $PSScriptRoot 'splash.html') -replace '\\', '/' -replace ' ', '%20') + "?port=$chosen&ready=" + ('file:///' + ($Ready -replace '\\', '/' -replace ' ', '%20'))

    $t1 = Get-Date
    while ((Get-LabBrowserProcs) -and -not (Test-LabWindow) -and ((Get-Date) - $t1).TotalSeconds -lt 6) { Start-Sleep -Milliseconds 300 }
    if (-not (Test-LabWindow)) { foreach ($b in @(Get-LabBrowserProcs)) { try { & taskkill.exe /PID $b.ProcessId /F 2>$null | Out-Null } catch {} } }
    Say 'Opening the app window. Close it to stop the lab.'
    $bargs = @("--app=$splash", "--user-data-dir=$EdgeDir", '--window-size=1440,900',
               '--no-first-run', '--no-default-browser-check', '--disable-background-mode')
    Remove-Item $Ready -ErrorAction SilentlyContinue
    $readyWritten = $false
    function Watch-Server {
      if (-not $script:readyWritten -and (Test-PortOpen $chosen)) {
        Set-Content -Path $Ready -Value "window.__labReady = $chosen;" -Encoding ascii; $script:readyWritten = $true
      }
      if ($srv.HasExited) {
        $tail = ''
        if (Test-Path $ErrLog) { $tail = (Get-Content $ErrLog -Tail 12) -join "`n" }
        Fail "The app stopped unexpectedly.`n`n$tail`n`nLog: $ErrLog"
      }
    }

    $seen = $false
    foreach ($attempt in 1, 2) {
      Start-Process -FilePath $browser -ArgumentList $bargs | Out-Null
      $t0 = Get-Date
      while (((Get-Date) - $t0).TotalSeconds -lt 30) {
        if (Test-LabWindow) { $seen = $true; break }
        Watch-Server; Start-Sleep -Milliseconds 200
      }
      if ($seen) { break }
      foreach ($b in @(Get-LabBrowserProcs)) { try { & taskkill.exe /PID $b.ProcessId /F 2>$null | Out-Null } catch {} }
      Start-Sleep -Milliseconds 500
    }
    if (-not $seen) { Fail 'The app window did not open. Try run_desktop.bat, or restart the computer if Edge is stuck.' }
    $gone = 0
    while ($gone -lt 3) {
      if (Test-LabWindow) { $gone = 0 } else { $gone++ }
      Watch-Server
      Start-Sleep -Milliseconds 700
    }

    foreach ($b in @(Get-LabBrowserProcs)) { try { & taskkill.exe /PID $b.ProcessId /F 2>$null | Out-Null } catch {} }
  } else {

    $t0 = Get-Date
    while (-not (Test-PortOpen $chosen) -and -not $srv.HasExited -and ((Get-Date) - $t0).TotalSeconds -lt 180) { Start-Sleep -Milliseconds 300 }
    Start-Process "$url/?desktop=1" | Out-Null
    [void][System.Windows.Forms.MessageBox]::Show("Edge or Chrome was not found, so the lab opened in your default browser.`n`nClick OK to stop the lab.", 'DDoS Saturation Lab', 'OK', 'Information')
  }
}
finally {
  Say 'Stopping the app.'
  Remove-Item $Ready -ErrorAction SilentlyContinue
  Stop-Server $srv.Id
}
