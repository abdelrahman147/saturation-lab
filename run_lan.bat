@echo off
setlocal
cd /d "%~dp0"

set "RSCRIPT="
where Rscript >nul 2>nul && set "RSCRIPT=Rscript"
if not defined RSCRIPT (
  for /d %%D in ("%ProgramFiles%\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
)
if not defined RSCRIPT (
  echo R was not found. Install R 4.4 or newer from https://cran.r-project.org and run this file again.
  pause
  exit /b 1
)

echo Checking packages...
"%RSCRIPT%" -e "pk <- c('shiny','bslib','bsicons','plotly','DT','mgcv','glmnet','quantreg','minpack.lm','ranger','httr2','commonmark','ggplot2'); if (!all(nzchar(vapply(pk, function(p) system.file(package = p), character(1))))) renv::restore(prompt = FALSE)"
if errorlevel 1 (
  echo Package installation failed. Start R in this folder and run renv::restore to see the error.
  pause
  exit /b 1
)

set "LABPORT=4321"
for /f "usebackq delims=" %%P in (`powershell -NoProfile -Command "foreach ($p in 4321..4380) { try { $l = New-Object Net.Sockets.TcpListener([Net.IPAddress]::Loopback, $p); $l.Start(); $l.Stop(); $p; break } catch {} }"`) do set "LABPORT=%%P"
set "LABIP="
for /f "usebackq delims=" %%I in (`powershell -NoProfile -Command "$ip = Get-NetIPAddress -AddressFamily IPv4 -ErrorAction SilentlyContinue | Where-Object { $_.IPAddress -notmatch '^(127|169\.254)\.' -and $_.PrefixOrigin -ne 'WellKnown' -and $_.InterfaceAlias -notmatch 'vEthernet|VirtualBox|VMware|Loopback|Bluetooth' } | Sort-Object -Property @{Expression={$_.InterfaceAlias -notmatch 'Wi-?Fi|Wireless|Ethernet'}}, InterfaceMetric | Select-Object -First 1 -ExpandProperty IPAddress; if ($ip) { $ip }"`) do set "LABIP=%%I"

echo.
echo ==============================================================
echo   DDoS Saturation Lab, class mode
echo.
if defined LABIP (
  echo   On this computer:    http://127.0.0.1:%LABPORT%
  echo   On phones and laptops on the SAME Wi-Fi:
  echo.
  echo        http://%LABIP%:%LABPORT%
  echo.
) else (
  echo   No Wi-Fi or network address was found. Connect to the class Wi-Fi,
  echo   or turn on a phone hotspot and join it from this computer, then run this again.
  echo   On this computer:    http://127.0.0.1:%LABPORT%
  echo.
)
echo   Windows Firewall: the first time, Windows asks "Allow Rscript to
echo   communicate on networks?". Click "Allow access" for PRIVATE networks.
echo   If you click Cancel, phones cannot connect: open Windows Security ^>
echo   Firewall ^> Allow an app, and tick Rscript for Private.
echo   Guest Wi-Fi and some university networks block device-to-device traffic.
echo   If phones cannot connect, use your phone's hotspot instead.
echo ==============================================================
echo.
echo Starting. Close this window to stop.
"%RSCRIPT%" -e "shiny::runApp('.', host = '0.0.0.0', port = %LABPORT%, launch.browser = FALSE)"
pause
