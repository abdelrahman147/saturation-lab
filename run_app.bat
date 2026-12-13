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

echo Starting the DDoS Saturation Lab. Close this window to stop it.
"%RSCRIPT%" -e "shiny::runApp('.', launch.browser = TRUE)"
pause
