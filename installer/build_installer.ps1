param(
  [string]$RHome = ''
)
$ErrorActionPreference = 'Stop'
$Root  = Split-Path -Parent $PSScriptRoot
$Work  = Join-Path $env:TEMP 'SaturationLab-build'
$Stage = Join-Path $Work 'app'
$Pkg   = Join-Path $Work 'pkg'
$Dist  = Join-Path $Root 'dist'
$t0 = Get-Date
function Step([string]$m) { Write-Host ("[{0,5:N0}s] {1}" -f ((Get-Date) - $t0).TotalSeconds, $m) }

if (-not $RHome) {
  $RHome = (Get-ChildItem "$env:ProgramFiles\R" -Directory -Filter 'R-*' | Sort-Object Name -Descending | Select-Object -First 1).FullName
}
if (-not (Test-Path "$RHome\bin\Rscript.exe")) { throw "R not found at '$RHome'. Pass -RHome." }
$rver = (Split-Path $RHome -Leaf) -replace '^R-', ''
$libDir = Join-Path $Root "renv\library\windows\R-$($rver -replace '^(\d+\.\d+).*', '$1')"
if (-not (Test-Path $libDir)) { throw "The renv library for R $rver is missing ($libDir). Run renv::restore() first." }
Step "Bundling R $rver from $RHome"

$Runtime = Join-Path $Work 'runtime'
Remove-Item $Pkg -Recurse -Force -ErrorAction SilentlyContinue
New-Item -ItemType Directory -Force -Path $Stage, $Pkg, $Dist, $Runtime | Out-Null
$xd = @('tests', 'outputs', 'General', 'deploy', 'tools', '.claude', 'installer', 'dist', 'cache', 'renv\library\.renv-staging', 'renv\staging', 'renv\library\windows\R-4.4', 'renv\library\windows\R-4.5') |
      ForEach-Object { Join-Path $Root $_ }
$xf = @('Rplots.pdf', '*.lnk', '.Renviron', '.env', '.env.*', '.Rhistory', '.RData', 'run_lan.bat', 'run_app.bat', '*.Rproj')
Step 'Copying the app...'
& robocopy.exe $Root $Stage /MIR /NFL /NDL /NJH /NJS /NP /R:1 /W:1 /XD @xd /XF @xf | Out-Null
if ($LASTEXITCODE -ge 8) { throw "robocopy (app) failed with code $LASTEXITCODE" }

$bad = Get-ChildItem $Stage -Recurse -Force -File -Include '.Renviron', '.env', '.env.*', '*.pem', 'credentials*.json' -ErrorAction SilentlyContinue |
       Where-Object { $_.FullName -notmatch '\\renv\\library\\' }
if ($bad) { throw "Refusing to build: secret-looking files staged: $($bad.FullName -join ', ')" }
Copy-Item (Join-Path $PSScriptRoot 'uninstall.ps1') $Stage

Step 'Copying R...'
& robocopy.exe $RHome (Join-Path $Runtime 'R') /MIR /NFL /NDL /NJH /NJS /NP /R:1 /W:1 /XD (Join-Path $RHome 'doc\manual') (Join-Path $RHome 'tests') | Out-Null
if ($LASTEXITCODE -ge 8) { throw "robocopy (R) failed with code $LASTEXITCODE" }

Step 'Compressing (zip)...'
$zip = Join-Path $Pkg 'payload.zip'
$top = Get-ChildItem $Stage -Force | ForEach-Object { $_.Name }

& "$env:WINDIR\System32\tar.exe" -a -c --options zip:compression-level=1 -f $zip -C $Stage @top -C $Work runtime
if ($LASTEXITCODE -ne 0) { throw "tar failed with code $LASTEXITCODE" }
Step ("payload.zip: {0:N0} MB" -f ((Get-Item $zip).Length / 1MB))

Copy-Item (Join-Path $PSScriptRoot 'install.ps1') $Pkg
Copy-Item (Join-Path $Root 'desktop\saturation-lab.ico') $Pkg
Set-Content -Path (Join-Path $Pkg 'install.cmd') -Encoding ascii -Value @'
@echo off
powershell.exe -NoProfile -ExecutionPolicy Bypass -WindowStyle Hidden -File "%~dp0install.ps1"
'@
$target = Join-Path $Work 'SaturationLab-Setup.exe'
Remove-Item $target -ErrorAction SilentlyContinue
$sed = Join-Path $Work 'setup.sed'
@"
[Version]
Class=IEXPRESS
SEDVersion=3
[Options]
PackagePurpose=InstallApp
ShowInstallProgramWindow=1
HideExtractAnimation=0
UseLongFileName=1
InsideCompressed=0
CAB_FixedSize=0
CAB_ResvCodeSigning=0
RebootMode=N
InstallPrompt=%InstallPrompt%
DisplayLicense=%DisplayLicense%
FinishMessage=%FinishMessage%
TargetName=%TargetName%
FriendlyName=%FriendlyName%
AppLaunched=%AppLaunched%
PostInstallCmd=%PostInstallCmd%
AdminQuietInstCmd=%AdminQuietInstCmd%
UserQuietInstCmd=%UserQuietInstCmd%
SourceFiles=SourceFiles
[Strings]
InstallPrompt=Install the DDoS Saturation Lab on this computer?
DisplayLicense=
FinishMessage=
TargetName=$target
FriendlyName=DDoS Saturation Lab Setup
AppLaunched=cmd.exe /c install.cmd
PostInstallCmd=<None>
AdminQuietInstCmd=
UserQuietInstCmd=
FILE0="payload.zip"
FILE1="install.ps1"
FILE2="install.cmd"
FILE3="saturation-lab.ico"
[SourceFiles]
SourceFiles0=$Pkg\
[SourceFiles0]
%FILE0%=
%FILE1%=
%FILE2%=
%FILE3%=
"@ | Set-Content -Path $sed -Encoding ascii

Step 'Building the installer (IExpress)...'
$p = Start-Process -FilePath "$env:WINDIR\System32\iexpress.exe" -ArgumentList @('/N', '/Q', $sed) -Wait -PassThru -WindowStyle Hidden
if (-not (Test-Path $target)) { throw "IExpress did not produce $target (exit $($p.ExitCode))." }
Copy-Item $target $Dist -Force
$out = Join-Path $Dist 'SaturationLab-Setup.exe'
Step ("Done: {0} ({1:N0} MB)" -f $out, ((Get-Item $out).Length / 1MB))
