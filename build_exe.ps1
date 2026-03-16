param(
  [switch]$OneFile = $true,
  [switch]$Clean = $true,
  [string]$Name = "RLE"
)

$ErrorActionPreference = "Stop"

$projectRoot = Split-Path -Parent $MyInvocation.MyCommand.Path
Set-Location $projectRoot

$venvPython = Join-Path $projectRoot ".venv\\Scripts\\python.exe"

if (-not (Test-Path $venvPython)) {
  Write-Host "Creating venv at .venv ..."
  python -m venv .venv
}

Write-Host "Installing build dependencies ..."
& $venvPython -m pip install --upgrade pip
& $venvPython -m pip install -r requirements-build.txt

$pyiArgs = @(
  "--noconfirm"
  "--windowed"
  "--name", $Name
  "BA.py"
)

if ($Clean) {
  $pyiArgs = @("--clean") + $pyiArgs
}

if ($OneFile) {
  $pyiArgs = @("--onefile") + $pyiArgs
}

Write-Host "Building EXE ..."
& $venvPython -m PyInstaller @pyiArgs

$distExe = Join-Path $projectRoot ("dist\\{0}.exe" -f $Name)
if (Test-Path $distExe) {
  Write-Host ""
  Write-Host "Built: $distExe"
} else {
  Write-Host ""
  Write-Host "Build finished, but EXE not found at: $distExe"
  Write-Host "Check the dist/ folder for output."
}
