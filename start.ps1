$ErrorActionPreference = 'Stop'
$root = $PSScriptRoot
$r = Get-Command Rscript.exe -ErrorAction SilentlyContinue
if (-not $r) {
    $r = Get-ChildItem 'C:\Program Files\R' -Directory -ErrorAction SilentlyContinue | Sort-Object Name -Descending | ForEach-Object { Join-Path $_.FullName 'bin\Rscript.exe' } | Where-Object { Test-Path $_ } | Select-Object -First 1
} else { $r = $r.Source }
if (-not $r) { throw 'Rscript.exe not found. Install R or configure PATH.' }
$npm = (Get-Command npm.cmd -ErrorAction Stop).Source
if (-not (Test-Path (Join-Path $root 'frontend\node_modules'))) { throw 'Run npm ci in frontend first.' }
$backend = Join-Path $root 'backend'
$frontend = Join-Path $root 'frontend'
# Refuse to start a second instance on occupied ports.
foreach ($port in @(8000, 5173)) {
    if (Get-NetTCPConnection -LocalPort $port -State Listen -ErrorAction SilentlyContinue) { throw "Port $port is already in use. Stop the previous server first." }
}
Start-Process -FilePath $r -ArgumentList 'server.R' -WorkingDirectory $backend
Start-Process -FilePath $env:ComSpec -ArgumentList '/k', ('"' + $npm + '" run dev -- --strictPort') -WorkingDirectory $frontend
Write-Host 'Backend and frontend launched. Keep both windows open.'
Write-Host 'Open http://localhost:5173 once Vite is ready.'
