param(
  [string]$ProjectRoot = (Get-Location).Path
)
$ErrorActionPreference = 'Stop'
$sourceFolder = Split-Path -Parent $MyInvocation.MyCommand.Path
$project = (Resolve-Path -LiteralPath $ProjectRoot).Path
$frontend = Join-Path $project 'frontend\src'
$apiFile = Join-Path $project '04_run_api.R'
if (!(Test-Path -LiteralPath $frontend)) { throw "Not found: $frontend" }
if (!(Test-Path -LiteralPath $apiFile)) { throw "Not found: $apiFile" }
$apiText = [System.IO.File]::ReadAllText($apiFile)
$runMatches = [regex]::Matches($apiText, '(?m)^\s*pr_run\s*\(')
if ($runMatches.Count -eq 0) { throw "Cannot find final pr_run(...) call. No changes made." }
$files = @('App.tsx','App.css','DashboardBuilder.tsx','DashboardBuilder.css','AdvancedAnalysis.tsx','AdvancedAnalysis.css')
foreach ($item in $files) {
  if (!(Test-Path -LiteralPath (Join-Path $sourceFolder "frontend\src\$item"))) { throw "ZIP extraction incomplete: $item" }
}
if (!(Test-Path -LiteralPath (Join-Path $sourceFolder 'backend\analytics_addons.R'))) { throw 'Missing analytics_addons.R' }
$stamp = Get-Date -Format 'yyyyMMdd-HHmmss'
$backup = Join-Path $project "Backups\AnalyticsWorkspace-$stamp"
New-Item -Path $backup -ItemType Directory -Force | Out-Null
Copy-Item -LiteralPath $apiFile -Destination (Join-Path $backup '04_run_api.R')
foreach ($item in $files) {
  $dest = Join-Path $frontend $item
  if (Test-Path -LiteralPath $dest) { Copy-Item -LiteralPath $dest -Destination (Join-Path $backup $item) }
}
$backendFile = Join-Path $project 'analytics_addons.R'
if (Test-Path -LiteralPath $backendFile) { Copy-Item -LiteralPath $backendFile -Destination (Join-Path $backup 'analytics_addons.R') }
foreach ($item in $files) {
  Copy-Item -LiteralPath (Join-Path $sourceFolder "frontend\src\$item") -Destination (Join-Path $frontend $item) -Force
}
Copy-Item -LiteralPath (Join-Path $sourceFolder 'backend\analytics_addons.R') -Destination $backendFile -Force
if ($apiText -notmatch 'analytics_addons\.R') {
  $last = $matches[$runMatches.Count - 1]
  $prefix = 'source(file.path(project_folder, "analytics_addons.R"), local = TRUE, encoding = "UTF-8")' + "`r`n`r`n"
  $updated = $apiText.Insert($last.Index, $prefix)
  [System.IO.File]::WriteAllText($apiFile, $updated, [System.Text.UTF8Encoding]::new($false))
}
Write-Host ''
Write-Host 'Analytics Workspace consolidated upgrade installed.' -ForegroundColor Green
Write-Host "Backup: $backup"
Write-Host 'Frontend: six files copied to frontend\src'
Write-Host 'R backend: analytics_addons.R installed and sourced before pr_run'
Write-Host ''
Write-Host 'Restart Rscript 04_run_api.R, then npm run dev in frontend.'
