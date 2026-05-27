# CDC Wonder Workbench — Windows quick launcher
param(
    [int]$Port = 3848,
    [string]$Host = "127.0.0.1"
)

$ScriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
$RootDir    = Split-Path -Parent $ScriptDir

Write-Host "CDC Wonder Workbench" -ForegroundColor Cyan
Write-Host "http://${Host}:${Port}" -ForegroundColor Green

Rscript (Join-Path $ScriptDir "run_shiny.R") $Port $Host
