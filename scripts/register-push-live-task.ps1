# Register Windows Task Scheduler jobs for tour-split live publishes.
# Default: PGA at 9:00 PM local + DP World at 2:00 PM local.
#
#   powershell -ExecutionPolicy Bypass -File scripts/register-push-live-task.ps1
#   powershell -ExecutionPolicy Bypass -File scripts/register-push-live-task.ps1 -Tour pga -TimeLocal 21:00
#   powershell -ExecutionPolicy Bypass -File scripts/register-push-live-task.ps1 -Tour dp -TimeLocal 14:00

param(
  [ValidateSet("both", "pga", "dp", "euro")]
  [string] $Tour = "both",
  [string] $TaskName = "",
  [string] $TimeLocal = ""
)

$ErrorActionPreference = "Stop"

$repoRoot = Resolve-Path (Join-Path $PSScriptRoot "..")
$webRoot = Join-Path $repoRoot "alpha-caddie-web"
$wrapper = Join-Path $repoRoot "scripts\run-push-live-scheduled.ps1"
$logDir = Join-Path $webRoot "logs"

if (-not (Test-Path $wrapper)) {
  throw "Missing $wrapper"
}

New-Item -ItemType Directory -Force -Path $logDir | Out-Null

function Register-OneTourTask {
  param(
    [Parameter(Mandatory = $true)][string] $Name,
    [Parameter(Mandatory = $true)][string] $At,
    [Parameter(Mandatory = $true)][string] $TourArg,
    [Parameter(Mandatory = $true)][string] $Description
  )

  $action = New-ScheduledTaskAction `
    -Execute "powershell.exe" `
    -Argument "-NoProfile -ExecutionPolicy Bypass -File `"$wrapper`" -Tour $TourArg" `
    -WorkingDirectory $webRoot

  $trigger = New-ScheduledTaskTrigger -Daily -At $At

  $settings = New-ScheduledTaskSettingsSet `
    -AllowStartIfOnBatteries `
    -DontStopIfGoingOnBatteries `
    -StartWhenAvailable `
    -WakeToRun `
    -MultipleInstances IgnoreNew `
    -ExecutionTimeLimit (New-TimeSpan -Hours 3)

  $principal = New-ScheduledTaskPrincipal `
    -UserId $env:USERNAME `
    -LogonType Interactive `
    -RunLevel Limited

  Register-ScheduledTask `
    -TaskName $Name `
    -Action $action `
    -Trigger $trigger `
    -Settings $settings `
    -Principal $principal `
    -Description $Description `
    -Force | Out-Null

  Write-Host "Registered scheduled task '$Name' daily at $At local ($TourArg)."
}

$tourKey = "$Tour".Trim().ToLower()
if ($tourKey -eq "both") {
  # Replace legacy combined 9pm task with PGA-only; add DP World 2pm.
  try {
    Unregister-ScheduledTask -TaskName "AlphaCaddie-PushLive-9pmET" -Confirm:$false -ErrorAction SilentlyContinue
  } catch {}
  Register-OneTourTask `
    -Name "AlphaCaddie-PushLive-PGA-9pm" `
    -At $(if ($TimeLocal) { $TimeLocal } else { "21:00" }) `
    -TourArg "pga" `
    -Description "Alpha Caddie: npm run push:live:pga at 9pm local. Log: alpha-caddie-web/logs/push-live-pga-scheduled.log"
  Register-OneTourTask `
    -Name "AlphaCaddie-PushLive-DP-2pm" `
    -At "14:00" `
    -TourArg "dp" `
    -Description "Alpha Caddie: npm run push:live:dp at 2pm local (DP World, incl. concurrent euro slot B when available). Log: alpha-caddie-web/logs/push-live-dp-scheduled.log"
} elseif ($tourKey -in @("dp", "euro")) {
  $name = if ($TaskName) { $TaskName } else { "AlphaCaddie-PushLive-DP-2pm" }
  $at = if ($TimeLocal) { $TimeLocal } else { "14:00" }
  Register-OneTourTask -Name $name -At $at -TourArg "dp" -Description "Alpha Caddie: npm run push:live:dp daily. Log: alpha-caddie-web/logs/push-live-dp-scheduled.log"
} else {
  $name = if ($TaskName) { $TaskName } else { "AlphaCaddie-PushLive-PGA-9pm" }
  $at = if ($TimeLocal) { $TimeLocal } else { "21:00" }
  Register-OneTourTask -Name $name -At $at -TourArg "pga" -Description "Alpha Caddie: npm run push:live:pga daily. Log: alpha-caddie-web/logs/push-live-pga-scheduled.log"
}

Write-Host "Wrapper: $wrapper"
Write-Host "Logs: $logDir"
Write-Host "WakeToRun works from sleep/hibernate, not if the PC is fully powered off."
Write-Host "Remove: Unregister-ScheduledTask -TaskName 'AlphaCaddie-PushLive-PGA-9pm' -Confirm:`$false"
Write-Host "Remove: Unregister-ScheduledTask -TaskName 'AlphaCaddie-PushLive-DP-2pm' -Confirm:`$false"
