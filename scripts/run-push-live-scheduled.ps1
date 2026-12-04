# Invoked by Windows Task Scheduler (optional local backup for push:live).
param(
  [ValidateSet("", "pga", "dp", "euro", "both")]
  [string] $Tour = ""
)

$ErrorActionPreference = "Continue"

$repoRoot = Resolve-Path (Join-Path $PSScriptRoot "..")
$webRoot = Join-Path $repoRoot "alpha-caddie-web"
$pushPs1 = Join-Path $repoRoot "scripts\refresh-history-and-push.ps1"
$logDir = Join-Path $webRoot "logs"
New-Item -ItemType Directory -Force -Path $logDir | Out-Null

$tourNorm = "$Tour".Trim().ToLower() -replace "[\s_-]", ""
if ($tourNorm -in @("dp", "dpworld", "euro", "european")) {
  $tourArg = "dp"
  $logName = "push-live-dp-scheduled.log"
  $tourLabel = "DP World"
} elseif ($tourNorm -in @("pga", "pgatour")) {
  $tourArg = "pga"
  $logName = "push-live-pga-scheduled.log"
  $tourLabel = "PGA"
} else {
  $tourArg = ""
  $logName = "push-live-scheduled.log"
  $tourLabel = "both tours"
}
$log = Join-Path $logDir $logName

function Write-Log([string] $msg) {
  Add-Content -Path $log -Value $msg -Encoding utf8
}

$stamp = Get-Date -Format "yyyy-MM-dd HH:mm:ss zzz"
Write-Log ""
Write-Log "===== $stamp ($tourLabel) ====="

$env:Path =
  [Environment]::GetEnvironmentVariable("Path", "Machine") + ";" +
  [Environment]::GetEnvironmentVariable("Path", "User")

$nodeCandidates = @(
  (Get-Command node.exe -ErrorAction SilentlyContinue | Select-Object -ExpandProperty Source -ErrorAction SilentlyContinue),
  (Join-Path $env:LOCALAPPDATA "Programs\cursor\resources\app\resources\helpers\node.exe"),
  (Join-Path $env:ProgramFiles "nodejs\node.exe")
) | Where-Object { $_ -and (Test-Path -LiteralPath $_) }
if ($nodeCandidates) {
  # Where-Object returns a bare string when one path matches; indexing that
  # string yields "C" and drops node from PATH for the scheduled publish.
  $nodeDir = Split-Path -Parent @($nodeCandidates)[0]
  $env:Path = "$nodeDir;" + $env:Path
  Write-Log "node: $($nodeCandidates[0])"
} else {
  Write-Log "WARN: node.exe not found on PATH or Cursor helpers"
}

Write-Log "cwd: $webRoot"
Write-Log "tour: $(if ($tourArg) { $tourArg } else { 'both' })"
Write-Log "script: $pushPs1"

$code = 1
$stdoutTmp = Join-Path $logDir ("push-live-" + [guid]::NewGuid().ToString("n") + ".out.log")
$stderrTmp = Join-Path $logDir ("push-live-" + [guid]::NewGuid().ToString("n") + ".err.log")
try {
  $argList = "-NoProfile -ExecutionPolicy Bypass -File `"$pushPs1`" -LiveWeekOnly -PullFirst"
  if ($tourArg) { $argList += " -Tour $tourArg" }
  $p = Start-Process -FilePath "powershell.exe" -ArgumentList $argList -WorkingDirectory $webRoot -Wait -PassThru -NoNewWindow -RedirectStandardOutput $stdoutTmp -RedirectStandardError $stderrTmp
  if (Test-Path $stdoutTmp) { Get-Content $stdoutTmp -ErrorAction SilentlyContinue | Add-Content -Path $log -Encoding utf8 }
  if (Test-Path $stderrTmp) { Get-Content $stderrTmp -ErrorAction SilentlyContinue | Add-Content -Path $log -Encoding utf8 }
  $code = [int]$p.ExitCode
} catch {
  Write-Log "FATAL: $($_.Exception.Message)"
  $code = 1
} finally {
  Remove-Item $stdoutTmp, $stderrTmp -Force -ErrorAction SilentlyContinue
}

Write-Log "EXIT $code"
exit $code
