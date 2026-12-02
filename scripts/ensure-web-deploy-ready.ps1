param(
  [Parameter(Mandatory = $true)][string] $RepoRoot,
  [Parameter(Mandatory = $true)][string] $WebRoot
)

$ErrorActionPreference = "Stop"

function Bump-AlphaCaddieAppJsCache([string] $AlphaCaddieWebRoot) {
  $idx = Join-Path $AlphaCaddieWebRoot "index.html"
  if (-not (Test-Path $idx)) { return $false }
  $enc = New-Object System.Text.UTF8Encoding $false
  $c = [System.IO.File]::ReadAllText($idx, $enc)
  if ($c -notmatch 'app\.js\?v=(\d+)') { return $false }
  $n = [int]$Matches[1]
  $n2 = $n + 1
  $c2 = [regex]::Replace($c, 'app\.js\?v=\d+', "app.js?v=$n2")
  [System.IO.File]::WriteAllText($idx, $c2, $enc)
  Write-Host "Bumped alpha-caddie-web/index.html app.js cache to v=$n2"
  return $true
}

function Resolve-NodeExeLocal {
  $cmd = Get-Command node.exe -ErrorAction SilentlyContinue
  if ($cmd -and $cmd.Source) { return [string]$cmd.Source }
  if ($cmd -and $cmd.Path) { return [string]$cmd.Path }
  $c = Join-Path $env:LOCALAPPDATA "Programs\cursor\resources\app\resources\helpers\node.exe"
  if (Test-Path -LiteralPath $c) { return $c }
  throw "node.exe not found"
}

function Invoke-NpmRun([string] $ScriptName) {
  $npmCmd = Get-Command npm.cmd -ErrorAction SilentlyContinue
  if (-not $npmCmd) { $npmCmd = Get-Command npm -ErrorAction SilentlyContinue }
  if ($npmCmd) {
    $exe = if ($npmCmd.Path) { $npmCmd.Path } else { $npmCmd.Source }
    & $exe run $ScriptName
    return $LASTEXITCODE
  }
  $node = Resolve-NodeExeLocal
  & $node --run $ScriptName
  return $LASTEXITCODE
}

Push-Location $WebRoot
try {
  Write-Host "Running verify:web-deploy ..."
  # Soft mode: thin player/season canaries warn instead of fail (same as push:live refresh).
  # Never abort the commit/push on verify:web-deploy - mid-tournament data often lags live feeds.
  $prevSoft = $env:GOLF_LIVE_VALIDATE_SOFT
  $env:GOLF_LIVE_VALIDATE_SOFT = "1"
  try {
    $code = Invoke-NpmRun "verify:web-deploy"
  } finally {
    if ($null -eq $prevSoft) {
      Remove-Item Env:\GOLF_LIVE_VALIDATE_SOFT -ErrorAction SilentlyContinue
    } else {
      $env:GOLF_LIVE_VALIDATE_SOFT = $prevSoft
    }
  }
  if ($code -ne 0) {
    Write-Warning "verify:web-deploy exited $code - continuing publish anyway"
  }

  # Hard gate: stale tracker / hybrid Live Stats / last-week Odds Screen must not publish.
  Write-Host "Running verify:live-publish (hard) ..."
  if (-not $env:GOLF_REQUIRE_LIVE_PUBLISH_INVARIANTS) {
    $env:GOLF_REQUIRE_LIVE_PUBLISH_INVARIANTS = "1"
  }
  # Tour-split local publishes often set this to 0; keep soft unless explicitly required.
  $code2 = Invoke-NpmRun "verify:live-publish"
  if ($code2 -ne 0) {
    if ("$env:GOLF_REQUIRE_LIVE_PUBLISH_INVARIANTS".Trim() -eq "0") {
      Write-Warning "verify:live-publish exited $code2 - continuing (GOLF_REQUIRE_LIVE_PUBLISH_INVARIANTS=0)."
    } else {
      throw "verify:live-publish failed - refusing to commit/push stale tracker, Odds Screen, or hybrid Live Stats. Fix with npm run refresh:live then retry push:live."
    }
  }
} finally {
  Pop-Location
}

$staged = @(& git -C $RepoRoot diff --cached --name-only 2>$null)
$appJsStaged = $staged | Where-Object { $_ -replace '\\', '/' -eq 'alpha-caddie-web/app.js' }
$indexStaged = $staged | Where-Object { $_ -replace '\\', '/' -eq 'alpha-caddie-web/index.html' }

if ($appJsStaged -and -not $indexStaged) {
  if (Bump-AlphaCaddieAppJsCache $WebRoot) {
    git -C $RepoRoot add -f -- "alpha-caddie-web/index.html"
  }
}
