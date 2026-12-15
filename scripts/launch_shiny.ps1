# Portable Windows launcher for the OpenSDTM-R Shiny studio.
# Resolves Rscript.exe from -RscriptPath, PATH, R_HOME, or a nearby R installation.
param(
  [string]$RscriptPath = "",
  [int]$Port = 3838,
  [string]$ListenHost = "127.0.0.1",
  [ValidateSet("true", "false", "True", "False")]
  [string]$LaunchBrowser = "true"
)

$ErrorActionPreference = "Stop"

function Resolve-Rscript {
  param([string]$Explicit)

  if ($Explicit) {
    if (Test-Path -LiteralPath $Explicit) {
      return (Resolve-Path -LiteralPath $Explicit).Path
    }
    throw "Rscript was not found at -RscriptPath."
  }

  $command = Get-Command Rscript.exe -ErrorAction SilentlyContinue
  if (-not $command) {
    $command = Get-Command Rscript -ErrorAction SilentlyContinue
  }
  if ($command -and $command.Source) {
    return $command.Source
  }

  if ($env:R_HOME) {
    $fromHome = Join-Path $env:R_HOME "bin\Rscript.exe"
    if (Test-Path -LiteralPath $fromHome) {
      return (Resolve-Path -LiteralPath $fromHome).Path
    }
  }

  $roots = New-Object System.Collections.Generic.List[string]
  foreach ($base in @($env:ProgramFiles, ${env:ProgramFiles(x86)}, $env:LOCALAPPDATA)) {
    if ([string]::IsNullOrWhiteSpace($base)) {
      continue
    }
    $roots.Add((Join-Path $base "R"))
    $roots.Add((Join-Path $base "Programs\R"))
  }

  Get-PSDrive -PSProvider FileSystem | ForEach-Object {
    if ($_.Root -match '^[A-Za-z]:\\$') {
      $roots.Add((Join-Path $_.Root "R"))
      $roots.Add((Join-Path $_.Root "Program Files\R"))
    }
  }

  $found = New-Object System.Collections.Generic.List[string]
  foreach ($root in ($roots | Select-Object -Unique)) {
    if (-not (Test-Path -LiteralPath $root)) {
      continue
    }
    $versions = Get-ChildItem -LiteralPath $root -Directory -Filter "R-*" -ErrorAction SilentlyContinue
    foreach ($version in $versions) {
      $exe = Join-Path $version.FullName "bin\Rscript.exe"
      if (Test-Path -LiteralPath $exe) {
        $found.Add($exe)
      }
    }
  }

  if ($found.Count -gt 0) {
    $best = $found | Sort-Object {
      if ($_ -match 'R-(\d+)\.(\d+)\.(\d+)') {
        [version]("{0}.{1}.{2}" -f $Matches[1], $Matches[2], $Matches[3])
      } else {
        [version]"0.0.0"
      }
    } -Descending | Select-Object -First 1
    return $best
  }

  throw "Rscript.exe was not found. Install R, add it to PATH, or pass -RscriptPath."
}

$here = Split-Path -Parent $MyInvocation.MyCommand.Path
$launcher = Join-Path $here "launch_shiny.R"
if (-not (Test-Path -LiteralPath $launcher)) {
  throw "launch_shiny.R is not next to this script."
}

$browser = $LaunchBrowser.ToLowerInvariant()
$rscript = Resolve-Rscript -Explicit $RscriptPath
& $rscript $launcher "--port" "$Port" "--host" $ListenHost "--launch-browser" $browser
exit $LASTEXITCODE
