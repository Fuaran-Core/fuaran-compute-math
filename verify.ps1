# fuaran-compute-math — the repository's verify gate: the "is the repo green" command.
# Format check, publication-boundary sweep, build, package-range check and the Expecto suite (whose node leg compiles the
# law families with Fable and holds every law-vector document byte for byte under node), in that
# order; a non-zero exit on the first failing stage.
#
#   pwsh ./verify.ps1                                     the full gate
#   pwsh ./verify.ps1 -SkipFormatCheck                    skip the Fantomas check
#   pwsh ./verify.ps1 -Configuration Release              the build and the suite in Release
#Requires -Version 7.0
[CmdletBinding()]
param(
    [switch] $SkipFormatCheck,
    # The configuration the solution is built in and the suite runs in. Debug stays the default, so a
    # contributor's command is unchanged; ci runs both, and publish-packages runs
    # `-Configuration Release` and then packs `--no-build` from that same output, so the bytes the
    # gate verified are the bytes that ship. A Release-only red (an optimiser-sensitive answer) then
    # shows on the commit that caused it, not on a tag push.
    [ValidateSet('Debug', 'Release')]
    [string] $Configuration = 'Debug',
    # The only lane: this repository's suite is small enough to run whole on every change. Accepted so
    # that a caller naming the lane explicitly reads the same as one that does not.
    [ValidateSet('full')]
    [string] $Lane = 'full'
)

$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [System.Text.Encoding]::UTF8
Set-Location $PSScriptRoot

function Fail-GateLeg([string] $Leg, [string] $Step, [int] $Code) {
    $exitCode = if ($Code -ne 0) { $Code } else { 1 }
    Write-Host "GATE-LEG $Leg passed=0 failed=1"
    Write-Host "== verify FAILED at: $Step (exit $exitCode)" -ForegroundColor Red
    exit $exitCode
}

# Seeded because `$LASTEXITCODE` is $null until a native command runs, and seeded GLOBALLY: a plain
# `$LASTEXITCODE = 0` creates a script-scope copy that shadows the global one whenever this script
# runs in a child scope (invoked with `&`), and every stage check below would then read a stale 0.
$global:LASTEXITCODE = 0
dotnet tool restore
if ($LASTEXITCODE -ne 0) { Fail-GateLeg 'tool-restore' 'dotnet tool restore' $LASTEXITCODE }
Write-Host 'GATE-LEG tool-restore passed=1 failed=0'

if (-not $SkipFormatCheck) {
    $global:LASTEXITCODE = 0
    dotnet fantomas --check src tests
    if ($LASTEXITCODE -ne 0) {
        Write-Host '==== verify: fantomas format-check FAILED (run ./run.ps1 to format)' -ForegroundColor Red
        Fail-GateLeg 'fantomas' 'fantomas format-check' $LASTEXITCODE
    }
    Write-Host 'GATE-LEG fantomas passed=1 failed=0'
}

# The publication boundary: this repository is public, and no tracked file may name anything a
# reader outside it cannot look up.
$global:LASTEXITCODE = 0
pwsh -NoProfile -File ./gates/check-publication-boundary.ps1
if ($LASTEXITCODE -ne 0) {
    Write-Host '==== verify: the publication-boundary sweep FAILED' -ForegroundColor Red
    Fail-GateLeg 'publication-boundary' 'publication-boundary sweep' $LASTEXITCODE
}
Write-Host 'GATE-LEG publication-boundary passed=1 failed=0'

$global:LASTEXITCODE = 0
dotnet build Fuaran.Compute.Math.slnx --nologo -c $Configuration
if ($LASTEXITCODE -ne 0) { Fail-GateLeg 'build' 'dotnet build Fuaran.Compute.Math.slnx' $LASTEXITCODE }
Write-Host 'GATE-LEG build passed=1 failed=0'

# The versions the packages ask of one another, read from the packages (docs/decisions/D1000012.2.md).
$global:LASTEXITCODE = 0
pwsh -NoProfile -File ./gates/check-package-ranges.ps1 -Configuration $Configuration
if ($LASTEXITCODE -ne 0) {
    Write-Host '==== verify: the package-range check FAILED' -ForegroundColor Red
    Fail-GateLeg 'package-ranges' 'package-range check' $LASTEXITCODE
}
Write-Host 'GATE-LEG package-ranges passed=1 failed=0'

$testDll = Join-Path $PSScriptRoot "tests/Fuaran.Compute.Math.Tests/bin/$Configuration/net10.0/Fuaran.Compute.Math.Tests.dll"
if (-not (Test-Path -LiteralPath $testDll)) {
    Write-Host "==== verify: test dll not found at $testDll" -ForegroundColor Red
    Fail-GateLeg 'expecto' 'locate test dll' 1
}

$global:LASTEXITCODE = 0
& dotnet $testDll
if ($LASTEXITCODE -ne 0) { Fail-GateLeg 'expecto' 'Expecto suite' $LASTEXITCODE }
Write-Host 'GATE-LEG expecto passed=1 failed=0'

Write-Host "==== verify: fuaran-compute-math green ($Configuration)" -ForegroundColor Green
exit 0
