# Pack the ten packages this repository produces into a local folder feed:
# Fuaran.Compute.Solvers, Fuaran.Compute.Elementary, Fuaran.Compute.Distributions,
# Fuaran.Compute.LinearAlgebra, Fuaran.Compute.Regression, Fuaran.Compute.Probability,
# Fuaran.Compute.Queueing, Fuaran.Compute.VectorAlgebra, Fuaran.Compute.Numbers and Fuaran.Compute.Describe, at
# the standing <Version> in
# Directory.Build.props, in dependency order.
#
#   pwsh ./pack.ps1                 pack into ../../local-nuget-feed (the development loop's feed)
#   pwsh ./pack.ps1 -Feed <path>    pack elsewhere
#
# Releases do not come from here: a `v*` tag runs .github/workflows/publish-packages.yml.
#Requires -Version 7.0
[CmdletBinding()]
param(
    [string] $Feed = (Join-Path $PSScriptRoot '../../local-nuget-feed'),
    [string] $Configuration = 'Release'
)

$ErrorActionPreference = 'Stop'
Set-Location $PSScriptRoot
$global:LASTEXITCODE = 0

if (-not (Test-Path $Feed)) { New-Item -ItemType Directory -Force $Feed | Out-Null }
$Feed = (Resolve-Path $Feed).Path

$projects = @(
    'src/Fuaran.Compute.Solvers/Fuaran.Compute.Solvers.fsproj'
    'src/Fuaran.Compute.Elementary/Fuaran.Compute.Elementary.fsproj'
    'src/Fuaran.Compute.Distributions/Fuaran.Compute.Distributions.fsproj'
    'src/Fuaran.Compute.LinearAlgebra/Fuaran.Compute.LinearAlgebra.fsproj'
    'src/Fuaran.Compute.Regression/Fuaran.Compute.Regression.fsproj'
    'src/Fuaran.Compute.Probability/Fuaran.Compute.Probability.fsproj'
    'src/Fuaran.Compute.Queueing/Fuaran.Compute.Queueing.fsproj'
    'src/Fuaran.Compute.VectorAlgebra/Fuaran.Compute.VectorAlgebra.fsproj'
    'src/Fuaran.Compute.Numbers/Fuaran.Compute.Numbers.fsproj'
    'src/Fuaran.Compute.Describe/Fuaran.Compute.Describe.fsproj'
)

foreach ($project in $projects) {
    $global:LASTEXITCODE = 0
    dotnet pack $project -c $Configuration -o $Feed --nologo
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
}

Write-Host "packed $($projects.Count) packages to $Feed"
exit 0
