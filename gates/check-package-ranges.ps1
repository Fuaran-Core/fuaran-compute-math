# The version each package asks of its siblings, read from the packages themselves
# (docs/decisions/D1000012.2.md). Packs every packable project under src/ from the build that stands,
# opens each .nupkg, and holds its dependencies on this repository's other packages to one rule:
#
#   * a sibling whose project file grants this package its internals is asked for at EXACTLY the
#     standing version, `[0.57.0]`;
#   * any other sibling is asked for at the standing version or later, `0.57.0`.
#
# Directory.Build.targets writes the exact ranges through items the SDK does not promise to keep, so a
# newer SDK could drop them with no error. This check is what notices.
#
#   pwsh ./gates/check-package-ranges.ps1 -Configuration Release     (after a build in that configuration)
#Requires -Version 7.0
[CmdletBinding()]
param(
    [ValidateSet('Debug', 'Release')]
    [string] $Configuration = 'Debug'
)

$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
Set-Location $root
Add-Type -AssemblyName System.IO.Compression.FileSystem

$version = ([xml](Get-Content -Raw Directory.Build.props)).Project.PropertyGroup.Version | Where-Object { $_ } | Select-Object -First 1
if (-not $version) { Write-Host 'Directory.Build.props declares no <Version>'; exit 1 }

# What each project file says: the siblings it references, and the assemblies it grants its internals.
$projects = @{}
foreach ($file in Get-ChildItem -Path src -Recurse -Filter *.fsproj) {
    $xml = [xml](Get-Content -Raw $file.FullName)
    $projects[$file.BaseName] = @{
        References = @($xml.SelectNodes('//ProjectReference') | ForEach-Object { [IO.Path]::GetFileNameWithoutExtension(($_.Include -replace '\\', '/')) })
        Grants     = @($xml.SelectNodes('//InternalsVisibleTo') | ForEach-Object { $_.Include })
    }
}

$out = Join-Path ([IO.Path]::GetTempPath()) "package-ranges-$([guid]::NewGuid().ToString('N'))"
$findings = @()
$exact = 0
try {
    $global:LASTEXITCODE = 0
    dotnet pack Fuaran.Compute.Math.slnx -c $Configuration --no-build --nologo -v quiet -o $out
    if ($LASTEXITCODE -ne 0) { Write-Host "dotnet pack failed (exit $LASTEXITCODE)"; exit $LASTEXITCODE }

    foreach ($id in ($projects.Keys | Sort-Object)) {
        $package = Join-Path $out "$id.$version.nupkg"
        if (-not (Test-Path -LiteralPath $package)) { $findings += "${id}: no package at $version was packed"; continue }

        $zip = [IO.Compression.ZipFile]::OpenRead($package)
        try {
            $reader = [IO.StreamReader]::new(($zip.Entries | Where-Object { $_.FullName -eq "$id.nuspec" }).Open())
            try { $nuspec = [xml]$reader.ReadToEnd() } finally { $reader.Dispose() }
        }
        finally { $zip.Dispose() }

        $asked = @{}
        foreach ($d in $nuspec.SelectNodes("//*[local-name()='dependency']")) { $asked[$d.id] = $d.version }

        foreach ($sibling in $projects[$id].References) {
            $reads = $projects[$sibling].Grants -contains $id
            $want = if ($reads) { "[$version]" } else { $version }
            if ($asked[$sibling] -ne $want) {
                $why = if ($reads) { "reads $sibling's internals" } else { "reads only $sibling's public surface" }
                $findings += "$id $why, so it must ask for '$want'; its package asks for '$($asked[$sibling])'"
            }
            elseif ($reads) { $exact++ }
        }
        foreach ($sibling in $asked.Keys | Where-Object { $projects.ContainsKey($_) -and $projects[$id].References -notcontains $_ }) {
            $findings += "$id asks for $sibling, which its project file does not reference"
        }
    }
}
finally {
    if (Test-Path -LiteralPath $out) { Remove-Item -Recurse -Force -LiteralPath $out }
}

if ($findings.Count -gt 0) {
    $findings | ForEach-Object { Write-Host "package range: $_" -ForegroundColor Red }
    Write-Host "$($findings.Count) package range(s) are wrong. Remedy: Directory.Build.targets writes the exact ranges; see docs/decisions/D1000012.2.md."
    exit 1
}
Write-Host "package ranges: $($projects.Count) packages at $version, $exact exact sibling version(s)"
exit 0
