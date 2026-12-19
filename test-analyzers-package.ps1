# Packs SafetyFirst.Analyzers into artifacts/analyzers, restores it into AnalyzerPackageTests, and checks that
# the fsharp-analyzers tool from dotnet-tools.json loads the packaged DLL and reports every rule.
param([string]$Version = '0.0.0-local')

$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true

Push-Location $PSScriptRoot
try {
  # A REPACK REUSES THE VERSION NUMBER, SO EVICT THE CACHED COPY OR RESTORE KEEPS THE STALE ONE.
  Remove-Item artifacts/analyzers, artifacts/analyzer-packages/safetyfirst.analyzers -Recurse -Force -ErrorAction SilentlyContinue

  dotnet pack SafetyFirst.Analyzers/SafetyFirst.Analyzers.fsproj -c Release -o artifacts/analyzers -p:Version=$Version -p:ContinuousIntegrationBuild=true
  dotnet restore AnalyzerPackageTests/AnalyzerPackageTests.fsproj --force -p:SafetyFirstAnalyzersVersion=$Version
  dotnet tool restore

  $analyzersPath = "artifacts/analyzer-packages/safetyfirst.analyzers/$($Version.ToLowerInvariant())/analyzers/dotnet/fs"
  if (-not (Test-Path "$analyzersPath/SafetyFirst.Analyzers.dll")) { throw "The package has no $analyzersPath/SafetyFirst.Analyzers.dll" }

  # FINDINGS ARE WARNINGS AND INFOS, WHICH EXIT 0; A NON-ZERO EXIT MEANS THE TOOL LOADED NO ANALYZER OR FAILED.
  $output = dotnet fsharp-analyzers --project AnalyzerPackageTests/AnalyzerPackageTests.fsproj -p TargetFramework=netstandard2.0 --analyzers-path $analyzersPath 2>&1 | Out-String

  $expected = Select-String -Path AnalyzerPackageTests/Sample.fs -Pattern '// (SF\d{4})$' |
    ForEach-Object { "$($_.Matches[0].Groups[1].Value) on line $($_.LineNumber)" }
  $actual = [regex]::Matches($output, 'Sample\.fs\((\d+),\d+\): \w+ (SF\d{4})') |
    ForEach-Object { "$($_.Groups[2].Value) on line $($_.Groups[1].Value)" }

  $diff = Compare-Object @($expected) @($actual)
  if ($diff) {
    Write-Output $output
    throw "Findings differ from Sample.fs's comments. Missing: $(($diff | Where-Object SideIndicator -eq '<=').InputObject -join ', '). Unexpected: $(($diff | Where-Object SideIndicator -eq '=>').InputObject -join ', ')."
  }
  Write-Output "The packaged analyzer reported $($expected.Count) findings, as expected: $($expected -join ', ')."
}
finally {
  Pop-Location
}
