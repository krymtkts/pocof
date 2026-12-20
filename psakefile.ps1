[Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSUseDeclaredVarsMoreThanAssignments', 'TargetFrameworks',
    Justification = 'psake exposes this property to task script blocks.')]
[Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSUseDeclaredVarsMoreThanAssignments', 'ModuleManifestPath',
    Justification = 'psake exposes this property to task script blocks.')]
[Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSUseDeclaredVarsMoreThanAssignments', 'TestResultsRootPath',
    Justification = 'psake exposes this property to task script blocks.')]
[Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSUseDeclaredVarsMoreThanAssignments', 'ChangelogPath',
    Justification = 'psake exposes this property to task script blocks.')]
[Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSUseDeclaredVarsMoreThanAssignments', 'FullChangelogUrl',
    Justification = 'psake exposes this property to task script blocks.')]
[Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSUseDeclaredVarsMoreThanAssignments', 'ModuleManifest',
    Justification = 'psake exposes this property to task script blocks.')]
[Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSUseDeclaredVarsMoreThanAssignments', 'set',
    Justification = 'ForEach-Object initializes the set in Begin and consumes it in Process and End.')]
param ()

Properties {
    if (-not $Stage) {
        $Stage = 'Debug'
    }
    if ($DryRun -eq $null) {
        $DryRun = $true
    }
    $ModuleName = Get-ChildItem ./src/*/*.psd1 | Select-Object -ExpandProperty BaseName
    $ModuleSrcPath = Resolve-Path "./src/${ModuleName}/"
    $ProjectPath = Resolve-Path "${ModuleSrcPath}/${ModuleName}.fsproj"
    $ModuleVersion = ($ProjectPath | Select-Xml '//Version/text()').Node.Value
    $TargetFrameworks = ($ProjectPath | Select-Xml '//TargetFrameworks/text()').Node.Value -split ';'
    $ModulePublishPath = Join-Path $PSScriptRoot "publish/${ModuleName}/"
    $ModuleManifestPath = "${ModulePublishPath}/${ModuleName}.psd1"
    $TestResultsRootPath = "./src/${ModuleName}.Test/TestResults/"
    $ChangelogPath = Join-Path $PSScriptRoot 'CHANGELOG.md'
    $FullChangelogUrl = "https://github.com/krymtkts/${ModuleName}/blob/main/CHANGELOG.md"
    $ModuleManifest = Get-Item -LiteralPath (Join-Path $ModuleSrcPath "$ModuleName.psd1")

    "Module: ${ModuleName} ver${ModuleVersion} root=${ModuleSrcPath} publish=${ModulePublishPath}"
}

Task default -Depends TestAll

# NOTE: I don't know why, but if I add Lint before E2ETest, the module import will be doubled.
Task TestAll -Depends Init, Build, UnitTest, E2ETest, Lint

Task Init {
    'Init is running!'
    dotnet tool restore
}

Task Clean {
    'Clean is running!'
    Get-Module $ModuleName -All | Remove-Module -Force -ErrorAction SilentlyContinue
    @(
        "./src/*/*/${Stage}"
        "${ModulePublishPath}/*"
    ) | Remove-Item -Recurse -Force -ErrorAction SilentlyContinue -Exclude .gitignore, .gitkeep
}

function Get-ValidMarkdownCommentHelp {
    if (Get-Command Measure-PlatyPSMarkdown -ErrorAction SilentlyContinue) {
        $help = Measure-PlatyPSMarkdown "./docs/${ModuleName}/*.md" | Where-Object Filetype -Match CommandHelp
        $validations = $help.FilePath | Test-MarkdownCommandHelp -DetailView
        if (-not $validations.IsValid) {
            $validations.Messages | Where-Object { $_ -notlike 'PASS:*' } | Write-Error
            throw 'Invalid markdown help files.'
        }
        $help
    }
    else {
        Write-Warning 'PlatyPS is not installed.'
    }
}

Task Lint {
    # F# analysis
    dotnet fantomas check ./src
    if (-not $?) {
        throw 'dotnet fantomas failed.'
    }
    $analyzerPath = dotnet build $ModuleSrcPath -f 'netstandard2.0' --getProperty:PkgIonide_Analyzers
    Get-ChildItem './src/*/*.fsproj' | ForEach-Object {
        dotnet fsharp-analyzers --project $_ --analyzers-path $analyzerPath --report "analysis/$($_.BaseName)-report.sarif" --code-root src --exclude-files '**/obj/**/*' '**/bin/**/*'
        if (-not $?) {
            throw "dotnet fsharp-analyzers for $($_.BaseName) failed."
        }
    }

    # PowerShell analysis
    @('./psakefile.ps1', "./tests/${ModuleName}.Tests.ps1") | ForEach-Object {
        $warn = Invoke-ScriptAnalyzer -Path $_ -Settings ./PSScriptAnalyzerSettings.psd1
        if ($warn) {
            $warn
            throw "Invoke-ScriptAnalyzer for ${_} failed."
        }
    }
    Assert-KeepAChangelogReleaseMetadata -Path $ChangelogPath -Version 'Unreleased'
    Get-ValidMarkdownCommentHelp | Out-Null
}

function Get-FullModuleVersion {
    param (
        [Parameter(Mandatory, Position = 0, ValueFromPipeline)]
        [ValidateNotNull()]
        [psobject]
        $Module
    )
    # NOTE: Short hand operator is not supported in PowerShell 5.1.
    "$(if ($Module.ModuleVersion) { $Module.ModuleVersion } else { $Module.Version })$(if ($Module.PrivateData.PSData.Prerelease) { "-$($Module.PrivateData.PSData.Prerelease)" } else { '' })"
}

Task Build -Depends Clean {
    'Build command let!'
    $module = Import-PowerShellDataFile "${ModuleSrcPath}/${ModuleName}.psd1"
    $ManifestModuleVersion = $module | Get-FullModuleVersion
    if ($ManifestModuleVersion -ne $ModuleVersion) {
        throw "Version inconsistency between Module manifest (.psd1) and project (.fsproj). .psd1: ${ManifestModuleVersion}, .fsproj: ${ModuleVersion}"
    }
    dotnet build -c $Stage
    if (-not $?) {
        throw 'dotnet build failed.'
    }
    $TargetFrameworks | ForEach-Object {
        "Build ${ModuleName} ver${ModuleVersion} for target framework: ${_}"
        dotnet publish -c $Stage -f $_ $ModuleSrcPath
        if (-not $?) {
            throw 'dotnet publish failed.'
        }
    }
    "Completed to build ${ModuleName} ver${ModuleVersion}"
}

Task UnitTest {
    Remove-Item "${TestResultsRootPath}/*" -Recurse -ErrorAction SilentlyContinue
    $TargetFrameworks | ForEach-Object {
        "Run unit tests for target framework: ${_}"
        # NOTE: The test assembly always targets net11.0.
        # NOTE: So label each report with the pocof target framework selected by the project reference.
        if ($env:GITHUB_ACTIONS -eq 'true' -and $env:GITHUB_STEP_SUMMARY) {
            Add-Content -Path $env:GITHUB_STEP_SUMMARY -Value @(
                ''
                "## pocof target framework: ${_}"
                ''
            )
        }
        # NOTE: With optimization disabled, F# can retain calls to inline helpers so coverage tools can measure their bodies.
        #       A probe retained the call with SDK 10.0.405 and expanded it with 10.0.303.
        #       This lets our Debug builds measure those helpers without conditional inline directives.
        dotnet test --project "./src/${ModuleName}.Test/${ModuleName}.Test.fsproj" `
            -p:TestTargetFramework=$_ `
            --results-directory "${TestResultsRootPath}" `
            --output Detailed `
            --report-gh `
            --coverlet `
            --coverlet-include '[pocof]*' `
            --coverlet-output-format cobertura `
            --hangdump `
            --hangdump-timeout 20s `
            --hangdump-type Full
        if (-not $?) {
            throw "dotnet test failed for target framework: ${_}"
        }
        Move-Item "${TestResultsRootPath}/coverage.cobertura.*.xml" "${TestResultsRootPath}/coverage.${_}.cobertura.xml" -Force
    }
}

Task Coverage -Depends UnitTest {
    Remove-Item ./coverage/* -Recurse -Force -ErrorAction SilentlyContinue
    dotnet reportgenerator -reports:"${TestResultsRootPath}/coverage.*.cobertura.xml" -targetdir:'coverage' -reporttypes:Html
}

Task WorkflowTest {
    if (-not (Get-Command act -ErrorAction SilentlyContinue)) {
        throw 'act is not installed. Read https://github.com/nektos/act and install it.'
    }
    act pull_request --verbose --platform ubuntu-latest=catthehacker/ubuntu:pwsh-latest
}

Task Benchmark {
    # NOTE: ex) invoke-psake -taskList Benchmark -parameters @{Filter='*invokeAction*';TestTargetFramework='net8.0'}
    dotnet run --project ./src/pocof.Benchmark -c Release --filter $Filter -p:TestTargetFramework=$TestTargetFramework
}

Task MemoryLayout {
    # NOTE: ex) Invoke-psake -taskList MemoryLayout -parameters @{'Group'='Pocof';}
    dotnet run --project ./src/pocof.Inspector $Group
}

Task Import -Depends Build {
    "Import ${ModuleName} ver${ModuleVersion}"
    if ( -not ($ModuleName -and $ModuleVersion)) {
        throw "ModuleName or ModuleVersion not defined. ${ModuleName}, ${ModuleVersion}"
    }
    $module = Get-ChildItem $ModuleManifestPath
    if (-not $module) {
        throw "Module manifest not found. $($module.ModuleBase)/*.psd1"
    }
    Test-ModuleManifest -Path $module -ErrorAction Stop
    $module | Import-Module -Global -Verbose
}

Task E2ETest -Depends Import {
    $result = Invoke-Pester -PassThru
    if ($result.Failed) {
        throw 'Invoke-Pester failed.'
    }
}

Task ExternalHelp {
    $help = Get-ValidMarkdownCommentHelp
    # NOTE: ex) Invoke-psake -taskList ExternalHelp -parameters @{'SkipUpdateMarkdown'=$true;}
    # NOTE: Regenerating markdown command help sometimes causes unintended modifications.
    if (-not $SkipUpdateMarkdown) {
        $help.FilePath | Update-MarkdownCommandHelp -NoBackup
    }
    $help.FilePath | Import-MarkdownCommandHelp | Export-MamlCommandHelp -OutputFolder ./src/ -Force | Out-Null
}

Task ReleaseNotes {
    'Syncing module manifest ReleaseNotes from CHANGELOG.md.'

    $releaseNotes = Get-KeepAChangelogManifestReleaseNotes -Path $ChangelogPath -Version $ModuleVersion -FullChangelogUrl $FullChangelogUrl
    Set-KeepAChangelogManifestReleaseNotes -ManifestPath $ModuleManifest.FullName -ReleaseNotes $releaseNotes
}

Task ValidateReleaseMetadata {
    'Validating release metadata.'

    Assert-KeepAChangelogReleaseMetadata -Version $ModuleVersion -ReleaseTag $ReleaseTag
}

Task ReleaseTag -Depends ValidateReleaseMetadata {
    'Creating a signed release tag from CHANGELOG.md.'

    $run = {
        param(
            [Parameter(Mandatory)]
            [ValidateNotNull()]
            [scriptblock] $Command,

            [Parameter(Mandatory)]
            [ValidateNotNullOrEmpty()]
            [string] $FailureMessage
        )

        $output = @(
            & $Command 2>&1 |
                ForEach-Object { "$_" } |
                Where-Object { -not [string]::IsNullOrWhiteSpace($_) }
        )
        if (-not $LASTEXITCODE) {
            return , $output
        }
        if ($output.Count -eq 0) {
            throw $FailureMessage
        }
        throw "$FailureMessage`n$($output -join "`n")"
    }

    $gitReleaseTag = ($ReleaseTag -replace '^refs/tags/', '').Trim()
    $statusOutput = & $run { git status --porcelain=v1 --untracked-files=all } 'Failed to inspect git working tree status.'
    if ($statusOutput.Count -gt 0) {
        throw "Git working tree must be clean before release tagging. Remaining changes: $($statusOutput -join '; ')"
    }

    $existingTag = & $run { git tag --list $gitReleaseTag } "Failed to inspect local release tag '$gitReleaseTag'."
    if ($existingTag.Count -gt 0) {
        throw "Local release tag '$gitReleaseTag' already exists."
    }

    $releaseNotes = Get-KeepAChangelogEntry -Path $ChangelogPath -ReleaseTag $ReleaseTag
    $tagMessage = if ($releaseNotes.EndsWith("`n")) { $releaseNotes } else { "$releaseNotes`n" }
    & $run {
        git tag --sign --cleanup=verbatim $gitReleaseTag --message $tagMessage
    } "Failed to create signed release tag '$gitReleaseTag'." | Out-Null

    Write-Host "Created local signed release tag '$gitReleaseTag'." -ForegroundColor Green
}

Task Release -Depends TestAll {
    "Release ${ModuleName}! version=${ModuleVersion} dryrun=${DryRun}"

    if ( $Stage -ne 'Release' ) {
        throw "Stage must be 'Release' for publishing. Current stage: $Stage"
    }

    $module = Import-PowerShellDataFile $ModuleManifestPath
    $ManifestModuleVersion = $module | Get-FullModuleVersion
    if ($ManifestModuleVersion -ne $ModuleVersion) {
        throw "Version inconsistency between Module manifest (.psd1) and project (.fsproj). .psd1: ${ManifestModuleVersion}, .fsproj: ${ModuleVersion}"
    }

    $Params = @{
        Path = $ModulePublishPath
        Repository = 'PSGallery'
        ApiKey = ConvertFrom-SecureString $ApiKey -AsPlainText
        WhatIf = $DryRun
        Verbose = $true
    }
    Publish-PSResource @Params
}

Task CheckUnusedSecurityPins {
    $securityPins = Get-Content Directory.Packages.props -Raw |
        ForEach-Object { ([xml]$_).Project.ItemGroup.PackageVersion } |
        Where-Object { $_.SecurityPin }
    if (-not $securityPins) {
        Write-Output 'No security pins found in Directory.Packages.props.'
        return
    }

    $topLevelPackageNames = dotnet package list --format json |
        ConvertFrom-Json -Depth 10 |
        ForEach-Object { $_.projects.frameworks.topLevelPackages.id } |
        ForEach-Object -Begin { $set = [System.Collections.Generic.HashSet[string]]::new() } -Process {
            $set.Add($_) | Out-Null
        } -End { , $set }

    $unused = $securityPins | Where-Object { -not $topLevelPackageNames.Contains($_.Include) } |
        ForEach-Object {
            [PSCustomObject]@{
                Package = $_.Include
                Version = $_.Version
                Status = 'PossiblyUnused'
            }
        }
    if ($unused) {
        $unused | Format-Table
        throw 'Found possibly unused security pins in Directory.Packages.props. Please check the above list and remove the pins if the packages are no longer used.'
    }
}
