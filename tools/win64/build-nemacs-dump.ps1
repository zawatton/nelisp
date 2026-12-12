#requires -Version 5.1
<#
.SYNOPSIS
Build the stock Win64 nemacs runtime dump with GNU Emacs 31.1, Python 3 and Git.
.EXAMPLE
.\tools\win64\build-nemacs-dump.ps1 -BuildPE
.EXAMPLE
.\tools\win64\build-nemacs-dump.ps1 -NelispExe .\target\nelisp.exe
.NOTES
Each invocation creates a fresh run directory under OutDir with a dist folder.
Keep the run directory when rebaking from its generated bootstrap, which refers
to the adjacent bytecode and vendor-build folders. Logs are under OutDir\logs.
TimeoutMinutes applies to each external build step. The GUI DLL is optional
for the bake and required to launch the GUI.
#>
[CmdletBinding(DefaultParameterSetName = 'ExistingPE')]
param(
    [Parameter(Mandatory = $true, ParameterSetName = 'ExistingPE')]
    [string]$NelispExe,
    [Parameter(Mandatory = $true, ParameterSetName = 'BuildPE')]
    [switch]$BuildPE,
    [string]$OutDir = 'target\win64-native',
    [string]$Emacs = 'emacs.exe',
    [string]$Python = 'python',
    [string]$GuiDll,
    [ValidateRange(1, 35791)]
    [int]$TimeoutMinutes = 30
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$RepoRoot = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..\..')).ProviderPath
if (-not $PSBoundParameters.ContainsKey('OutDir')) {
    $OutDir = Join-Path $RepoRoot $OutDir
}
$OutputBase = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($OutDir)
$RunName = 'run-' + [Guid]::NewGuid().ToString('N').Substring(0, 12)
$WorkDir = Join-Path $OutputBase $RunName
$LogDir = Join-Path (Join-Path $OutputBase 'logs') $RunName
$Dist = Join-Path $WorkDir 'dist'
$Bin = Join-Path $Dist 'bin'
$PE = Join-Path $Bin 'nelisp.exe'
$Dump = Join-Path $Bin 'nemacs-win32.dump'
$TmpDir = Join-Path $WorkDir 'tmp'
$EmptyInput = Join-Path $TmpDir 'empty-input'
$WaitMilliseconds = $TimeoutMinutes * 60000
$Helper = Join-Path $PSScriptRoot 'build-nemacs-dump.py'
$null = [IO.Directory]::CreateDirectory($LogDir)

function Invoke-Step {
    param([string]$Name, [scriptblock]$Action)

    $Log = Join-Path $LogDir "$Name.log"
    Set-Content -LiteralPath $Log -Value $Name -Encoding UTF8
    Write-Host "[$Name] $Log"
    try {
        & $Action $Log
    } catch {
        Add-Content -LiteralPath $Log -Value ($_.ToString())
        throw "Step '$Name' failed. $($_.Exception.Message) See $Log"
    }
}

function Invoke-LoggedProcess {
    param(
        [string]$Log,
        [string]$Program,
        [string[]]$Arguments,
        [hashtable]$Environment = @{}
    )

    # Start-Process joins its arguments into a Windows command line. Quote
    # each argument for the child, including backslashes at a closing quote.
    $CommandLine = ($Arguments | ForEach-Object {
        '"' + ($_ -replace '(\\*)"', '$1$1\"' -replace '(\\+)$', '$1$1') + '"'
    }) -join ' '
    $ProcessOptions = @{
        FilePath = $Program
        ArgumentList = $CommandLine
        WorkingDirectory = $RepoRoot
        RedirectStandardInput = $EmptyInput
        RedirectStandardOutput = "$Log.stdout"
        RedirectStandardError = "$Log.stderr"
        NoNewWindow = $true
        PassThru = $true
    }
    Add-Content -LiteralPath $Log -Value @(
        "$Program $CommandLine", "stdout: $Log.stdout", "stderr: $Log.stderr"
    )
    $PreviousEnvironment = @{}
    try {
        foreach ($Name in $Environment.Keys) {
            $PreviousEnvironment[$Name] = [Environment]::GetEnvironmentVariable($Name, 'Process')
            [Environment]::SetEnvironmentVariable($Name, $Environment[$Name], 'Process')
        }
        $Child = Start-Process @ProcessOptions
        try {
            # Windows PowerShell needs the handle cached before reading ExitCode.
            $null = $Child.Handle
            if (-not $Child.WaitForExit($WaitMilliseconds)) {
                if (-not $Child.HasExited) {
                    # The bootstrap generator can have a child Emacs compiler.
                    try {
                        & (Join-Path $env:SystemRoot 'System32\taskkill.exe') /PID $Child.Id /T /F 2>&1 |
                            Add-Content -LiteralPath $Log
                    } catch {
                        Add-Content -LiteralPath $Log -Value ($_.ToString())
                    }
                    if (-not $Child.WaitForExit(5000)) {
                        $Child.Kill()
                        $null = $Child.WaitForExit(5000)
                    }
                }
                throw "Process timed out after $TimeoutMinutes minutes."
            }
            if ($Child.ExitCode -ne 0) {
                throw "Process exited with code $($Child.ExitCode). See $Log.stderr"
            }
        } finally {
            $Child.Dispose()
        }
    } finally {
        foreach ($Name in $PreviousEnvironment.Keys) {
            [Environment]::SetEnvironmentVariable($Name, $PreviousEnvironment[$Name], 'Process')
        }
    }
}

function Get-NonEmptyFile {
    param([string]$Path)

    $File = Get-Item -LiteralPath $Path
    if ($File.PSIsContainer -or $File.Length -eq 0) {
        throw "Expected a non-empty file at $Path"
    }
    return $File
}

$Tools = Invoke-Step '01-setup' {
    param($Log)

    $null = [IO.Directory]::CreateDirectory($Bin)
    $null = [IO.Directory]::CreateDirectory($TmpDir)
    [IO.File]::WriteAllText($EmptyInput, '')
    $Git = (Get-Command -Name git.exe -CommandType Application | Select-Object -First 1).Path
    $EmacsPath = (Get-Command -Name $Emacs -CommandType Application | Select-Object -First 1).Path
    $PythonPath = (Get-Command -Name $Python -CommandType Application | Select-Object -First 1).Path
    Invoke-LoggedProcess $Log $Git @('--no-optional-locks', 'rev-parse', 'HEAD')
    [pscustomobject]@{
        Emacs = $EmacsPath
        Python = $PythonPath
        Revision = (Get-Content -LiteralPath "$Log.stdout" -Raw).Trim()
    }
}

$TempEnvironment = @{ TMP = $TmpDir; TEMP = $TmpDir; TMPDIR = $TmpDir }
Invoke-Step '02-reader' {
    param($Log)

    if ($BuildPE) {
        $Cache = Join-Path $WorkDir 'xdg-cache'
        $null = [IO.Directory]::CreateDirectory($Cache)
        $ReaderEnvironment = $TempEnvironment + @{
            XDG_CACHE_HOME = $Cache
            NELISP_STANDALONE_TARGET = 'windows-x86_64'
            NELISP_STANDALONE_NATIVE_COMPILER_COLD = '0'
            NELISP_STANDALONE_COLD_IMAGE = '0'
            NELISP_STANDALONE_READER_OUTPUT = $PE
        }
        Invoke-LoggedProcess $Log $Tools.Emacs @(
            '--batch', '-Q', '-L', 'lisp', '-L', 'src', '-L', 'scripts',
            '--eval', '(setq load-prefer-newer t)',
            '-l', 'nelisp-standalone-build', '-f', 'nelisp-standalone-build-reader'
        ) $ReaderEnvironment
    } else {
        $InputPE = Get-NonEmptyFile $NelispExe
        Add-Content -LiteralPath $Log -Value "Copying $($InputPE.FullName)"
        Copy-Item -LiteralPath $InputPE.FullName -Destination $PE
        $Version = "$($InputPE.FullName).version.json"
        if (Test-Path -LiteralPath $Version -PathType Leaf) {
            Copy-Item -LiteralPath $Version -Destination "$PE.version.json"
        }
    }
    $null = Get-NonEmptyFile $PE
}

$StepNumber = 2
foreach ($Preparation in @('vendor', 'bootstrap', 'stage', 'cc-fonts')) {
    $StepNumber += 1
    Invoke-Step ('{0:00}-{1}' -f $StepNumber, $Preparation) {
        param($Log)

        Invoke-LoggedProcess $Log $Tools.Python @(
            $Helper, $Preparation, $WorkDir, '--emacs', $Tools.Emacs
        ) $TempEnvironment
    }
}

Invoke-Step '07-gui-dll' {
    param($Log)

    $Dll = Join-Path $Bin 'nelisp-win32-gui.dll'
    if ($GuiDll) {
        $InputDll = Get-NonEmptyFile $GuiDll
        Add-Content -LiteralPath $Log -Value "Copying $($InputDll.FullName)"
        Copy-Item -LiteralPath $InputDll.FullName -Destination $Dll
    } else {
        $Compilers = @('x86_64-w64-mingw32-gcc.exe', 'gcc.exe')
        $Compiler = Get-Command -Name $Compilers -CommandType Application -ErrorAction SilentlyContinue |
            Select-Object -First 1
        if ($null -eq $Compiler) {
            $Message = 'No GUI DLL or GCC found. The dump can be baked. GUI launch requires nelisp-win32-gui.dll.'
            Add-Content -LiteralPath $Log -Value $Message
            Write-Warning $Message
            return
        }
        Invoke-LoggedProcess $Log $Compiler.Path @(
            '-std=c11', '-O2', '-Wall', '-Wextra', '-Werror', '-shared',
            'packages/nelisp-gui-win32/src/nelisp-gui-win32.c',
            '-o', $Dll, '-luser32', '-lgdi32'
        ) $TempEnvironment
    }
    $null = Get-NonEmptyFile $Dll
}

Invoke-Step '08-bake' {
    param($Log)

    $BakeEnvironment = $TempEnvironment + @{
        NELISP_HOME = $Dist
        NEMACS_WIN32_BOOTSTRAP = (Join-Path $Dist 'nemacs-bootstrap.el')
        NEMACS_WIN32_DUMP_OUT = $Dump
    }
    $ImageScript = Join-Path $Dist 'scripts\nemacs-win32-image.el'
    Invoke-LoggedProcess $Log $PE @('--load', $ImageScript) $BakeEnvironment
    $null = Get-NonEmptyFile $Dump
}

Invoke-Step '09-summary' {
    param($Log)

    $Summary = @("Dist: $Dist", "Git revision: $($Tools.Revision)", "Logs: $LogDir")
    foreach ($File in (Get-Item -LiteralPath $PE, $Dump)) {
        $Sha256 = (Get-FileHash -LiteralPath $File.FullName -Algorithm SHA256).Hash.ToLowerInvariant()
        $Summary += "$($File.Name)  $($File.Length) bytes  SHA-256 $Sha256"
    }
    Add-Content -LiteralPath $Log -Value $Summary
    $Summary | ForEach-Object { Write-Host $_ }
}
