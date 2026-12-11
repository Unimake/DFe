[CmdletBinding()]
param([string]$FpcPath = 'C:\lazarus\fpc\3.2.2\bin\x86_64-win64\fpc.exe')

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest
if (-not (Test-Path -LiteralPath $FpcPath)) { throw "Compilador ausente: $FpcPath" }
$examplesRoot = Split-Path -Parent $PSScriptRoot
$repositoryRoot = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..\..'))
$output = Join-Path $repositoryRoot ('.local\aacbs-exemplos-lazarus-tests\' + [Guid]::NewGuid().ToString('N'))
$units = Join-Path $output 'units'
New-Item -ItemType Directory -Path $units -Force | Out-Null
$program = Join-Path $PSScriptRoot 'AACBSOffline.lpr'
$executable = Join-Path $output 'AACBSOffline.exe'

# Os testes injetam somente IDispatch simulado; nao usam registro COM ou servicos reais.
& $FpcPath -B "-Fu$examplesRoot" "-Fu$PSScriptRoot" "-FU$units" "-FE$output" '-oAACBSOffline.exe' $program
if ($LASTEXITCODE -ne 0) { throw 'Falha ao compilar o harness offline.' }
if (-not (Test-Path -LiteralPath $executable)) { throw 'Executavel de teste nao encontrado.' }

$process = New-Object Diagnostics.Process
$process.StartInfo.FileName = $executable
$process.StartInfo.WorkingDirectory = $output
$process.StartInfo.UseShellExecute = $false
$process.StartInfo.CreateNoWindow = $true
$process.StartInfo.RedirectStandardOutput = $true
$process.StartInfo.RedirectStandardError = $true
try {
    if (-not $process.Start()) { throw 'Nao foi possivel iniciar os testes.' }
    $stdout = $process.StandardOutput.ReadToEndAsync()
    $stderr = $process.StandardError.ReadToEndAsync()
    if (-not $process.WaitForExit(30000)) {
        $process.Kill()
        throw 'Os testes ultrapassaram 30 segundos.'
    }
    $process.WaitForExit()
    [IO.File]::WriteAllText((Join-Path $output 'resultado.log'), $stdout.GetAwaiter().GetResult())
    [IO.File]::WriteAllText((Join-Path $output 'erros.log'), $stderr.GetAwaiter().GetResult())
    $exitCode = $process.ExitCode
} finally { $process.Dispose() }
Get-Content -LiteralPath (Join-Path $output 'resultado.log')
if ($exitCode -ne 0) { throw "Os testes terminaram com codigo $exitCode. Artefatos: $output" }
Write-Host "Artefatos offline: $output"
