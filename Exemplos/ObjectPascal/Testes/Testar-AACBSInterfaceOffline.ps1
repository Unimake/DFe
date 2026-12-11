[CmdletBinding()]
param(
    [string]$LazarusRoot = 'C:\lazarus',
    [string]$FpcPath = 'C:\lazarus\fpc\3.2.2\bin\x86_64-win64\fpc.exe'
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest
if (-not (Test-Path -LiteralPath $FpcPath)) { throw "Compilador ausente: $FpcPath" }
$examplesRoot = Split-Path -Parent $PSScriptRoot
$repositoryRoot = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..\..'))
$output = Join-Path $repositoryRoot ('.local\aacbs-exemplos-lazarus-ui-tests\' + [Guid]::NewGuid().ToString('N'))
$sources = Join-Path $output 'src'
$units = Join-Path $output 'units'
New-Item -ItemType Directory -Path $sources, $units -Force | Out-Null

# Compilar apenas copias: recursos, objetos e executaveis originais permanecem intactos.
$extensions = @('.pas', '.lfm', '.res', '.ico')
Get-ChildItem -LiteralPath $examplesRoot -File |
    Where-Object { $_.Extension -in $extensions } |
    ForEach-Object { Copy-Item -LiteralPath $_.FullName -Destination (Join-Path $sources $_.Name) }
$program = Join-Path $sources 'AACBSInterfaceOffline.lpr'
Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'AACBSInterfaceOffline.lpr') -Destination $program
Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'AACBSObjetosSimulados.pas') -Destination $sources
$resource = Join-Path $sources 'Treinamento.res'
if (-not (Test-Path -LiteralPath $resource)) { throw 'Recurso/manifesto real Treinamento.res nao encontrado.' }

$cpu = (& $FpcPath -iTP).Trim()
if ($LASTEXITCODE -ne 0) { throw 'Nao foi possivel identificar a CPU alvo.' }
$os = (& $FpcPath -iTO).Trim()
if ($LASTEXITCODE -ne 0) { throw 'Nao foi possivel identificar o sistema alvo.' }
if ($os -notin @('win32', 'win64')) { throw 'O exemplo COM requer compilador Windows.' }
$target = "$cpu-$os"
$unitPaths = @(
    (Join-Path $LazarusRoot "lcl\units\$target\win32"),
    (Join-Path $LazarusRoot "lcl\units\$target"),
    (Join-Path $LazarusRoot "components\lazutils\lib\$target"),
    (Join-Path $LazarusRoot "packager\units\$target")
)
foreach ($path in $unitPaths) {
    if (-not (Test-Path -LiteralPath $path)) { throw "Unidades Lazarus ausentes para $target`: $path" }
}
$arguments = @('-B', "-Fu$sources", "-Fi$sources", "-FU$units", "-FE$output", '-oAACBSInterfaceOffline.exe')
$arguments += @($unitPaths | ForEach-Object { "-Fu$_" })
$arguments += $program
$compileLog = Join-Path $output 'compilacao.log'
& $FpcPath @arguments *> $compileLog
if ($LASTEXITCODE -ne 0) {
    Get-Content -LiteralPath $compileLog -Tail 20
    throw 'Falha ao compilar a regressao offline da interface.'
}

$executable = Join-Path $output 'AACBSInterfaceOffline.exe'
if (-not (Test-Path -LiteralPath $executable)) { throw 'Executavel de teste nao encontrado.' }
$process = New-Object Diagnostics.Process
$process.StartInfo.FileName = $executable
$process.StartInfo.WorkingDirectory = $output
$process.StartInfo.UseShellExecute = $false
$process.StartInfo.CreateNoWindow = $true
$process.StartInfo.RedirectStandardOutput = $true
$process.StartInfo.RedirectStandardError = $true
try {
    if (-not $process.Start()) { throw 'Nao foi possivel iniciar a regressao da interface.' }
    $stdout = $process.StandardOutput.ReadToEndAsync()
    $stderr = $process.StandardError.ReadToEndAsync()
    if (-not $process.WaitForExit(30000)) {
        $process.Kill()
        throw 'A regressao da interface ultrapassou 30 segundos.'
    }
    $process.WaitForExit()
    [IO.File]::WriteAllText((Join-Path $output 'resultado.log'), $stdout.GetAwaiter().GetResult())
    [IO.File]::WriteAllText((Join-Path $output 'erros.log'), $stderr.GetAwaiter().GetResult())
    $exitCode = $process.ExitCode
} finally { $process.Dispose() }
Get-Content -LiteralPath (Join-Path $output 'resultado.log')
if ($exitCode -ne 0) { throw "A regressao terminou com codigo $exitCode. Artefatos: $output" }
Write-Host "Artefatos da interface offline: $output"
