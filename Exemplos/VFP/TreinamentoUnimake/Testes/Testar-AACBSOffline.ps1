[CmdletBinding()]
param()

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest
$examplesRoot = Split-Path -Parent $PSScriptRoot
$repositoryRoot = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..\..\..'))
$output = Join-Path $repositoryRoot ('.local\aacbs-exemplos-vfp-tests\' + [Guid]::NewGuid().ToString('N'))
$sources = Join-Path $output 'src'
$programs = Join-Path $sources 'Progs'
$forms = Join-Path $sources 'Forms'
New-Item -ItemType Directory -Path $programs, $forms -Force | Out-Null

# Copias isoladas: nenhum FXP, FOXUSER ou artefato de compilacao nos exemplos.
Get-ChildItem -LiteralPath (Join-Path $examplesRoot 'Progs') -Filter 'aacbs*.prg' -File |
    ForEach-Object { Copy-Item -LiteralPath $_.FullName -Destination (Join-Path $programs $_.Name) }
foreach ($program in @('consultastatusnfe.prg', 'enviarnfesincrono.prg')) {
    # O Init legado apenas carrega estas definicoes; nenhum teste chama suas funcoes.
    Copy-Item -LiteralPath (Join-Path $examplesRoot "Progs\$program") -Destination $programs
}
Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'AACBSOffline.prg') -Destination $sources
foreach ($extension in @('scx', 'sct')) {
    Copy-Item -LiteralPath (Join-Path $examplesRoot "Forms\formprincipal.$extension") -Destination $forms
}
if (@(Get-ChildItem -LiteralPath $programs -Filter 'aacbs*.prg').Count -lt 10) {
    throw 'Fontes dos oito exemplos AACBS e suporte nao encontrados.'
}

# A automacao VFP fica em processo separado para permitir um limite de tempo.
# O worker cria somente VisualFoxPro.Application.9, sem registrar DLL fiscal.
$worker = Join-Path $output 'Executar-Offline.ps1'
$workerCode = @'
param([string]$Output)
$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest
function FoxLiteral([string]$Value) { "'" + $Value.Replace("'", "''") + "'" }
$fox = $null
$exitCode = 1
try {
    $fox = New-Object -ComObject 'VisualFoxPro.Application.9'
    $fox.Visible = $false
    $fox.DoCmd('SET RESOURCE OFF')
    $fox.DoCmd('SET SAFETY OFF')
    $fox.DoCmd('SET TALK OFF')
    $fox.DoCmd('SET CONSOLE OFF')
    $fox.DoCmd('SET NOTIFY OFF')
    $fox.DoCmd('SET EXCLUSIVE OFF')
    $sources = Join-Path $Output 'src'
    $fox.DoCmd('SET DEFAULT TO ' + (FoxLiteral $sources))
    $fox.DoCmd('SET PATH TO ' + (FoxLiteral (Join-Path $sources 'Progs')))
    foreach ($source in Get-ChildItem -LiteralPath $sources -Filter '*.prg' -File -Recurse) {
        $fox.DoCmd('COMPILE ' + (FoxLiteral $source.FullName))
        if (Test-Path -LiteralPath ([IO.Path]::ChangeExtension($source.FullName, '.err'))) {
            throw 'Compilacao VFP produziu arquivo de erros.'
        }
        if (-not (Test-Path -LiteralPath ([IO.Path]::ChangeExtension($source.FullName, '.fxp')))) {
            throw 'Compilacao VFP nao produziu o programa esperado.'
        }
    }
    $fox.DoCmd('COMPILE FORM ' + (FoxLiteral (Join-Path $sources 'Forms\formprincipal.scx')))
    if (@(Get-ChildItem -LiteralPath $sources -Filter '*.err' -File -Recurse).Count -ne 0) {
        throw 'Compilacao do formulario VFP produziu erros.'
    }
    $result = Join-Path $Output 'resultado.log'
    $fox.DoCmd('DO ' + (FoxLiteral (Join-Path $sources 'AACBSOffline.prg')) + ' WITH ' + (FoxLiteral $result))
    if (-not (Test-Path -LiteralPath $result)) { throw 'O harness nao produziu resultado.' }
    $text = [IO.File]::ReadAllText($result)
    if ($text -match 'AACBS VFP offline: [1-9][0-9]* verificacoes; 0 falhas\.' -and $text -notmatch 'FALHOU:') {
        $exitCode = 0
    }
} catch {
    # A excecao de automacao pode incluir trechos de fonte: nao a registrar.
    [IO.File]::WriteAllText((Join-Path $Output 'falha-worker.log'), 'Falha local de compilacao ou execucao VFP; nenhum detalhe remoto ou credencial foi registrado.')
} finally {
    if ($null -ne $fox) {
        try { $fox.Quit() } catch { }
        [void][Runtime.InteropServices.Marshal]::FinalReleaseComObject($fox)
    }
}
exit $exitCode
'@
[IO.File]::WriteAllText($worker, $workerCode, (New-Object Text.UTF8Encoding($false)))
$arguments = @('-NoProfile', '-ExecutionPolicy', 'Bypass', '-File', ('"' + $worker + '"'), '-Output', ('"' + $output + '"'))
$process = Start-Process -FilePath 'powershell.exe' -ArgumentList $arguments -WorkingDirectory $output -WindowStyle Hidden -PassThru
try {
    if (-not $process.WaitForExit(45000)) {
        $process.Kill()
        throw "O teste VFP excedeu 45 segundos. Artefatos: $output"
    }
    $process.WaitForExit()
    $exitCode = $process.ExitCode
} finally { $process.Dispose() }
$result = Join-Path $output 'resultado.log'
if (Test-Path -LiteralPath $result) { Get-Content -LiteralPath $result }
if ($exitCode -ne 0) { throw "Falha no teste offline VFP. Artefatos: $output" }
Write-Host "Artefatos offline: $output"
