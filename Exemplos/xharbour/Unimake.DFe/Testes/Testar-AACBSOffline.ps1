[CmdletBinding()]
param(
    [string]$XHarbourRoot = 'C:\xHB',
    [switch]$SomenteCompilar
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

$examplesRoot = Split-Path -Parent $PSScriptRoot
$repositoryRoot = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..\..\..'))
$compiler = Join-Path $XHarbourRoot 'Bin\xHB.exe'
$builder = Join-Path $XHarbourRoot 'Bin\xBuild.exe'
foreach ($tool in @($compiler, $builder)) {
    if (-not (Test-Path -LiteralPath $tool)) { throw "Ferramenta ausente: $tool" }
}

$sources = @(
    (Join-Path $PSScriptRoot 'AACBSOffline.prg')
    (Join-Path $examplesRoot 'AACBSExemplos.prg')
    (Join-Path $examplesRoot 'AACBSAutenticar.prg')
    (Join-Path $examplesRoot 'AACBSConsultarDebitos.prg')
    (Join-Path $examplesRoot 'AACBSConsultarCreditos.prg')
    (Join-Path $examplesRoot 'AACBSConsultarPagamentos.prg')
    (Join-Path $examplesRoot 'AACBSConsultarRecolhimentos.prg')
    (Join-Path $examplesRoot 'AACBSGerarDarfAdquirente.prg')
    (Join-Path $examplesRoot 'AACBSGerarDarfContribuinte.prg')
    (Join-Path $examplesRoot 'AACBSConsultarSituacao.prg')
    (Join-Path $examplesRoot 'AACBSConsultarLink.prg')
    (Join-Path $examplesRoot 'AACBSBaixarArquivo.prg')
)

# Nenhum arquivo de producao e alterado. Os artefatos ficam no diretorio local ignorado.
$output = Join-Path $repositoryRoot ('.local\aacbs-exemplos\testes-xharbour\' + [Guid]::NewGuid().ToString('N'))
$objects = Join-Path $output 'obj'
New-Item -ItemType Directory -Path $objects -Force | Out-Null
$flags = '-n -w3 -p -DCreateObject=AACBSTesteObjeto -DMemoEdit=AACBSTesteMemoEdit -DOleError=AACBSTesteOleError'
foreach ($source in $sources) {
    & $compiler $source /n /s /w3 "/i$(Join-Path $XHarbourRoot 'Include')" "/i$examplesRoot" /q0
    if ($LASTEXITCODE -ne 0) { throw "Falha de sintaxe em $source" }
}

$project = Join-Path $output 'AACBSOffline.exe.xbp'
$profile = Join-Path $output 'xbuild.windows.ini'
$profileText = [IO.File]::ReadAllText((Join-Path $examplesRoot 'xbuild.windows.ini'))
$compilerRoot = [IO.Path]::GetFullPath($XHarbourRoot).TrimEnd('\') + '\'
$profileText = $profileText.Replace('C:\xHB\', $compilerRoot).Replace('c:\xHB\', $compilerRoot)
[IO.File]::WriteAllText($profile, $profileText, [Text.Encoding]::ASCII)
$lines = @(
    "CINI = $profile"
    "INCLUDEFOLDERS = $(Join-Path $XHarbourRoot 'Include');$examplesRoot"
    'LAUTORUN = .F.'
    'LDEBUG = .F.'
    'LGUI = .F.'
    'LMT = .F.'
    'LUSEDLL = .F.'
    "MYPRG_FLAGS = $flags"
    "OUTPUTFOLDER = $objects"
    "PRG_OUTPUTFOLDER = $objects"
    "C_OUTPUTFOLDER = $objects"
    "TARGETFOLDER = $output"
)
foreach ($source in $sources) {
    $lines += @('', "[$source]", "MYPRG_FLAGS = $flags")
}
[IO.File]::WriteAllLines($project, $lines, [Text.Encoding]::ASCII)

Push-Location $output
try {
    & $builder $project -Link -All
    if ($LASTEXITCODE -ne 0) { throw 'Falha ao compilar/linkar o harness offline.' }
} finally { Pop-Location }

# Falhar fechado: jamais executar se CreateObject/MemoEdit reais restaram nos PRGs.
# A auditoria usa a saida do pre-processador produzida nesta compilacao isolada.
$preprocessed = @(Get-ChildItem -LiteralPath $output -Recurse -File -Filter '*.ppo')
foreach ($source in $sources) {
    $name = [IO.Path]::GetFileNameWithoutExtension($source) + '.ppo'
    $item = @($preprocessed | Where-Object Name -eq $name)
    if ($item.Count -ne 1) { throw "Pre-processamento nao localizado/unico para $name; execucao bloqueada." }
    $text = [IO.File]::ReadAllText($item[0].FullName)
    if ($text -match '(?i)(?<![A-Za-z0-9_])(CreateObject|MemoEdit|OleError)\s*\(') {
        throw "Substituicao de COM/tela incompleta em $name; execucao bloqueada."
    }
    $original = [IO.File]::ReadAllText($source)
    if ($original -match '\bCreateObject\s*\(' -and $text -notmatch 'AACBSTesteObjeto') {
        throw "Fabrica simulada ausente em $name; execucao bloqueada."
    }
}

$executable = Join-Path $output 'AACBSOffline.exe'
if (-not (Test-Path -LiteralPath $executable)) { throw 'Executavel de teste nao encontrado.' }
# O harness exercita o exemplo xHarbour em x86. Conferir o arquivo gerado mesmo
# no modo de compilacao, sem abrir o aplicativo/menu nem criar objeto COM real.
$executableBytes = [IO.File]::ReadAllBytes($executable)
if ($executableBytes.Length -lt 64) { throw 'Executavel PE invalido; execucao bloqueada.' }
$peOffset = [BitConverter]::ToInt32($executableBytes, 60)
if ($peOffset -lt 64 -or $peOffset -gt ($executableBytes.Length - 6)) {
    throw 'Cabecalho PE invalido; execucao bloqueada.'
}
if ($executableBytes[$peOffset] -ne 80 -or $executableBytes[$peOffset + 1] -ne 69 -or
    $executableBytes[$peOffset + 2] -ne 0 -or $executableBytes[$peOffset + 3] -ne 0 -or
    [BitConverter]::ToUInt16($executableBytes, $peOffset + 4) -ne 0x014c) {
    throw 'O harness deve ser compilado em 32 bits (x86); execucao bloqueada.'
}
if ($SomenteCompilar) {
    Write-Host "Harness offline x86 compilado e pre-processamento auditado, sem execucao: $output"
    return
}
$stdout = Join-Path $output 'resultado.log'
$stderr = Join-Path $output 'erros.log'
$process = New-Object Diagnostics.Process
$process.StartInfo.FileName = $executable
$process.StartInfo.WorkingDirectory = $output
$process.StartInfo.UseShellExecute = $false
$process.StartInfo.CreateNoWindow = $true
$process.StartInfo.RedirectStandardOutput = $true
$process.StartInfo.RedirectStandardError = $true
$timedOut = $false
try {
    if (-not $process.Start()) { throw 'Nao foi possivel iniciar o harness.' }
    $readOutput = $process.StandardOutput.ReadToEndAsync()
    $readError = $process.StandardError.ReadToEndAsync()
    if (-not $process.WaitForExit(30000)) {
        $timedOut = $true
        $process.Kill()
    }
    $process.WaitForExit()
    [IO.File]::WriteAllText($stdout, $readOutput.GetAwaiter().GetResult())
    [IO.File]::WriteAllText($stderr, $readError.GetAwaiter().GetResult())
    $exitCode = $process.ExitCode
} finally {
    $process.Dispose()
}
Get-Content -LiteralPath $stdout -Tail 12
if ($timedOut) { throw "O harness excedeu 30 segundos. Saidas preservadas em $output. Nenhuma operacao real foi autorizada." }
if ($exitCode -ne 0) { throw "O harness terminou com codigo $exitCode. Consulte $output" }
Write-Host "Artefatos e resultados offline: $output"
