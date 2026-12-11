#requires -Version 5.1
[CmdletBinding()]
param(
    [string] $CaminhoCompilador = 'C:\Program Files (x86)\Microsoft Visual Studio\VB98\VB6.EXE',
    [switch] $SomenteCompilar
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

function Iniciar-ProcessoLimitado {
    param([string] $Executavel, [string[]] $Argumentos, [int] $Segundos)
    # Evitar ShellExecute/DDE do Windows PowerShell, que pode reter o VB6
    # antes do Sub Main. Os argumentos contem somente caminhos locais.
    $inicio = New-Object System.Diagnostics.ProcessStartInfo
    $inicio.FileName = $Executavel
    $inicio.Arguments = $Argumentos -join ' '
    $inicio.UseShellExecute = $false
    $inicio.CreateNoWindow = $true
    $inicio.WindowStyle = [System.Diagnostics.ProcessWindowStyle]::Hidden
    $processo = [System.Diagnostics.Process]::Start($inicio)
    try {
        if (-not $processo.WaitForExit($Segundos * 1000)) {
            $processo.Kill()
            $processo.WaitForExit()
            throw 'O processo de validacao VB6 excedeu o tempo permitido.'
        }
        $processo.Refresh()
        if ($processo.ExitCode -ne 0) {
            throw ('O processo de validacao VB6 terminou com codigo {0}.' -f $processo.ExitCode)
        }
    }
    finally {
        $processo.Dispose()
    }
}

if (-not (Test-Path -LiteralPath $CaminhoCompilador -PathType Leaf)) {
    throw 'Compilador VB6 nao encontrado. Informe o caminho com -CaminhoCompilador. Nenhum componente sera instalado.'
}

$projetoExemplo = Split-Path -Parent $PSScriptRoot
$repositorio = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..\..\..\..')).Path
$execucao = Join-Path $repositorio ('.local\aacbs-exemplos-vb6-tests\' + [guid]::NewGuid().ToString('N'))
$fontes = Join-Path $execucao 'src'
$saida = Join-Path $execucao 'bin'
$logCompilacao = Join-Path $execucao 'compilacao.log'
$logResultado = Join-Path $execucao 'resultado.log'
$arquivos = @(
    'Classes\CAACBSContexto.cls',
    'Classes\CAACBSResultado.cls',
    'Classes\CAACBSDiagnostico.cls',
    'Classes\CAACBSExemplo.cls',
    'Module\AACBSAutenticar.bas',
    'Module\AACBSConsultarDebitos.bas',
    'Module\AACBSConsultarCreditos.bas',
    'Module\AACBSConsultarPagamentos.bas',
    'Module\AACBSConsultarRecolhimentos.bas',
    'Module\AACBSConsultarSituacao.bas',
    'Module\AACBSConsultarLink.bas',
    'Module\AACBSBaixarArquivo.bas',
    'Module\AACBSGerarDarfAdquirente.bas',
    'Module\AACBSGerarDarfContribuinte.bas',
    'Controls\ctlAACBS.ctl',
    'Testes\AACBSOffline.vbp',
    'Testes\AACBSOffline.bas',
    'Testes\frmAACBSTeste.frm',
    'Testes\CFabricaAACBSTeste.cls',
    'Testes\CConfiguracaoAACBSTeste.cls',
    'Testes\CModeloAACBSTeste.cls',
    'Testes\CRetornoAACBSTeste.cls',
    'Testes\CServicoAACBSTeste.cls'
)

# Compilar uma copia dos arquivos exatos usados pelo exemplo. Nao copiar
# configuracoes locais, credenciais, DLLs fiscais, executaveis ou formulados legados.
foreach ($arquivo in $arquivos) {
    $origem = Join-Path $projetoExemplo $arquivo
    if (-not (Test-Path -LiteralPath $origem -PathType Leaf)) {
        throw ('Fonte necessario ao teste nao encontrado: {0}' -f $arquivo)
    }
    $destino = Join-Path $fontes $arquivo
    New-Item -ItemType Directory -Path (Split-Path -Parent $destino) -Force | Out-Null
    Copy-Item -LiteralPath $origem -Destination $destino
}

New-Item -ItemType Directory -Path $saida -Force | Out-Null
$projeto = Join-Path $fontes 'Testes\AACBSOffline.vbp'
$conteudo = [System.IO.File]::ReadAllText($projeto)
$conteudo = $conteudo.Replace('C:\Windows\SysWOW64\stdole2.tlb', (Join-Path $env:SystemRoot 'SysWOW64\stdole2.tlb'))
$conteudo = $conteudo.Replace('; COMDLG32.OCX', ('; ' + (Join-Path $env:SystemRoot 'SysWOW64\COMDLG32.OCX')))
[System.IO.File]::WriteAllText($projeto, $conteudo, [System.Text.Encoding]::ASCII)
# O carregador de formularios do VB6 tem limites menores que o Windows atual.
# Usar apenas aliases 8.3 para o MAKE; as fontes/evidencias continuam na copia.
[System.IO.File]::WriteAllText($logCompilacao, '', [System.Text.Encoding]::ASCII)
$sistemaArquivos = New-Object -ComObject Scripting.FileSystemObject
try {
    $projetoVB6 = $sistemaArquivos.GetFile($projeto).ShortPath
    $logVB6 = $sistemaArquivos.GetFile($logCompilacao).ShortPath
    $saidaVB6 = $sistemaArquivos.GetFolder($saida).ShortPath
}
finally {
    [void][System.Runtime.InteropServices.Marshal]::FinalReleaseComObject($sistemaArquivos)
}
try {
    Iniciar-ProcessoLimitado -Executavel $CaminhoCompilador -Argumentos @('/MAKE', ('"{0}"' -f $projetoVB6), '/OUT', ('"{0}"' -f $logVB6), '/OUTDIR', ('"{0}"' -f $saidaVB6)) -Segundos 60
}
catch {
    throw ('Falha na compilacao nativa. Confira o log local: {0}' -f $logCompilacao)
}

$executavel = Join-Path $saida 'AACBSOffline.exe'
if (-not (Test-Path -LiteralPath $executavel -PathType Leaf)) {
    throw ('VB6 nao produziu o executavel. Confira o log local: {0}' -f $logCompilacao)
}
Write-Output ('Compilacao nativa concluida. Log: {0}' -f $logCompilacao)
if ($SomenteCompilar) { return }

# A fabrica simulada impede a criacao dos objetos fiscais reais. O unico
# argumento do executavel e o caminho do log, sem credenciais ou token.
Iniciar-ProcessoLimitado -Executavel $executavel -Argumentos @(('"{0}"' -f $logResultado)) -Segundos 45
if (-not (Test-Path -LiteralPath $logResultado -PathType Leaf)) {
    throw ('O teste nativo nao gerou o resultado. Pasta de evidencias: {0}' -f $execucao)
}
$resultado = [System.IO.File]::ReadAllText($logResultado)
if ($resultado -notmatch 'AACBS VB6 offline: [1-9][0-9]* verificacoes; 0 falhas\.' -or $resultado.Contains('FALHOU:')) {
    throw ('O teste nativo encontrou falha. Confira o log local: {0}' -f $logResultado)
}
Write-Output $resultado.Trim()
Write-Output ('Evidencias offline: {0}' -f $execucao)
