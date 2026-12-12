#requires -Version 5.1
[CmdletBinding()]
param([string] $Executavel)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest
if ([string]::IsNullOrEmpty($Executavel)) {
    $Executavel = Join-Path $PSScriptRoot '..\..\bin\Debug\TreinamentoDLL.exe'
}
if ($PSVersionTable.PSEdition -ne 'Desktop') {
    throw 'Use Windows PowerShell: powershell.exe -NoProfile -STA -File Testar-InterfaceOffline.ps1'
}
if (-not (Test-Path -LiteralPath $Executavel -PathType Leaf)) {
    throw 'Compile o exemplo C# Debug antes de executar este teste.'
}

# Instancia a tela sem Show/ShowDialog e sem clicar em operacoes remotas.
# Nenhum servico, credencial, registro COM ou transporte fiscal e acessado.
Add-Type -AssemblyName System.Windows.Forms
$assembly = [Reflection.Assembly]::LoadFrom((Resolve-Path -LiteralPath $Executavel).Path)
$tipo = $assembly.GetType('TreinamentoDLL.FormTestes', $true)
$flags = [Reflection.BindingFlags]'Instance,NonPublic'
$script:verificacoes = 0
$script:falhaControlada = $null
function Conferir([bool] $Condicao, [string] $Descricao) {
    $script:verificacoes++
    if (-not $Condicao) {
        $script:falhaControlada = 'Falha offline: ' + $Descricao
        throw $script:falhaControlada
    }
}
function Campo([string] $Nome) {
    return $tipo.GetField($Nome, $flags).GetValue($tela)
}
function Invocar([string] $Nome, [object[]] $Argumentos = @()) {
    return $tipo.GetMethod($Nome, $flags).Invoke($tela, $Argumentos)
}

# A ponte cria delegates fechados sobre o tipo interno sem executar PowerShell em Task.Run.
# O executor injetado apenas marca o contexto local e lanca uma excecao sintetica.
if (-not ('AACBSInterfaceOffline.Cenario' -as [type])) {
    Add-Type -TypeDefinition @'
using System;
using System.Reflection;
using System.Threading;

namespace AACBSInterfaceOffline
{
    public sealed class ExcecaoSintetica : FormatException
    {
        public const string Sentinela = "SENTINELA-OFFLINE-CORPO-TOKEN-URL-ASSINADA";
        private int leituras;
        public int Leituras { get { return leituras; } }
        public ExcecaoSintetica() : base(Sentinela, new Exception("SENTINELA-OFFLINE-INNER")) { }
        public override string Message { get { Interlocked.Increment(ref leituras); return Sentinela; } }
        public override string ToString() { Interlocked.Increment(ref leituras); return Sentinela; }
    }

    public sealed class Cenario
    {
        private const BindingFlags Internos = BindingFlags.Instance | BindingFlags.NonPublic;
        private readonly int httpFiscal;
        private readonly int httpOAuth;
        private readonly bool falhaAutenticacao;
        private readonly string etapa;
        private int execucoes;
        private int exibicoes;
        public object Contexto { get; private set; }
        public int Execucoes { get { return execucoes; } }
        public int Exibicoes { get { return exibicoes; } }
        public ExcecaoSintetica Erro { get; private set; }

        public Cenario(int httpFiscal, int httpOAuth, bool falhaAutenticacao, string etapa)
        {
            this.httpFiscal = httpFiscal;
            this.httpOAuth = httpOAuth;
            this.falhaAutenticacao = falhaAutenticacao;
            this.etapa = etapa;
            Erro = new ExcecaoSintetica();
        }

        public Delegate CriarExecutor(Type tipoContexto)
        {
            var metodo = GetType().GetMethod("Executar").MakeGenericMethod(tipoContexto);
            return Delegate.CreateDelegate(typeof(Func<,>).MakeGenericType(tipoContexto, typeof(string)), this, metodo);
        }

        public Action<string> CriarExibidor() { return Exibir; }
        private void Exibir(string resultado) { Interlocked.Increment(ref exibicoes); }

        public string Executar<T>(T contexto)
        {
            Interlocked.Increment(ref execucoes);
            Contexto = contexto;
            var tipo = contexto.GetType();
            var marcar = tipo.GetMethod("MarcarEtapa", Internos);
            marcar.Invoke(contexto, new object[] { Enum.Parse(marcar.GetParameters()[0].ParameterType, etapa) });
            var registrar = tipo.GetMethod("RegistrarHttp", Internos);
            if (httpFiscal >= 0) registrar.Invoke(contexto, new object[] { httpFiscal, false });
            if (httpOAuth >= 0) registrar.Invoke(contexto, new object[] { httpOAuth, true });
            if (falhaAutenticacao)
                tipo.GetMethod("RegistrarAutenticacao", Internos).Invoke(contexto, new object[] { httpOAuth });
            throw Erro;
        }
    }
}
'@
}

$tipoDiagnostico = $assembly.GetType('TreinamentoDLL.AACBS.DiagnosticoAACBS', $true)
function InvocarDiagnostico([object] $Contexto, [string] $Nome, [object[]] $Argumentos = @()) {
    return $tipoDiagnostico.GetMethod($Nome, $flags).Invoke($Contexto, $Argumentos)
}
function ValorDiagnostico([object] $Contexto, [string] $Nome) {
    return $tipoDiagnostico.GetProperty($Nome, $flags).GetValue($Contexto, $null)
}
function ConferirTextoSeguro([string] $Texto, [AACBSInterfaceOffline.ExcecaoSintetica] $Erro) {
    Conferir (-not $Texto.Contains([AACBSInterfaceOffline.ExcecaoSintetica]::Sentinela)) 'Nao exibir corpo, token ou URL da excecao.'
    Conferir (-not $Texto.Contains('SENTINELA-OFFLINE-INNER')) 'Nao exibir conteudo da excecao interna.'
    Conferir ($Erro.Leituras -eq 0) 'Nao consultar Message ou ToString para apresentar a falha.'
    Conferir ($Texto -notmatch '(?i)API indispon.vel|servi.o indispon.vel') 'Nao concluir indisponibilidade global por falha local.'
    Conferir ($Texto -match '(?i)nenhuma repeti..o autom.tica') 'Informar ausencia de repeticao automatica.'
}
function ExecutarFalhaLocal([AACBSInterfaceOffline.Cenario] $Cenario, [bool] $Abertura) {
    $metodo = $tipo.GetMethod('ExecutarAACBS', $flags).MakeGenericMethod([string])
    $executor = $Cenario.CriarExecutor($tipoDiagnostico)
    $exibidor = $Cenario.CriarExibidor()
    $tarefa = $metodo.Invoke($tela, @($executor, $exibidor, $Abertura))
    $prazo = [Diagnostics.Stopwatch]::StartNew()
    while (-not $tarefa.IsCompleted -and $prazo.ElapsedMilliseconds -lt 5000) {
        [Windows.Forms.Application]::DoEvents()
        [Threading.Thread]::Sleep(1)
    }
    Conferir ($tarefa.IsCompleted -and -not $tarefa.IsFaulted -and -not $tarefa.IsCanceled) 'A UI deve tratar a falha local injetada.'
    Conferir ($Cenario.Execucoes -eq 1) 'A UI deve executar o delegate somente uma vez.'
    Conferir ($Cenario.Exibicoes -eq 0) 'A UI nao deve apresentar resultado fiscal quando o delegate falha.'
    Conferir ((Campo 'btnAACBSConsultarPagamentos').Enabled) 'A UI deve reabilitar os controles apos falha.'
    $texto = (Campo 'txtAACBSRetorno').Text
    $esperado = InvocarDiagnostico $Cenario.Contexto 'FormatarFalha' @($Cenario.Erro, $Abertura)
    Conferir ($texto -ceq $esperado) 'A UI deve apresentar o diagnostico seguro do contexto da tentativa.'
    ConferirTextoSeguro $texto $Cenario.Erro
}

$tela = [Activator]::CreateInstance($tipo)
try {
    $familias = Campo 'cmbAACBSTipoConsulta'
    $base = Campo 'txtAACBSCnpjBase'
    $tiquete = Campo 'txtAACBSTiquete'
    $url = Campo 'txtAACBSUrlAssinada'
    $expiracao = Campo 'txtAACBSExpiracao'
    $grupo = Campo 'groupAACBSConsulta'
    $ambiente = Campo 'cmbAACBSAmbiente'
    $producao = 'Produ' + [char]231 + [char]227 + 'o'
    Conferir ($ambiente.Items.Count -eq 2) 'Oferecer os dois ambientes AACBS explicitamente.'
    Conferir ($ambiente.Items[0] -ceq ($producao + ' (1)')) 'Identificar Producao com o valor historico 1.'
    Conferir ($ambiente.Items[1] -ceq ($producao + ' Restrita (Piloto) (2)')) 'Identificar Producao Restrita (Piloto) com o valor 2.'
    Conferir ($ambiente.SelectedIndex -eq 0) 'Preservar Producao como selecao inicial.'
    Conferir ([int](Invocar 'AmbienteSelecionadoAACBS') -eq 1) 'Selecao inicial deve produzir enum 1.'
    Conferir ($ambiente.Parent.Name -ceq 'tabPageAACBS' -and $ambiente.Width -gt 0 -and $ambiente.Right -le $ambiente.Parent.Width) 'Seletor de ambiente deve caber na aba AACBS.'
    foreach ($indiceAmbiente in @(1, 0)) {
        $tiquete.Text = 'TIQUETE-ANTERIOR-SINTETICO'
        $url.Text = 'https://storage.example.test/arquivo?signature=SINTETICA'
        $expiracao.Text = '2099-01-01T00:00:00Z'
        (Campo 'txtAACBSRetorno').Text = '<ret>SINTETICO</ret>'
        $tipo.GetField('ultimoXmlAACBS', $flags).SetValue($tela, '<ret>SINTETICO</ret>')
        (Campo 'btnAACBSSalvarRetorno').Enabled = $true
        $ambiente.SelectedIndex = $indiceAmbiente
        Conferir ([int](Invocar 'AmbienteSelecionadoAACBS') -eq ($indiceAmbiente + 1)) 'Selecao explicita deve produzir enum 2 ou 1 sem redirecionamento.'
        Conferir ([string]::IsNullOrEmpty($tiquete.Text)) 'Trocar ambiente deve limpar o tiquete anterior.'
        Conferir ([string]::IsNullOrEmpty($url.Text)) 'Trocar ambiente deve limpar a URL anterior.'
        Conferir ([string]::IsNullOrEmpty($expiracao.Text)) 'Trocar ambiente deve limpar a expiracao anterior.'
        Conferir ([string]::IsNullOrEmpty((Campo 'txtAACBSRetorno').Text)) 'Trocar ambiente deve limpar o retorno exibido.'
        Conferir ([string]::IsNullOrEmpty($tipo.GetField('ultimoXmlAACBS', $flags).GetValue($tela))) 'Trocar ambiente deve descartar o XML para salvar.'
        Conferir (-not (Campo 'btnAACBSSalvarRetorno').Enabled) 'Trocar ambiente deve desabilitar salvar o retorno anterior.'
    }
    Conferir ($familias.Items.Count -eq 6) 'As seis familias devem estar disponiveis.'
    Conferir ($base.MaxLength -eq 0) 'A tela nao deve truncar um CNPJ completo para uma base aparentemente valida.'
    $base.Text = '00000001000002'
    Conferir ($base.Text -ceq '00000001000002') 'Entrada completa deve chegar a validacao de oito digitos da DLL sem corte.'
    $base.Text = '00000001'
    foreach ($nome in @('btnAACBSConsultarPagamentos', 'btnAACBSConsultarRecolhimentos')) {
        $botao = Campo $nome
        Conferir ($botao.Parent -eq $grupo) ($nome + ' deve estar no grupo da consulta.')
        Conferir ($botao.Width -gt 0 -and $botao.Height -gt 0) ($nome + ' deve ter dimensoes para exibicao.')
        Conferir ($botao.Right -le $grupo.MinimumSize.Width) ($nome + ' deve caber na largura minima.')
    }
    $preparar = $tipo.GetMethod('PrepararAberturaAACBS', $flags)
    $tipoFamilia = $preparar.GetParameters()[0].ParameterType
    for ($indice = 0; $indice -lt 6; $indice++) {
        $familias.SelectedIndex = $indice
        Conferir ([int](Invocar 'TipoConsultaSelecionadoAACBS') -eq ($indice + 1)) 'Seletor e enum devem coincidir.'
        $tiquete.Text = 'TIQUETE-ANTERIOR-SINTETICO'
        $url.Text = 'https://storage.example.test/arquivo?signature=SINTETICA'
        $expiracao.Text = '2099-01-01T00:00:00Z'
        [void]$preparar.Invoke($tela, @([Enum]::ToObject($tipoFamilia, $indice + 1)))
        Conferir ($familias.SelectedIndex -eq $indice) 'A abertura deve selecionar a familia correta.'
        Conferir ([string]::IsNullOrEmpty($tiquete.Text)) 'A abertura deve limpar o tiquete anterior.'
        Conferir ([string]::IsNullOrEmpty($url.Text)) 'A abertura deve limpar a URL anterior.'
        Conferir ([string]::IsNullOrEmpty($expiracao.Text)) 'A abertura deve limpar a expiracao anterior.'
        Conferir ($base.Text -ceq '00000001') 'Os zeros iniciais da base devem ser preservados.'
        $novo = [Enum]::ToObject($tipoFamilia, $indice + 1)
        [void](Invocar 'RegistrarAberturaAACBS' @('TIQUETE-NOVO-SINTETICO', $novo))
        Conferir ($tiquete.Text -ceq 'TIQUETE-NOVO-SINTETICO') 'O recibo deve preencher o novo tiquete.'
    }
    [void](Invocar 'AlterarControlesAACBS' @($false))
    Conferir (-not $ambiente.Enabled) 'Desabilitar a troca de ambiente durante execucao.'
    Conferir (-not ((Campo 'btnAACBSConsultarPagamentos').Enabled)) 'Desabilitar pagamentos durante execucao.'
    Conferir (-not ((Campo 'btnAACBSConsultarRecolhimentos').Enabled)) 'Desabilitar recolhimentos durante execucao.'
    [void](Invocar 'AlterarControlesAACBS' @($true))
    Conferir ($ambiente.Enabled) 'Reabilitar a troca de ambiente apos execucao.'
    Conferir ((Campo 'btnAACBSConsultarPagamentos').Enabled) 'Reabilitar pagamentos apos execucao.'
    Conferir ((Campo 'btnAACBSConsultarRecolhimentos').Enabled) 'Reabilitar recolhimentos apos execucao.'

    $comHttp = New-Object AACBSInterfaceOffline.Cenario -ArgumentList 502, -1, $false, 'ExecutarServico'
    ExecutarFalhaLocal $comHttp $true
    $texto = (Campo 'txtAACBSRetorno').Text
    Conferir ($texto.Contains('502')) 'Preservar o HTTP fiscal/download conhecido na falha.'
    Conferir ((ValorDiagnostico $comHttp.Contexto 'HttpFiscalDownload') -eq 502) 'Associar HTTP 502 ao contexto fiscal/download.'
    Conferir ($null -eq (ValorDiagnostico $comHttp.Contexto 'HttpOAuth')) 'Nao fabricar HTTP OAuth em falha fiscal/download.'

    $semHttp = New-Object AACBSInterfaceOffline.Cenario -ArgumentList 0, -1, $false, 'CriarServico'
    ExecutarFalhaLocal $semHttp $true
    $texto = (Campo 'txtAACBSRetorno').Text
    Conferir ($null -eq (ValorDiagnostico $semHttp.Contexto 'HttpFiscalDownload')) 'HTTP zero deve representar ausencia, nao status remoto.'
    Conferir (-not $texto.Contains('502')) 'Uma nova tentativa nao deve herdar HTTP da anterior.'
    Conferir ($texto -notmatch '(?i)HTTP[^\r\n]*:\s*0\b') 'Nao exibir zero como HTTP remoto.'
    Conferir ($texto -match '(?i)n.o dispon.vel') 'Informar HTTP nao disponivel quando ausente.'
    Conferir (-not [object]::ReferenceEquals($comHttp.Contexto, $semHttp.Contexto)) 'Cada execucao da UI deve receber um novo contexto.'

    $oauth = New-Object AACBSInterfaceOffline.Cenario -ArgumentList -1, 401, $true, 'ExecutarServico'
    ExecutarFalhaLocal $oauth $false
    Conferir ((ValorDiagnostico $oauth.Contexto 'HttpOAuth') -eq 401) 'Associar rejeicao auxiliar ao HTTP OAuth.'
    Conferir ($null -eq (ValorDiagnostico $oauth.Contexto 'HttpFiscalDownload')) 'Nao atribuir HTTP OAuth a operacao fiscal/download.'
    Conferir ((ValorDiagnostico $oauth.Contexto 'FalhaNaAutenticacao')) 'Preservar identificacao da falha auxiliar.'

    [void](InvocarDiagnostico $oauth.Contexto 'Reiniciar')
    Conferir ($null -eq (ValorDiagnostico $oauth.Contexto 'HttpFiscalDownload')) 'Reiniciar deve limpar HTTP fiscal/download.'
    Conferir ($null -eq (ValorDiagnostico $oauth.Contexto 'HttpOAuth')) 'Reiniciar deve limpar HTTP OAuth.'
    Conferir (-not (ValorDiagnostico $oauth.Contexto 'FalhaNaAutenticacao')) 'Reiniciar deve limpar a identificacao de falha auxiliar.'
    Conferir ((ValorDiagnostico $oauth.Contexto 'Etapa').ToString() -ceq 'Preparar') 'Reiniciar deve retornar a etapa local de preparacao.'
    $preparar = InvocarDiagnostico $oauth.Contexto 'FormatarFalha' @($oauth.Erro, $true)
    ConferirTextoSeguro $preparar $oauth.Erro
    Conferir ($preparar -match '(?i)etapa') 'A falha deve identificar a etapa local.'
    Conferir ($preparar -match '(?i)n.o comprova.*envio|n.o confirma.*envio') 'Etapa local nao deve ser apresentada como comprovacao de envio.'
    Write-Output ('Interface C#: ' + $script:verificacoes + ' verificacoes; 0 falhas. Nenhuma operacao remota executada.')
}
catch {
    if ($null -ne $script:falhaControlada) { throw $script:falhaControlada }
    throw 'Falha offline: nao foi possivel concluir a verificacao local da interface e do diagnostico.'
}
finally { $tela.Dispose() }
