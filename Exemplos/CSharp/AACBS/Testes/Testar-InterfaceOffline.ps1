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
function Conferir([bool] $Condicao, [string] $Descricao) {
    $script:verificacoes++
    if (-not $Condicao) { throw ('Falha offline: ' + $Descricao) }
}
function Campo([string] $Nome) {
    return $tipo.GetField($Nome, $flags).GetValue($tela)
}
function Invocar([string] $Nome, [object[]] $Argumentos = @()) {
    return $tipo.GetMethod($Nome, $flags).Invoke($tela, $Argumentos)
}

$tela = [Activator]::CreateInstance($tipo)
try {
    $familias = Campo 'cmbAACBSTipoConsulta'
    $base = Campo 'txtAACBSCnpjBase'
    $tiquete = Campo 'txtAACBSTiquete'
    $url = Campo 'txtAACBSUrlAssinada'
    $expiracao = Campo 'txtAACBSExpiracao'
    $grupo = Campo 'groupAACBSConsulta'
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
    Conferir (-not ((Campo 'btnAACBSConsultarPagamentos').Enabled)) 'Desabilitar pagamentos durante execucao.'
    Conferir (-not ((Campo 'btnAACBSConsultarRecolhimentos').Enabled)) 'Desabilitar recolhimentos durante execucao.'
    [void](Invocar 'AlterarControlesAACBS' @($true))
    Conferir ((Campo 'btnAACBSConsultarPagamentos').Enabled) 'Reabilitar pagamentos apos execucao.'
    Conferir ((Campo 'btnAACBSConsultarRecolhimentos').Enabled) 'Reabilitar recolhimentos apos execucao.'
    Write-Output ('Interface C#: ' + $script:verificacoes + ' verificacoes; 0 falhas. Nenhuma operacao remota executada.')
}
finally { $tela.Dispose() }
