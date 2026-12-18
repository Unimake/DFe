#Requires -Version 5.1
[CmdletBinding(DefaultParameterSetName = 'Offline')]
param(
    [Parameter(ParameterSetName = 'Offline')][switch]$Offline,
    [Parameter(Mandatory, ParameterSetName = 'Real')][switch]$Executar,
    [string]$Dll,
    [string]$RepositorioLocal
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'
if ($PSVersionTable.PSEdition -cne 'Desktop') { throw 'Execute este roteiro com Windows PowerShell 5.1 (.NET Framework).' }
if ($PSBoundParameters.ContainsKey('Executar') -and -not $Executar) { throw 'A execucao real exige -Executar com valor verdadeiro.' }
if (-not $RepositorioLocal) { $RepositorioLocal = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '../../..')) }
if (-not $Dll) { $Dll = Join-Path $RepositorioLocal 'Exemplos/CSharp/bin/Debug/Unimake.Business.DFe.dll' }
Import-Module (Join-Path $PSScriptRoot 'AACBS-RoteiroLocal.psm1') -Force

if ($PSCmdlet.ParameterSetName -eq 'Offline') {
    & (Get-Module AACBS-RoteiroLocal) {
        param($dllPath)
        $loaded = Import-AACBSAssembly $dllPath
        $metadata = [pscustomobject]@{ ambiente = 'ProducaoRestrita'; habilitarTestesReais = $true; permitirProducao = $false }
        Assert-RealEnvironment $metadata
        $failure = [FormatException]::new(('AACBS Autenticar: resposta incompat' + [char]0x00ed + 'vel com o contrato em $.'))
        $recognized = Get-ContractFailure $failure 'Autenticar'
        Assert-OfflineCondition ($null -ne $recognized -and $recognized.Path -ceq '$') 'framework-contrato-sem-dependencia-de-encoding'
        Assert-OfflineCondition ((Get-RoteiroEnvironment $metadata) -ceq 'Homologacao') 'framework-prr'
        $config = [Activator]::CreateInstance($loaded.Configuration)
        $config.TipoAmbiente = Get-RoteiroEnvironment $metadata
        $request = [Activator]::CreateInstance($loaded.Types.ConsultarDebitos.Request)
        $request.Cnpj = '00000001'
        $service = [Activator]::CreateInstance($loaded.Types.ConsultarDebitos.Service, [object[]]@($request, $config))
        Assert-OfflineCondition ([string]$service.Configuracoes.TipoAmbiente -ceq 'Homologacao') 'framework-instancia-prr'
        $dir = Join-Path ([IO.Path]::GetTempPath()) ('aacbs-framework-' + [Guid]::NewGuid().ToString('N'))
        [void][IO.Directory]::CreateDirectory($dir)
        $ctx = @{ State = New-LocalState; Path = Join-Path $dir 'estado.dpapi'; TokenScope = Get-Identity @('sintetico'); RunScope = Get-Identity @('debito'); Metadata = $metadata; Cnpj = '00000001'; Synthetic = $true }
        try {
            $now = Get-Now
            $issued = @{ Http = 200; Result = @{ AccessToken = 'TOKEN-SINTETICO'; TokenType = 'Bearer'; ExpiresIn = 3600 } }
            $null = Get-LocalToken $ctx $now { return $issued }
            $ctx.State = Read-LocalState $ctx.Path
            $token = Get-LocalToken $ctx $now { throw 'Reemissao indevida.' }
            Assert-OfflineCondition ($token -ceq 'TOKEN-SINTETICO') 'framework-cache-dpapi'
            $run = Start-Run $ctx $now
            $ctx.State = Read-LocalState $ctx.Path
            Assert-OfflineFailure { Get-Run $ctx $false $now } 'Abertura de debitos sem resultado confirmado.*' 'framework-abertura-indeterminada'
            Assert-OfflineFailure { Get-Run $ctx $true ($now + 86400000L) } 'Abertura de debitos sem resultado confirmado.*' 'framework-sem-replay'
        }
        finally {
            if ([IO.File]::Exists($ctx.Path)) { [IO.File]::Delete($ctx.Path) }
            [IO.Directory]::Delete($dir)
        }
        'Prova offline Framework aprovada: carga da DLL, instancia PRR, cache DPAPI e protecao de abertura indeterminada. Nenhuma API chamada.'
    } $Dll
    return
}

$version = [Diagnostics.FileVersionInfo]::GetVersionInfo([IO.Path]::GetFullPath($Dll))
Write-Output ('Windows PowerShell {0}; CLR {1}; DLL {2}.' -f $PSVersionTable.PSVersion, [Environment]::Version, $version.FileVersion)
Invoke-AACBSLocal -Repository $RepositorioLocal -Action Debitos -Dll $Dll -NewRun $false -KeepFinalXml $false -NoWait $true -RestrictedDebits $true -OpeningOnly $true
