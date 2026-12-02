[CmdletBinding()]
param(
    [string]$DiretorioInstalacao,
    [switch]$TestarRegressao,
    [switch]$Worker
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

# O worker roda no mesmo CLR/arquitetura do exemplo xHarbour, em processo novo.
# Apenas carrega o parser JSON e processa uma resposta sintetica. Nao cria servicos,
# nao chama Executar, nao le credenciais, nao acessa a rede nem modifica o registro COM.
if ($Worker) {
    if ([IntPtr]::Size -ne 4 -or $PSVersionTable.PSEdition -ne 'Desktop') {
        throw 'O worker exige Windows PowerShell de 32 bits.'
    }
    Add-Type -TypeDefinition @'
using System;
using System.IO;
using System.Reflection;
using System.Runtime.CompilerServices;
public static class AACBSJsonOffline
{
    public static int Verificar(string diretorio)
    {
        try
        {
            // A base do servico registra o resolvedor de assemblies usado pelo INTEROP.
            var dfe = Assembly.LoadFrom(Path.Combine(diretorio, "Unimake.Business.DFe.dll"));
            var servicoBase = dfe.GetType("Unimake.Business.DFe.Servicos.ServicoBase", true);
            RuntimeHelpers.RunClassConstructor(servicoBase.TypeHandle);

            var assembly = Assembly.LoadFrom(Path.Combine(diretorio, "System.Text.Json.dll"));
            var tipo = assembly.GetType("System.Text.Json.JsonDocument", true);
            var opcoes = Activator.CreateInstance(assembly.GetType("System.Text.Json.JsonDocumentOptions", true));
            MethodInfo parse = null;
            foreach (var metodo in tipo.GetMethods())
            {
                if (metodo.Name != "Parse") continue;
                var parametros = metodo.GetParameters();
                if (parametros.Length == 2 && parametros[0].ParameterType == typeof(string))
                    parse = metodo;
            }
            if (parse == null) throw new InvalidOperationException();
            using ((IDisposable)parse.Invoke(null, new object[] {
                "{\"tiqueteSolicitacao\":\"TIQUETE-SINTETICO\"}", opcoes })) { }
            Console.WriteLine("JSON sintetico no CLR de 32 bits: OK");
            return 0;
        }
        catch (Exception erro)
        {
            // Somente nomes de assemblies locais. Nunca imprimir excecao ou corpo bruto.
            for (var atual = erro; atual != null; atual = atual.InnerException)
            {
                var ausente = atual as FileNotFoundException;
                if (ausente != null && !String.IsNullOrEmpty(ausente.FileName))
                {
                    var nome = new AssemblyName(ausente.FileName);
                    Console.WriteLine("Dependencia local ausente: " + nome.Name + ", Version=" + nome.Version);
                    return 1;
                }
            }
            Console.WriteLine("Falha local ao carregar o parser JSON e suas dependencias.");
            return 2;
        }
    }
}
'@
    exit [AACBSJsonOffline]::Verificar($DiretorioInstalacao)
}

if ([string]::IsNullOrWhiteSpace($DiretorioInstalacao)) {
    $classes = [Microsoft.Win32.RegistryKey]::OpenBaseKey(
        [Microsoft.Win32.RegistryHive]::ClassesRoot, [Microsoft.Win32.RegistryView]::Registry32)
    try {
        $progId = $classes.OpenSubKey('Unimake.Business.DFe.Servicos.AACBS.ConsultarDebitos\CLSID')
        if ($null -eq $progId) { throw 'ConsultarDebitos nao registrado para COM de 32 bits.' }
        try { $clsid = $progId.GetValue('') } finally { $progId.Dispose() }
        $server = $classes.OpenSubKey("CLSID\$clsid\InprocServer32")
        if ($null -eq $server) { throw 'Registro COM sem InprocServer32.' }
        try { $codeBase = $server.GetValue('CodeBase') } finally { $server.Dispose() }
        $uri = [Uri]$codeBase
        if (-not $uri.IsFile -or $uri.IsUnc) { throw 'CodeBase COM deve ser arquivo local.' }
        $DiretorioInstalacao = Split-Path -Parent $uri.LocalPath
    } finally { $classes.Dispose() }
}
$DiretorioInstalacao = (Resolve-Path -LiteralPath $DiretorioInstalacao).Path
$powershell32 = Join-Path $env:WINDIR 'SysWOW64\WindowsPowerShell\v1.0\powershell.exe'
if (-not (Test-Path -LiteralPath $powershell32)) { throw 'Windows PowerShell de 32 bits nao encontrado.' }

function Invoke-ParserOffline([string]$Directory, [int]$ExpectedCode, [string]$ExpectedText) {
    $process = New-Object Diagnostics.Process
    $process.StartInfo.FileName = $powershell32
    $process.StartInfo.Arguments = '-NoProfile -ExecutionPolicy Bypass -File "{0}" -Worker -DiretorioInstalacao "{1}"' -f $PSCommandPath, $Directory
    $process.StartInfo.WorkingDirectory = $Directory
    $process.StartInfo.UseShellExecute = $false
    $process.StartInfo.CreateNoWindow = $true
    $process.StartInfo.RedirectStandardOutput = $true
    $process.StartInfo.RedirectStandardError = $true
    try {
        if (-not $process.Start()) { throw 'Nao foi possivel iniciar o parser offline.' }
        $stdout = $process.StandardOutput.ReadToEndAsync()
        $stderr = $process.StandardError.ReadToEndAsync()
        if (-not $process.WaitForExit(30000)) {
            $process.Kill()
            throw 'O parser offline excedeu 30 segundos.'
        }
        $process.WaitForExit()
        $text = $stdout.GetAwaiter().GetResult().Trim()
        # Nao propagar mensagens arbitrarias do host. O resultado usa somente stdout sanitizado.
        $null = $stderr.GetAwaiter().GetResult()
        $code = $process.ExitCode
    } finally { $process.Dispose() }
    if ($code -ne $ExpectedCode -or -not $text.Contains($ExpectedText)) {
        # O worker imprime somente diagnostico sintetico/local sanitizado.
        throw "Verificacao offline inesperada (codigo $code): $text"
    }
    Write-Output $text
}

Invoke-ParserOffline $DiretorioInstalacao 0 'JSON sintetico no CLR de 32 bits: OK'
if ($TestarRegressao) {
    $repositoryRoot = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..\..\..'))
    $root = Join-Path $repositoryRoot ('.local\aacbs-exemplos\dependencias-com\' + [Guid]::NewGuid().ToString('N'))
    $copy = Join-Path $root 'instalacao-simulada'
    New-Item -ItemType Directory -Path $copy -Force | Out-Null
    $memory = Join-Path $DiretorioInstalacao 'System.Memory.dll'
    if (-not (Test-Path -LiteralPath $memory)) { throw 'A massa completa deve conter System.Memory.dll.' }
    Get-ChildItem -LiteralPath $DiretorioInstalacao -Filter '*.dll' -File |
        Where-Object Name -ne 'System.Memory.dll' |
        Copy-Item -Destination $copy
    $results = @(
        Invoke-ParserOffline $copy 1 'Dependencia local ausente: System.Memory,'
        Copy-Item -LiteralPath $memory -Destination $copy
        Invoke-ParserOffline $copy 0 'JSON sintetico no CLR de 32 bits: OK'
    )
    $results | Set-Content -LiteralPath (Join-Path $root 'resultado.log') -Encoding UTF8
    Write-Output 'Regressao offline: ausencia detectada e instalacao completa validada, em processos separados.'
    Write-Output "Evidencia: $root"
}
