#requires -Version 5.1
<#
.SYNOPSIS
Valida o INTEROP da AACBS no .NET Framework x86 com Newtonsoft.Json 13.0.1.
.DESCRIPTION
Compila a DLL e o teste em uma pasta temporaria e executa as chamadas via COM
com transporte simulado. Usa o compilador .NET Framework e o targeting pack 4.8.
A Newtonsoft.Json 13.0.1 deve estar no cache NuGet global ou ser fornecida
pelo parametro NewtonsoftJsonDll com o arquivo lib/net45/Newtonsoft.Json.dll.
.EXAMPLE
.\Testar-AACBSNewtonsoftInterop32.ps1 -SemRestaurar
#>
[CmdletBinding()]
param(
    [string] $NewtonsoftJsonDll,
    [switch] $SemRestaurar
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

$compilador = Join-Path $env:WINDIR 'Microsoft.NET\Framework\v4.0.30319\csc.exe'
$referencias = Join-Path ([Environment]::GetEnvironmentVariable('ProgramFiles(x86)')) 'Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8'
$netstandard = Join-Path $referencias 'Facades\netstandard.dll'
$systemNetHttp = Join-Path $referencias 'System.Net.Http.dll'
foreach ($arquivo in @($compilador, $netstandard, $systemNetHttp)) {
    if (-not (Test-Path -LiteralPath $arquivo -PathType Leaf)) {
        throw "Instale o .NET Framework e o targeting pack 4.8. Arquivo ausente em '$arquivo'."
    }
}

if (-not $NewtonsoftJsonDll) {
    $cacheNuGet = $env:NUGET_PACKAGES
    if (-not $cacheNuGet) {
        $cacheNuGet = Join-Path $env:USERPROFILE '.nuget\packages'
    }
    $NewtonsoftJsonDll = Join-Path $cacheNuGet 'newtonsoft.json\13.0.1\lib\net45\Newtonsoft.Json.dll'
}
$dependencia = Get-Item -LiteralPath $NewtonsoftJsonDll -ErrorAction SilentlyContinue
if (-not $dependencia -or $dependencia.VersionInfo.FileVersion -ne '13.0.1.25517') {
    throw "Informe -NewtonsoftJsonDll com lib/net45/Newtonsoft.Json.dll do pacote 13.0.1. Arquivo conferido em '$NewtonsoftJsonDll'."
}

$source = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..\..\..\..')).Path
$projeto = Join-Path $source '.NET Standard\Unimake.Business.DFe\Unimake.Business.DFe.csproj'
$raizTemporaria = (Get-Item -LiteralPath ([System.IO.Path]::GetTempPath())).FullName.TrimEnd('\')
$nomeExecucao = 'AACBS-Interop32-' + [Guid]::NewGuid().ToString('N')
$execucao = New-Item -ItemType Directory -Path (Join-Path $raizTemporaria $nomeExecucao)

try {
    $saida = $execucao.FullName
    $documentacao = Join-Path $saida 'Unimake.Business.DFe.xml'
    $argumentosBuild = @(
        'build', $projeto, '-c', 'INTEROP_Release', '-o', $saida,
        "-p:DocumentationFile=$documentacao", '-p:RunPostBuildEvent=Never'
    )
    if ($SemRestaurar) {
        $argumentosBuild += '--no-restore'
    }
    & dotnet @argumentosBuild
    if ($LASTEXITCODE -ne 0) {
        throw "Falha ao compilar o INTEROP ($LASTEXITCODE)."
    }

    $dll = Join-Path $saida 'Unimake.Business.DFe.dll'
    $newtonsoftLocal = Join-Path $saida 'Newtonsoft.Json.dll'
    Copy-Item -LiteralPath $dependencia.FullName -Destination $newtonsoftLocal -Force

    # O nome do executavel usa o InternalsVisibleTo existente para injetar o transporte simulado.
    $executavel = Join-Path $saida 'Unimake.DFe.Test.exe'
    $codigo = Join-Path $PSScriptRoot 'AACBSNewtonsoftInterop32Test.cs'
    & $compilador /nologo /codepage:65001 /platform:x86 "/out:$executavel" "/r:$netstandard" "/r:$systemNetHttp" "/r:$dll" "/r:$newtonsoftLocal" $codigo
    if ($LASTEXITCODE -ne 0) {
        throw "Falha ao compilar o teste x86 ($LASTEXITCODE)."
    }

    Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'AACBSNewtonsoftInterop32Test.exe.config') -Destination "$executavel.config"
    & $executavel
    if ($LASTEXITCODE -ne 0) {
        throw "Falha no teste de regressao INTEROP x86 ($LASTEXITCODE)."
    }
}
finally {
    $pasta = Get-Item -LiteralPath $execucao.FullName
    if ($pasta.Parent.FullName.TrimEnd('\') -eq $raizTemporaria -and
        $pasta.Name -ceq $nomeExecucao -and -not ($pasta.Attributes -band [System.IO.FileAttributes]::ReparsePoint)) {
        Remove-Item -LiteralPath $pasta.FullName -Recurse -Force
    }
}
