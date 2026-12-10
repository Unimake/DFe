[CmdletBinding()]
param([string]$XHarbourRoot = 'C:\xHB')

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

$repositoryRoot = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..\..'))
$compilerRoot = [IO.Path]::GetFullPath($XHarbourRoot).TrimEnd('\') + '\'
$builder = Join-Path $compilerRoot 'Bin\xBuild.exe'
foreach ($tool in @($builder, (Join-Path $compilerRoot 'Bin\xHB.exe'), (Join-Path $compilerRoot 'Bin\xLink.exe'))) {
    if (-not (Test-Path -LiteralPath $tool -PathType Leaf)) { throw "Ferramenta ausente: $tool" }
}

$manifest = Join-Path $PSScriptRoot 'menu.exe.xbp'
$projectText = [IO.File]::ReadAllText($manifest)
$sources = @([regex]::Matches($projectText, '(?im)^\[([^\r\n]+\.prg)\]\s*$') | ForEach-Object { $_.Groups[1].Value })
if ($sources.Count -eq 0) { throw 'O manifesto do menu nao lista fontes PRG.' }
foreach ($source in $sources) {
    # O manifesto deste exemplo usa somente nomes locais. Nao copiar outros diretorios.
    if ([IO.Path]::GetFileName($source) -cne $source) { throw "Fonte fora da pasta do exemplo: $source" }
    if (-not (Test-Path -LiteralPath (Join-Path $PSScriptRoot $source) -PathType Leaf)) {
        throw "Fonte ausente no manifesto: $source"
    }
}

# Copiar apenas os fontes/includes e as configuracoes de build, sem XMLs ou executaveis existentes.
$output = Join-Path $repositoryRoot ('.local\aacbs-exemplos\menu-xharbour\' + [Guid]::NewGuid().ToString('N'))
$objects = Join-Path $output 'obj-builder'
New-Item -ItemType Directory -Path $objects -Force | Out-Null
foreach ($source in $sources) {
    Copy-Item -LiteralPath (Join-Path $PSScriptRoot $source) -Destination $output
}
Get-ChildItem -LiteralPath $PSScriptRoot -Filter '*.ch' -File | Copy-Item -Destination $output

$profile = Join-Path $output 'xbuild.windows.ini'
$profileText = [IO.File]::ReadAllText((Join-Path $PSScriptRoot 'xbuild.windows.ini'))
$profileText = $profileText.Replace('C:\xHB\', $compilerRoot).Replace('c:\xHB\', $compilerRoot)
[IO.File]::WriteAllText($profile, $profileText, [Text.Encoding]::ASCII)

$settings = [ordered]@{
    CINI = $profile
    LAUTORUN = '.F.'
    INCLUDEFOLDERS = (Join-Path $compilerRoot 'Include') + ';' + $output
    OUTPUTFOLDER = $objects
    PRG_OUTPUTFOLDER = $objects
    C_OUTPUTFOLDER = $objects
    TARGETFOLDER = $output
}
foreach ($name in $settings.Keys) {
    $pattern = '(?m)^' + [regex]::Escape($name) + ' =[^\r\n]*'
    if ([regex]::Matches($projectText, $pattern).Count -ne 1) { throw "Configuracao ausente ou duplicada: $name" }
    $replacement = $name + ' = ' + $settings[$name]
    $projectText = [regex]::Replace($projectText, $pattern, [System.Text.RegularExpressions.MatchEvaluator]{ param($match) $replacement })
}
$project = Join-Path $output 'menu.exe.xbp'
[IO.File]::WriteAllText($project, $projectText, [Text.Encoding]::ASCII)

$previousPath = $env:PATH
Push-Location $output
try {
    $env:PATH = (Join-Path $compilerRoot 'Bin') + ';' + $previousPath
    & $builder $project -Link -All
    if ($LASTEXITCODE -ne 0) { throw "Falha ao compilar/linkar o menu. Consulte $output" }
} finally {
    $env:PATH = $previousPath
    Pop-Location
}
if (-not (Test-Path -LiteralPath (Join-Path $output 'menu.exe') -PathType Leaf)) {
    throw "O Builder nao produziu menu.exe. Consulte $output"
}
Write-Host "Menu compilado e linkado sem executar: $output"
