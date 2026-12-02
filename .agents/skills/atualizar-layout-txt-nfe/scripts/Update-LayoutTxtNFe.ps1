param(
    [switch]$Check
)

$ErrorActionPreference = 'Stop'

$repoRoot = [System.IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..\..\..'))
$catalogPath = Join-Path $repoRoot 'source/.NET Standard/Unimake.Business.DFe/Xml/NFe/Txt/NFeTxtLayoutCatalog.cs'
$outputPath = Join-Path $repoRoot 'LAYOUT-TXT-NFE-NFCE.md'

if (-not [System.IO.File]::Exists($catalogPath)) {
    throw "Catálogo não encontrado: $catalogPath"
}

$source = [System.IO.File]::ReadAllText($catalogPath)
$entryPattern = 'layouts\.Add\("(?<key>[^"]+)",\s*prefix\s*\+\s*"(?<layout>[^"]+)"\);'
$entries = [System.Text.RegularExpressions.Regex]::Matches($source, $entryPattern)
$declarations = [System.Text.RegularExpressions.Regex]::Matches($source, 'layouts\.Add\s*\(')

if ($entries.Count -eq 0 -or $entries.Count -ne $declarations.Count) {
    throw "Catálogo não interpretado por completo: $($entries.Count) entradas reconhecidas de $($declarations.Count) declarações."
}

$groups = [ordered]@{}
foreach ($entry in $entries) {
    $key = $entry.Groups['key'].Value
    $layout = $entry.Groups['layout'].Value
    if ($layout -notmatch '^[A-Za-z][A-Za-z0-9]*\|.*\|$') {
        throw "Layout inválido na chave ${key}: $layout"
    }

    $group = $layout.Substring(0, 1).ToUpperInvariant()
    if (-not $groups.Contains($group)) {
        $groups[$group] = New-Object 'System.Collections.Generic.List[string]'
    }

    $segment = $layout.Substring(0, $layout.IndexOf('|'))
    if ($key -cne $segment.ToUpperInvariant()) {
        $groups[$group].Add("# $key")
    }
    $groups[$group].Add($layout)
}

$marker = '<!-- catalogo-de-layouts -->'
$actual = $null
$intro = @'
# Layout TXT da NF-e/NFC-e

O catálogo abaixo mostra a ordem dos campos aceita pela DLL `Unimake.DFe`. Nas variantes, o identificador após `#` é a chave interna usada para selecionar o layout.
'@
$intro = $intro.Replace("`r`n", "`n") + "`n`n"
if ([System.IO.File]::Exists($outputPath)) {
    $actual = [System.IO.File]::ReadAllText($outputPath).Replace("`r`n", "`n")
    $markerIndex = $actual.IndexOf("`n$marker`n", [System.StringComparison]::Ordinal)
    if ($markerIndex -ge 0) {
        $intro = $actual.Substring(0, $markerIndex + 1)
    }
}

$lines = New-Object 'System.Collections.Generic.List[string]'
$lines.Add($marker)
$lines.Add('')

foreach ($group in $groups.Keys) {
    $lines.Add("## $group")
    $lines.Add('')
    $lines.Add('```text')
    foreach ($line in $groups[$group]) {
        $lines.Add($line)
    }
    $lines.Add('```')
    $lines.Add('')
}

$expected = $intro + [string]::Join("`n", $lines) + "`n"
$utf8 = New-Object System.Text.UTF8Encoding($false)

if ($Check) {
    if ($null -eq $actual) {
        throw "Markdown não encontrado: $outputPath"
    }
    if ($actual -cne $expected) {
        throw "O Markdown diverge do catálogo: $outputPath"
    }
    Write-Output "Conferidos $($entries.Count) layouts: $outputPath"
    return
}

[System.IO.File]::WriteAllText($outputPath, $expected, $utf8)
Write-Output "Atualizados $($entries.Count) layouts: $outputPath"
