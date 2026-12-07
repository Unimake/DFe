param(
    [Parameter(Mandatory = $true)]
    [string]$OutputDirectory,
    [switch]$Check
)

$ErrorActionPreference = 'Stop'
$root = Split-Path $PSScriptRoot -Parent
$catalogPath = Join-Path $root 'source/.NET Standard/Unimake.Business.DFe/Xml/NFe/Txt/NFeTxtLayoutCatalog.cs'
$schemaPaths = @(
    (Join-Path $root 'source/.NET Standard/Unimake.Business.DFe/Xml/Schemas/NFe/leiauteNFe_v4.00.xsd'),
    (Join-Path $root 'source/.NET Standard/Unimake.Business.DFe/Xml/Schemas/NFe/DFeTiposBasicos_v1.00.xsd')
)
$catalog = Get-Content -LiteralPath $catalogPath

$descriptions = @{}
$xmlNames = @{}
foreach ($schemaPath in $schemaPaths) {
    [xml]$schema = Get-Content -LiteralPath $schemaPath -Raw
    foreach ($element in $schema.SelectNodes('//*[(local-name()="element" or local-name()="attribute") and @name and ./*[local-name()="annotation"]/*[local-name()="documentation"]]')) {
        $name = $element.GetAttribute('name').ToLowerInvariant()
        $node = $element.SelectSingleNode('./*[local-name()="annotation"]/*[local-name()="documentation"]')
        $description = ($node.InnerText -replace '\s+', ' ').Trim()
        if ($description -and -not $descriptions.ContainsKey($name)) {
            $descriptions[$name] = $description
            $xmlNames[$name] = $element.GetAttribute('name')
        }
    }
}

$families = [ordered]@{
    '01-identificacao-e-partes' = @{ Title = 'Identificação, partes e locais'; Letters = 'ABCDEFG'; Intro = 'Identificação da nota, documentos referenciados, emitente, destinatário, retirada e entrega.' }
    '02-itens-e-produtos' = @{ Title = 'Itens, produtos e detalhes específicos'; Letters = 'HIJKL'; Intro = 'Abertura do item, produto, importação, exportação, rastreabilidade, veículos, medicamentos, armas e combustíveis.' }
    '03-tributos-do-item' = @{ Title = 'Tributos do item'; Letters = 'MNOPQRSTUV'; Intro = 'ICMS, IPI, II, PIS, COFINS, ISSQN, tributos devolvidos e IBS/CBS. Cada segmento pertence ao item aberto por H.' }
    '04-totais-e-fechamento' = @{ Title = 'Totais, transporte, cobrança e informações adicionais'; Letters = 'WXYZ'; Intro = 'Totais da nota, transporte, cobrança/pagamento e informações complementares.' }
}

function Get-Group([string]$key) {
    $prefix = $key.Substring(0, 1).ToUpperInvariant()
    if ($key -eq 'UB132') { return 'NFe/infNFe/det/imposto/IBSCBS/gTribSN' }
    if ($key -eq 'W59F') { return 'NFe/infNFe/total/IBSCBSTot/gTribSN' }
    if ($key -eq 'YV01') { return 'NFe/infNFe/gPgtoVinc/gPgto' }
    if ($key -like 'NA*') { return 'NFe/infNFe/det/imposto/ICMSUFDest' }
    if ($prefix -eq 'N') {
        $icms = switch -Regex ($key) {
            '^N02A$' { 'ICMS02'; break }
            '^N02' { 'ICMS00'; break }
            '^N03A$' { 'ICMS15'; break }
            '^N03' { 'ICMS10'; break }
            '^N04' { 'ICMS20'; break }
            '^N05' { 'ICMS30'; break }
            '^N06' { 'ICMS40'; break }
            '^N07A$' { 'ICMS53'; break }
            '^N07' { 'ICMS51'; break }
            '^N08A$' { 'ICMS61'; break }
            '^N08' { 'ICMS60'; break }
            '^N09' { 'ICMS70'; break }
            '^N10A' { 'ICMSPart'; break }
            '^N10B' { 'ICMSST'; break }
            '^N10C' { 'ICMSSN101'; break }
            '^N10D' { 'ICMSSN102'; break }
            '^N10E' { 'ICMSSN201'; break }
            '^N10F' { 'ICMSSN202'; break }
            '^N10G' { 'ICMSSN500'; break }
            '^N10H' { 'ICMSSN900'; break }
            '^N10' { 'ICMS90'; break }
            '^NB' { 'ICMSPrevistoPagtoAntecip'; break }
        }
        if ($icms) { return "NFe/infNFe/det/imposto/ICMS/$icms" }
    }
    switch ($prefix) {
        A { return 'NFe/infNFe (atributos)' }
        B { return 'NFe/infNFe/ide' }
        C { return 'NFe/infNFe/emit' }
        D { return 'NFe/infNFe/avulsa' }
        E { return 'NFe/infNFe/dest' }
        F { return 'NFe/infNFe/retirada' }
        G { if ($key -match '^(G51|G52|GA)') { return 'NFe/infNFe/autXML' }; return 'NFe/infNFe/entrega' }
        H { return 'NFe/infNFe/det' }
        I { return 'NFe/infNFe/det/prod' }
        J { return 'NFe/infNFe/det/prod/veicProd' }
        K { return 'NFe/infNFe/det/prod/med' }
        L { return 'NFe/infNFe/det/prod (grupo específico)' }
        M { return 'NFe/infNFe/det/imposto' }
        N { return 'NFe/infNFe/det/imposto/ICMS' }
        O { return 'NFe/infNFe/det/imposto/IPI' }
        P { return 'NFe/infNFe/det/imposto/II' }
        Q { return 'NFe/infNFe/det/imposto/PIS' }
        R { return 'NFe/infNFe/det/imposto/PISST' }
        S { return 'NFe/infNFe/det/imposto/COFINS' }
        T { return 'NFe/infNFe/det/imposto/COFINSST' }
        U { if ($key -eq 'UA') { return 'NFe/infNFe/det/impostoDevol' }; if ($key -like 'UB*') { return 'NFe/infNFe/det/imposto/IBSCBS' }; return 'NFe/infNFe/det/imposto/ISSQN' }
        V { if ($key -like 'VA*') { return 'NFe/infNFe/det/obsItem' }; if ($key -like 'VB*') { return 'NFe/infNFe/det' }; if ($key -like 'VC*') { return 'NFe/infNFe/det/DFeReferenciado' }; return 'NFe/infNFe/det/infAdProd' }
        W { return 'NFe/infNFe/total' }
        X { return 'NFe/infNFe/transp' }
        Y { if ($key -match '^Y(V|A)') { return 'NFe/infNFe/pag' }; if ($key -eq 'YB') { return 'NFe/infNFe/infIntermed' }; return 'NFe/infNFe/cobr' }
        Z { if ($key -like 'ZD*') { return 'NFe/infNFe/infRespTec' }; if ($key -like 'ZF*') { return 'NFe/infNFe/agropecuario' }; if ($key -like 'ZA*') { return 'NFe/infNFe/exporta' }; if ($key -like 'ZB*') { return 'NFe/infNFe/compra' }; if ($key -like 'ZC*') { return 'NFe/infNFe/cana' }; return 'NFe/infNFe/infAdic' }
    }
}

function Get-Meaning([string]$name, [string]$group, [string]$segmentKey) {
    if (-not $name) { return 'Posição vazia reservada no layout desta variante; mantenha o separador. Não gera uma tag própria.' }
    if ($segmentKey -eq 'UB132') {
        switch ($name) {
            'pIBSSN' { return 'Alíquota efetiva do IBS do item para optante do Simples Nacional.' }
            'vIBSSN' { return 'Valor do IBS do item para optante do Simples Nacional.' }
            'pCBSSN' { return 'Alíquota efetiva da CBS do item para optante do Simples Nacional.' }
            'vCBSSN' { return 'Valor da CBS do item para optante do Simples Nacional.' }
        }
    }
    if ($name -eq 'CNPJ_CPF') { return 'Documento do participante: preencher CNPJ ou CPF, conforme o caso.' }
    if ($name -eq 'Id') { return 'Identificador da NF-e: chave de acesso precedida por NFe.' }
    if ($name -eq 'versao') { return 'Versão do leiaute XML, normalmente 4.00.' }
    $special = @{
        'indescala'='Indicador de produção em escala relevante do fabricante.'
        'cbenef'='Código de benefício fiscal da operação, quando aplicável.'
        'cagreg'='Código de agregação para rastreabilidade do produto.'
        'cclasstribis'='Código de classificação tributária do Imposto Seletivo.'
        'cclasstrib'='Código de classificação tributária do IBS/CBS.'
        'paliqibsuf'='Alíquota do IBS da unidade federada.'
        'paliqibsmun'='Alíquota do IBS do município.'
        'paliqcbs'='Alíquota da CBS.'
        'adremibsret'='Alíquota ad rem do IBS retido anteriormente.'
        'adremcbsret'='Alíquota ad rem da CBS retida anteriormente.'
        'pdifibs'='Percentual de diferimento do IBS.'
        'vibsmonodif'='Valor do diferimento do IBS monofásico.'
        'pdifcbs'='Percentual de diferimento da CBS.'
        'vcbsmonodif'='Valor do diferimento da CBS monofásica.'
        'xcampo'='Nome do campo de observação do contribuinte ou do fisco.'
        'xtexto'='Texto da observação do contribuinte ou do fisco.'
        'cpfadicional'='CPF adicional informado para o participante, quando aplicável.'
        'cnpjadicional'='CNPJ adicional informado para o participante, quando aplicável.'
        'ufguia'='UF de emissão da guia.'
    }
    $key = $name.ToLowerInvariant()
    if ($special.ContainsKey($key)) { return $special[$key] }
    if ($descriptions.ContainsKey($key)) {
        $value = $descriptions[$key]
        $value = ($value -split '(?<=[.!?])\s+')[0]
        if ($value.Length -gt 240) { $value = $value.Substring(0, 237).TrimEnd() + '…' }
        return $value
    }
    if ($name -match '^(v|p|q|n|c|x|d|dh|tp|ind)(.+)$') {
        $label = @{'v'='Valor'; 'p'='Percentual'; 'q'='Quantidade'; 'n'='Número'; 'c'='Código'; 'x'='Descrição'; 'd'='Data'; 'dh'='Data e hora'; 'tp'='Tipo'; 'ind'='Indicador'}[$Matches[1]]
        return "$label do campo fiscal $name no grupo $group; confira o domínio e a obrigatoriedade no leiaute oficial."
    }
    return "Campo fiscal $name do grupo $group; confira o domínio e a obrigatoriedade no leiaute oficial."
}

$entries = @()
foreach ($line in $catalog) {
    if ($line -match 'layouts\.Add\("([^"]+)", prefix \+ "([^"]+)"') {
        $key = $Matches[1]
        $layout = $Matches[2]
        $parts = $layout.Split('|')
        if ($parts[-1] -ne '') { throw "Entrada sem pipe final: $key" }
        [string[]]$fields = @()
        if ($parts.Length -gt 2) { $fields = [string[]]$parts[1..($parts.Length - 2)] }
        $entries += [pscustomobject]@{ Key=$key; Segment=$parts[0]; Layout=$layout; Fields=$fields; Group=(Get-Group $key) }
    }
}
if ($entries.Count -ne 265) { throw "Esperados 265 layouts; encontrados $($entries.Count). Reveja o catálogo e o gerador." }

foreach ($familyName in $families.Keys) {
    $family = $families[$familyName]
    $selected = @($entries | Where-Object { $family.Letters.Contains($_.Key.Substring(0,1).ToUpperInvariant()) })
    $out = [System.Collections.Generic.List[string]]::new()
    $out.Add("# $($family.Title) — referência do TXT de NF-e/NFC-e")
    $out.Add('')
    $out.Add($family.Intro)
    $out.Add('')
    $out.Add('A ordem dos campos é a ordem dos pipes. Um pipe final encerra o último campo. Uma linha vazia entre dois pipes significa campo não informado; `0` ou `0.00` é valor informado e pode produzir tag zero. A presença de um campo no catálogo não dispensa as regras de obrigatoriedade, exclusividade, precisão e validação do XML.')
    $out.Add('')
    $out.Add('As descrições dos campos acompanham o XSD incorporado à DLL; em nomes repetidos, interprete-as no contexto do grupo XML indicado. Alguns campos do TXT são auxiliares ou variantes históricas e não correspondem literalmente a uma tag: confirme o XML resultante ao integrar.')
    $out.Add('')
    $out.Add('Consulte também o [guia de uso](../conversao-txt-para-xml.md), o [índice dos blocos](./README.md) e o [leiaute oficial da NF-e/NFC-e](https://moc.sped.fazenda.pr.gov.br/NFe_NFCe/Leiaute.html).')
    foreach ($entry in $selected) {
        $out.Add('')
        $out.Add("## $($entry.Key) — $($entry.Group)")
        $out.Add('')
        $out.Add('```text')
        $out.Add($entry.Layout)
        $out.Add('```')
        $out.Add('')
        $out.Add("Segmento no arquivo: ``$($entry.Segment)``. Grupo XML relacionado: ``$($entry.Group)``.")
        if ($entry.Fields.Count -gt 0) {
            $out.Add('')
            $out.Add('| Posição | Campo do TXT | Tag/campo XML | Finalidade |')
            $out.Add('|---:|---|---|---|')
            for ($i=0; $i -lt $entry.Fields.Count; $i++) {
                $field = $entry.Fields[$i]
                $xmlTag = if (-not $field) { '—' } elseif ($field -eq 'CNPJ_CPF') { 'CNPJ ou CPF' } elseif ($xmlNames.ContainsKey($field.ToLowerInvariant())) { $xmlNames[$field.ToLowerInvariant()] } else { $field }
                $txtLabel = if (-not $field) { '(vazio)' } else { $field }
                $meaning = (Get-Meaning $field $entry.Group $entry.Key) -replace '\|', '\|'
                $out.Add("| $($i+1) | ``$txtLabel`` | ``$xmlTag`` | $meaning |")
            }
        }
    }
    $target = Join-Path $OutputDirectory "$familyName.md"
    $content = ($out -join "`n") + "`n"
    if ($Check) {
        if (-not (Test-Path -LiteralPath $target) -or (Get-Content -LiteralPath $target -Raw) -ne $content) { throw "Documento desatualizado: $target" }
    } else {
        [System.IO.Directory]::CreateDirectory($OutputDirectory) | Out-Null
        [System.IO.File]::WriteAllText($target, $content, [System.Text.UTF8Encoding]::new($false))
    }
}
Write-Output "Conferidos $($entries.Count) layouts em $($families.Count) páginas."
