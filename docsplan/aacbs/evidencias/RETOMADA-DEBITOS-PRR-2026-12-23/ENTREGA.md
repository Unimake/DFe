# Reteste único de débitos PRR — 23/12/2026

Revisão pública posterior: [documentação e avisos operacionais conferidos em 23/12](REVISAO-DOCUMENTACAO.md). O guia de credenciais passou a orientar o Portal de Serviços; não foi identificada mudança de contrato de débitos que explique ou resolva os HTTP 403/503. A revisão não gerou tráfego autenticado.

O DEV informou que a Receita ainda não respondeu ao atendimento **202601489805** e autorizou novo teste de débitos em Produção Restrita, guardando o token para reuso. Foi executada uma única nova abertura, sem reconciliar ou alterar as duas anteriores e sem repetição automática.

## Execução e resultado

Windows PowerShell 5.1/.NET Framework, DLL do exemplo C# com ProductVersion `20261214.1700.25+d0d4b904275773b9b643e6d7d01b4e6079408794`. Credenciais lidas exclusivamente do cadastro local protegido. Ambiente PRR e CNPJ-base da matriz configurada, sem mudança de ambiente ou rota alternativa.

| Etapa | Observação |
|---|---|
| Token anterior | Não havia token utilizável no cache deste contexto; o token de 18/12 já havia expirado |
| Autenticação | Uma chamada ao `/token`, HTTP **200**, em **23/12/2026 às 11:15:36 UTC (08:15:36 de Brasília)** |
| Persistência | Novo token salvo em DPAPI antes do POST fiscal, no journal/cache local ignorado pelo Git |
| Abertura | Um POST para `https://api.receitafederal.gov.br/prr-apuracao-cbs/v2/debitos/{cnpjBase}`, HTTP **403**, às **11:15:36 UTC (08:15:36 de Brasília)** |
| Contrato da resposta | Incompatível em `$`; nenhum código de aplicação reconhecido |
| Tíquete confirmado | Não |
| Estado | Nova tentativa em `AberturaAmbigua`; três aberturas no contexto, incluindo as duas anteriores preservadas sem reconciliação |
| Repetições e outras operações | Nenhuma repetição, situação, link, download, outra família, DARF ou pagamento |

A execução excepcional foi limitada, em processo descartável, à existência das duas tentativas anteriores e ao identificador/estado 403 ambíguo esperado da última. A liberação foi consumida uma única vez nesse processo. O módulo no disco e sua proteção geral de retomada não foram alterados. A nova abertura foi acrescentada ao mesmo journal antes do POST.

## Conferência do cache e condições de retomada

A leitura posterior, sem HTTP, confirmou o novo token cifrado utilizável e as três tentativas preservadas. O roteiro calculou o uso do token até **12:14:34 UTC (09:14:34 de Brasília)** em 23/12, já com margem de segurança. Esse horário não estende a validade remota; a persistência não permite reaproveitar um token expirado.

O reteste não demonstrou restabelecimento do acesso ao recurso. O HTTP 200 comprova emissão de token, sem comprovar autorização para débitos PRR. O HTTP 403 com corpo não reconhecido continua sem causa específica confirmada e não comprova ausência de processamento. Manter o atendimento **202601489805** em acompanhamento e preservar todas as aberturas indeterminadas. Nenhuma nova tentativa foi programada.

Não foram expostos ou versionados token, credenciais, Authorization ou corpo remoto. As pendências RAD-01, PCONT e demais famílias permanecem intactas. Não houve alteração funcional da DLL, build, publicação ou commit neste reteste.

## Comparação com Produção autorizada posteriormente

O DEV solicitou expressamente um teste em Produção para comparar o resultado. Foi executada uma única abertura de débitos, na mesma DLL/.NET Framework, com seleção de Produção apenas em memória (`ProducaoBeta` no roteiro legado, `TipoAmbiente.Producao` na DLL). O cadastro local permaneceu `ProducaoRestrita`; não houve fallback ou migração de tíquetes PRR.

Não havia token válido no contexto separado de Produção. Uma autenticação em `/token` retornou **HTTP 200 em 23/12/2026 às 11:21:48 UTC (08:21:48 de Brasília)**; o novo token foi salvo cifrado antes do POST. O único POST para `https://api.receitafederal.gov.br/apuracao-cbs/v2/debitos/{cnpjBase}` retornou **HTTP 503 no mesmo segundo**, com resposta incompatível em `$`, sem código de aplicação reconhecido ou tíquete confirmado. A nova tentativa de Produção ficou `AberturaAmbigua` no journal.

A conferência posterior somente de leitura confirmou três aberturas PRR preservadas e uma abertura de Produção, com caches de token separados por ambiente. Token de Produção utilizável pelo roteiro até **12:20:48 UTC (09:20:48 Brasília)**, com margem de segurança e sem prolongar sua validade remota. Token PRR ainda válido na conferência, sem reemissão para PRR.

Produção apresentou resultado diferente (503) do PRR (403), mas nenhuma das aberturas retornou recibo reconhecido. O HTTP isolado e o corpo não reconhecido não identificam a origem gateway/backend nem demonstram que a operação deixou de ser processada. Não houve retentativa, acompanhamento, download, DARF, pagamento ou chamada de outra família. Nenhuma nova chamada programada; preservar ambas as pendências de acesso e processamento.
