# Captura pública de 14/12/2026 — domínios de débitos/créditos

Quatro documentos obtidos exclusivamente por GET público em `https://docs.receitafederal.gov.br/apuracao-cbs/`: `debito.html`, `credito.html`, `schemas/debito-retorno.schema.json` e `schemas/credito-retorno.schema.json`. O [manifesto](MANIFESTO-FONTES.csv) registra as URLs exatas, o instante de conclusão de cada captura em UTC, a quantidade de bytes e o SHA-256. Nenhuma outra fonte foi recapturada neste incremento. Os bytes recebidos foram gravados diretamente por `Invoke-WebRequest -OutFile`; não houve reserialização, normalização de whitespace ou edição dos documentos.

A primeira tentativa no shell restrito não resolveu o host público. A repetição com acesso de rede autorizado obteve somente esses quatro documentos. Não houve chamada a host de API fiscal, token ou URL assinada, leitura de credencial, arquivo privado, metadado ou journal operacional. A navegação documental na sessão consultou os mesmos quatro endereços públicos.

O `.gitattributes` local usa `-text` apenas para as capturas HTML/JSON, preservando os hashes em checkouts com conversão automática de fim de linha. A integridade dessas fontes brutas é medida por bytes e SHA-256; seus espaços de origem não representam edição do código. Os snapshots e manifestos de 24/11, 09/12 e 12/12 permanecem intactos.

## Revisões, proveniência e comparação

As duas páginas declaram revisão **1.5, de 11/12/2026**. A seção 6 anuncia os schemas como **JSON Schema Draft 2020-12, versão 1.0.0**. Os JSONs não têm data interna nem campo que declare revisão 1.0.0; não atribuir a eles uma data de publicação deduzida do HTML ou o rótulo do XML Unimake. O `$id` do schema de créditos é identificador textual do documento, sem requerer acesso ao host nele citado.

A [comparação com as últimas capturas](COMPARACAO-FONTES-ANTERIORES.csv) usa os HTMLs de 12/12 e os JSONs de 24/11. Os HTMLs mantêm exatamente os hashes e bytes de 12/12. Os dois JSON Schemas têm hashes diferentes dos de 24/11. As tabelas HTML atuais e os enums atuais coincidem nos conjuntos abaixo:

| Campo | Conjunto exato atual |
| --- | --- |
| Origem de débitos | `0, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 50, 51, 52, 53, 54, 55, 56` |
| Origem de créditos | `0, 20, 23, 32, 52` |
| Documento das duas famílias | `55, 57, 62, 63, 65, 66, 67, 83, 91, 92, 93, 97, 98` |

Frente à captura JSON de 24/11, débitos acrescentam as origens `23, 24, 25, 26, 27, 28, 29, 33, 34, 56`; créditos acrescentam `23` e removem `21, 22, 30, 31, 50, 51, 53, 54, 55`. As duas famílias acrescentam os documentos `83/98` e removem `64/94`. O DEV autorizou usar somente os conjuntos atuais, sem união com códigos antigos. Parser JSON e XSDs da DLL devem aplicar a mesma regra por família. O contrato público preserva `int` em .NET/COM e XML `1.00`.

A descrição da origem de débito `55` era `NOTA_CREDITO_MULTA_JUROS` no [HTML de 24/11](../2026-11-24/debito.html). A tabela atual usa `DEVOLUCAO_PERECIMENTO_TRANSPORTE_CIF_POR_APROPRIADO_NA_CRIACAO`. A DLL conserva o inteiro `55`, sem remapear números ou produzir uma tradução fiscal própria; a origem é inválida em créditos no domínio atual.

Esta captura prova publicação documental e sua identidade, sem comprovar resposta ou funcionamento de API. A compatibilidade `ni` de oito/14 dígitos nas quatro consultas, as rotas Produção/PRR, a pausa dos reais de 11/12, PCONT HTTP 403 e RAD-01 permanecem. [Contrato vigente](../../contratos/CONSULTAS.md#débitos-e-créditos) · [Dossiê AACBS-DOMINIOS](../../evidencias/DOMINIOS-2026-12-14/ENTREGA.md)
