# Incremento AACBS-DOMINIOS — 14/12/2026

Estado na entrega original: **DELIVERED_FOR_REVIEW**, em 14/12/2026. Implementação e verificações offline concluídas. O DEV autorizou aplicar os domínios atuais de débitos/créditos e dispensou explicitamente a compatibilidade com os códigos antigos. A aprovação humana desta entrega pertence ao DEV; os estados anteriores permanecem como registrados no [PDCA](../../PDCA.md).

## Base, responsáveis e limites

- Base: árvore limpa em `e5fba5ddc1f8` antes deste incremento. [Checkpoint final](CHECKPOINT-CODIGO.csv): dez arquivos de parser, XSDs, testes/massas e exemplo XML publicado, com SHA-256 e bytes; versões temporárias de pacote ficam fora desse inventário.
- Orquestrador/implementador: agente raiz, responsável por parser JSON e XSDs de débitos/créditos, integração e execução dos checks.
- Autor dos testes: agente delegado pelo orquestrador, responsável por testes e fixtures sintéticas em AACBS.
- Documentação/fontes: agente `dominios_docs_impl`, responsável apenas por `docsplan/aacbs`, sem scripts, builds ou testes. Modelo/esforço: herdados do orquestrador; nenhum override solicitado.
- Não há autorização para tráfego fiscal, autenticação real, leitura de credenciais ou dados privados, emissão/pagamento, alteração funcional de UniNFe/PRO, commit/push ou publicação no nuget.org. Somente os quatro documentos públicos qualificados foram capturados. O fluxo oficial do pacote também consulta os serviços públicos de NuGet/GitHub, sem chamar a Receita. A validação local do consumidor exigida no AGENTS.md, já autorizada neste chat, usa referências temporárias e restaura os bytes originais depois dos testes.

## Contrato e fonte qualificada

A [captura pública](../../fontes/2026-12-14/README.md), o [manifesto](../../fontes/2026-12-14/MANIFESTO-FONTES.csv) e a [comparação](../../fontes/2026-12-14/COMPARACAO-FONTES-ANTERIORES.csv) identificam F03/F04/F14/F15 por URL, UTC, bytes e SHA-256. As páginas são 1.5 de 11/12; anunciam JSON Schema 1.0.0, enquanto os JSONs não contêm data/revisão interna. HTML e enums atuais coincidem. Snapshots anteriores permanecem imutáveis.

| Campo/família | Domínio exato atual |
| --- | --- |
| Origem de débitos — 23 valores | `0, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 50, 51, 52, 53, 54, 55, 56` |
| Origem de créditos — cinco valores | `0, 20, 23, 32, 52` |
| Documento de ambas — 13 valores | `55, 57, 62, 63, 65, 66, 67, 83, 91, 92, 93, 97, 98` |

Sem união com legado: rejeitar `documento=64/94` nas duas famílias, as nove origens antigas de crédito `21, 22, 30, 31, 50, 51, 53, 54, 55` e os demais valores exclusivos de débito usados em crédito. O parser e os XSDs devem concordar no XML independente e no ramo do envelope de download. Os tipos públicos `int`, o XML `1.00`, o `ni` de oito/14 dígitos e as rotas Produção/PRR permanecem preservados.

A origem de débito `55` muda de descrição documental: `NOTA_CREDITO_MULTA_JUROS` na captura de novembro passa a `DEVOLUCAO_PERECIMENTO_TRANSPORTE_CIF_POR_APROPRIADO_NA_CRIACAO` na atual. Seu inteiro permanece `55`, sem remapeamento. Não se trata de prova de resposta fiscal real.

## Critérios e execução offline

O autor dos testes cobre todos os valores atuais, os removidos, o isolamento de origem entre famílias, zero, tipos JSON inválidos, XML independente e envelope. O executor único registra abaixo resultados efetivamente obtidos, distinguindo a execução integral inicial e a revalidação das duas classes afetadas pelo reparo de cobertura. Os resultados de pacote/consumidor permanecem vinculados à implementação da DLL e dos XSDs, que não foi alterada nesse reparo.

| Verificação | Resultado efetivo |
| --- | --- |
| Integridade das quatro fontes e comparação HTML/JSON | Quatro SHA-256/tamanhos conferidos; HTML e JSON coincidem em 23/13 valores de origem/documento para débito e 5/13 para crédito. Capturas anteriores preservadas. |
| Diff e verificações documentais | Matriz CSV com 120 linhas e quatro domínios atualizados; 282 links locais em 11 documentos conferidos, sem destino ausente. A checagem de whitespace exclui somente as capturas brutas oficiais, preservadas por `.gitattributes -text` e validadas por hash. |
| Build principal e testes AACBS focados — Debug, execução inicial | Build principal: exit 0, quatro avisos CS0618 preexistentes de NFe, zero erros. Build final dos testes iniciais sem avisos/erros. Runner xUnit v3 `-trait DFe=AACBS`, antes da ampliação da massa negativa: 1.144 aprovados, zero erros/falhas/pulos/não executados. |
| Build e testes AACBS focados — INTEROP, execução inicial | INTEROP_Release: build aprovado, com 11 avisos CS0618 existentes da DLL e quatro xUnit2002 existentes em NFCom/NFSe; zero erros. Runner xUnit v3 `-trait DFe=AACBS`, antes da ampliação da massa negativa: 1.154 aprovados, zero erros/falhas/pulos/não executados. |
| Revalidação após a revisão — duas classes afetadas | `AACBSDominiosArquivosTest` e `AACBSDominiosSchemaTest`: **292 casos Debug e 292 INTEROP aprovados**, zero erros/falhas/pulos/não executados. Builds `--no-restore` passaram, com somente os mesmos avisos preexistentes externos ao AACBS. A ampliação adiciona 18 casos de parser e nove de schema. |
| Checkpoint final e reconferência dos hashes | Dez arquivos com SHA-256/bytes reconferidos após os testes, sem divergência. Projeto da DLL restaurado byte a byte após a versão temporária de pacote. O nupkg rastreado permaneceu idêntico ao original. |
| Pacote oficial/consumidor | DryRun oficial aprovado, versão temporária 20261214.1509.30; pacote offline imutável 20261214.1511.29 gerado em `C:\projetos\NuGetOffline`. Ambos validaram somente os quatro assets netstandard2.0, versões, dependências e hash CIOT. Restores do UniNFe exclusivamente pelo feed local; **506 testes AACBS Debug aprovados**, zero falhas/pulos. Solução compilada em **Debug, Beta e Release**, exit 0. As 21 referências originais foram restauradas e os 11 arquivos externos preexistentes preservados por hash. |
| Revisão independente | A revisão inicial não apontou falha funcional; a revisão posterior encontrou a ausência das nove novas origens exclusivas de débito nos negativos de crédito. O achado foi corrigido e submetido a nova revisão do estado final, conforme ciclo autorizado pelo DEV. |

Na execução integral inicial havia 265 casos novos (12 positivos parametrizados, 162 negativos e 91 de schema), incluídos nos totais históricos acima. Após o reparo há **292 casos nessas duas classes: 12 positivos, 180 negativos e 100 de schema**. Os positivos percorrem todos os códigos atuais nos dois ambientes e nas formas JSON inteira, decimal integral e exponencial. Os negativos fazem uma execução válida anterior e depois incluem item válido antes do inválido, verificando ausência de parcial, limpeza de XML/string/raw/stream/Result, caminho correto, HTTP 200 preservado e nenhuma retentativa. Arquivos independentes e envelope são validados/serializados/desserializados; as propriedades públicas continuam `int`. Os 292 casos representam a revalidação final das classes afetadas, sem serem somados como uma nova execução integral de toda a família.

A primeira regressão encontrou o exemplo publicado `uso/exemplos/retArquivoCreditos.xml` com origem antiga `31`. Ele foi corrigido para `23`, assim como as duas massas de teste. Uma repetição antes do build ainda leu a cópia antiga em `bin`; após o build atualizar o exemplo copiado, a execução final Debug acima passou integralmente. Um aviso xUnit2031 no teste novo também foi corrigido antes das execuções finais; não permanece aviso novo de AACBS.

Comandos da DLL, a partir da raiz e com dependências previamente restauradas:

```powershell
dotnet build "source/.NET Standard/Unimake.Business.DFe/Unimake.Business.DFe.csproj" --no-restore -v:q
dotnet build source/Unimake.DFe.Test/Unimake.DFe.Test.csproj --no-restore -v:q
dotnet source/Unimake.DFe.Test/bin/Debug/net10.0/Unimake.DFe.Test.dll -trait DFe=AACBS -noLogo
dotnet build source/Unimake.DFe.Test/Unimake.DFe.Test.csproj --no-restore -c INTEROP_Release -v:q
dotnet source/Unimake.DFe.Test/bin/INTEROP_Release/net10.0/Unimake.DFe.Test.dll -trait DFe=AACBS -noLogo
```

O pacote foi validado por `source/Packaging/Pack-DFe.ps1 -Mode Offline -StartDate "12/12/2026 00:00:00" -EndDate "14/12/2026 23:59:59"`, primeiro com `-DryRun` e depois sem ele. Esse é o fluxo oficial chamado por `packDFeOffline.bat`; não foi criado caminho alternativo. As release notes vêm dos commits publicados no GitHub e não incluem a correção local ainda sem commit; a prova deste código é o checkpoint e as verificações do pacote/testes. O nupkg rastreado não foi substituído.

## Correção da cobertura após revisão — 14/12/2026

O DEV autorizou analisar os achados, corrigir os coerentes e reaplicar a skill `revisao-ticket` até não restarem problemas concretos no escopo. A lacuna confirmada era a ausência de `24, 25, 26, 27, 28, 29, 33, 34, 56` em `OrigensInvalidas(Creditos)`. O vetor passou a incluir as 18 origens válidas somente em débitos, além dos casos fora do domínio. Com isso, os negativos do parser e dos XSDs independente/envelope cobrem integralmente a separação finita exigida por ARQ-06, incluindo débito com origem `56` aceito e crédito com origem `56` rejeitado.

O reparo de código restringiu-se a `AACBSDominiosContrato.cs`, que contém dados de teste. Parser, XSDs, modelos públicos e as outras nove entradas do checkpoint permaneceram com os mesmos hashes. A referência de estado corrente do README foi atualizada para entrega em revisão, mantendo a distinção entre revisão técnica e aprovação humana. O checkpoint foi atualizado somente para o vetor alterado.

Recompiladas as configurações Debug e INTEROP_Release e executadas somente as duas classes afetadas, ambas com 292 casos aprovados. Como o ajuste não altera a biblioteca nem sua integração, as provas anteriores do pacote e do consumidor foram preservadas; não houve nova geração de pacote, edição do UniNFe ou execução fiscal neste reparo.

```powershell
dotnet build source/Unimake.DFe.Test/Unimake.DFe.Test.csproj --no-restore -v:q
dotnet source/Unimake.DFe.Test/bin/Debug/net10.0/Unimake.DFe.Test.dll -class Unimake.DFe.Test.AACBS.Parsing.AACBSDominiosArquivosTest -class Unimake.DFe.Test.AACBS.Validacao.AACBSDominiosSchemaTest -noLogo
dotnet build source/Unimake.DFe.Test/Unimake.DFe.Test.csproj --no-restore -c INTEROP_Release -v:q
dotnet source/Unimake.DFe.Test/bin/INTEROP_Release/net10.0/Unimake.DFe.Test.dll -class Unimake.DFe.Test.AACBS.Parsing.AACBSDominiosArquivosTest -class Unimake.DFe.Test.AACBS.Validacao.AACBSDominiosSchemaTest -noLogo
```

## Prova do consumidor e preservação do checkout

A validação usou o UniNFe em `3736d5633898d3bbbf48e2f4e61834c238d4be3d`, com dez arquivos modificados e um novo arquivo externo já presentes. As referências de dez projetos clássicos (`.csproj` e `packages.config`) e do `UniNFe.Test.csproj` foram apontadas temporariamente para o pacote offline. Nenhum código funcional do consumidor foi modificado. Depois dos checks, os 21 arquivos de referência voltaram aos bytes originais, incluindo as modificações preexistentes de `NFe.Settings.csproj`; os hashes dos 11 arquivos externos coincidiram com o início. O status Git final do UniNFe é o mesmo status externo inicial.

O [registro do pacote carregado](CONSUMIDOR-PACOTE.json) confirma `AssemblyVersion=2026.12.14.1511`, `ProductVersion=20261214.1511.29+e5fba5ddc1f82ae3fdff88b79e9e9900376d8ad9` e SHA-256 `0DA34FCE4981E8C828BF5FE704F1E78750E7D537DB11402E81D74F2220EB2E37`. Os binários nas saídas Debug/Beta/Release do projeto de testes e na saída do UniNFe coincidiram com a DLL do pacote efetivamente restaurado. A configuração da solução direciona vários projetos clássicos para `bin/Release`; os comandos usaram explicitamente cada configuração da solução. O resultado não usa pacote anterior como prova do código novo.

Comandos do consumidor, com referências temporárias já preparadas e a fonte offline existente:

```powershell
$msbuild = 'C:\Program Files\Microsoft Visual Studio\18\Insiders\MSBuild\Current\Bin\MSBuild.exe'
& $msbuild 'C:\projetos\github\UniNFe\source\uninfe.sln' /t:Restore /p:RestorePackagesConfig=true '/p:RestoreSources=C:\projetos\NuGetOffline' /p:NuGetAudit=false /v:minimal /nologo /m:1
dotnet restore 'C:\projetos\github\UniNFe\source\UniNFe.Test\UniNFe.Test.csproj' --source C:\projetos\NuGetOffline -p:NuGetAudit=false -v:minimal
dotnet test 'C:\projetos\github\UniNFe\source\UniNFe.Test\UniNFe.Test.csproj' --configuration Debug --no-restore --filter 'FullyQualifiedName~UniNFe.Test.AACBS' -v:minimal
& $msbuild 'C:\projetos\github\UniNFe\source\uninfe.sln' /t:Build /p:Configuration=Debug '/p:Platform=Any CPU' /v:minimal /nologo /m:1
& $msbuild 'C:\projetos\github\UniNFe\source\uninfe.sln' /t:Build /p:Configuration=Beta '/p:Platform=Any CPU' /v:minimal /nologo /m:1
& $msbuild 'C:\projetos\github\UniNFe\source\uninfe.sln' /t:Build /p:Configuration=Release '/p:Platform=Any CPU' /v:minimal /nologo /m:1
```

As referências de fonte do UniNFe foram restauradas para a versão oficial anterior. O pacote novo continua somente no feed local; não há publicação no nuget.org nem atualização permanente de consumidor entregue por este incremento. A integração funcional PRR e as demais pendências históricas não são declaradas concluídas por estes testes de pacote. A execução de testes na DLL não substitui a prova do pacote no consumidor, e nenhuma dessas verificações comprova funcionamento real da Receita.

## Pendências e condição de entrega

A pausa operacional de 11/12, PCONT HTTP 403 sem recibo confirmado, RAD-01 indeterminada e demais lacunas reais continuam sem reconciliação. O incremento é offline e não valida habilitação, disponibilidade ou conteúdo de resposta real das APIs. [Pausa](../PAUSA-TESTES-REAIS-2026-12-11/REGISTRO.md) · [RAD-01](../AACBS-005/tentativa-0003/ENTREGA.md)

Incremento entregue para revisão humana, com resultados efetivos registrados. Não há aprovação presumida, sucessora iniciada, commit, push ou publicação no nuget.org. Permanecem pendentes a publicação/adoção oficial do pacote e qualquer validação real autorizada futura; nenhuma repetição fiscal foi liberada por esta entrega.

## Aceite consolidado — 14/12/2026

Estado atual do incremento **AACBS-DOMINIOS: APPROVED**. O DEV aprovou expressamente as entregas concluídas que ainda aguardavam aceite e determinou manter as pendências para tratamento futuro: "se tiver qualquer coisa pendente de aprovação minha, já pode atualizar como aprovado". O [PDCA](../../PDCA.md) registra a transição e a [consolidação aprovada de 14/12](../CONSOLIDACAO-APROVADA-2026-12-14/ENTREGA.md) reúne as entregas e os limites vigentes.

Após a entrega original, os arquivos foram versionados a pedido do DEV no ticket `ID #190572`: `8e175a0c4` registra parser e XSDs, `a1beab1c3` registra testes e `545d65ce8` registra documentação e fontes. Esses commits não alteram os resultados anteriores nem comprovam publicação pública ou adoção permanente do pacote pelo consumidor. Os checkpoints e as provas permanecem vinculados às execuções descritas neste dossiê.

A análise posterior do UniNFe confirmou que ele delega os domínios à DLL; o [prompt de integração](../../PROMPT-DOMINIOS-CONSULTAS-UNINFE.md) prepara a adoção e os testes específicos em tarefa própria. Os cinco exemplos de uso também preservam o XML sem listas locais desses códigos, mantendo compatibilidade funcional. O DEV fará posteriormente a atualização da DLL/pacote no exemplo C#; a conferência da instalação INTEROP/COM atualizada e as melhorias de documentação/cobertura dos exemplos continuam pendentes.

O aceite é da entrega offline concluída. A pausa de testes reais, PCONT HTTP 403 sem recibo confirmado, RAD-01 indeterminada, demais reconciliações e condições de retomada continuam vigentes. Esta aprovação não autoriza chamadas reais, novas emissões, pagamentos ou repetição de tentativa fiscal.
