# Compatibilidade NI 8/14 em pagamentos e recolhimentos — 11/12/2026

Estado na entrega original: entregue com validação offline concluída na DLL e no consumidor. Correção autorizada pelo DEV neste chat, a partir do relato de falha em `$.ni` na versão 20261209.1911.36. Não é uma alteração publicada do contrato oficial nem prova real executada pela equipe nesta correção.

## Escopo e propriedade

O pedido limita a tolerância ao `ni` da raiz dos arquivos de retorno de pagamentos e recolhimentos. O CNPJ-base dos envios continua com oito dígitos. Reutilizar a validação de raiz e de dígitos ASCII de débitos/créditos, preservando o texto integral recebido, os tipos públicos, COM e a versão XML 1.00.

| Responsável | Modelo/esforço | Propriedade |
|---|---|---|
| Orquestrador | Herdados da sessão | Parser, dois XSDs, summaries dos modelos, auditoria de impacto, integração, execução única dos checks e esta evidência |
| `ni_pagrec_testes` | `gpt-6.2-sol` / `high` | Testes e recursos sintéticos em `source/Unimake.DFe.Test/AACBS`; sem execução de builds |
| `ni_pagrec_docs` | `gpt-6.2-sol` / `medium` | Contratos, guia, exemplos documentais e notas históricas pertinentes; sem editar esta evidência |
| `ni_pagrec_revisao` | `gpt-6.2-astra` / `high` | Leitura do diff final e verificação da cobertura, sem alterações |
| `ni_pagrec_uninfe_preparo` | `gpt-6.2-sol` / `medium` | Preparo somente leitura; após a autorização específica, atualização local e execução única do consumidor com o pacote novo |

## Verificação e limites

Somente dados sintéticos e transporte simulado. Não acessar credenciais, tokens, tíquetes reais ou ledger da RAD-01. Sem chamadas fiscais, emissão, pagamento, commit, push Git ou publicação no nuget.org. O DEV autorizou adicionalmente: "Incluir pacote offline e validação local do UniNFe". Essa autorização permite o fluxo oficial para o feed local e as referências temporárias do consumidor, sem publicação pública.

## Auditoria estrutural anterior à implementação

Base Git: `7df6995eea4599737ab473916edab73ad00bcd44`; checkout sem alterações pendentes no início. Entradas: os dois XSDs de retorno e o envelope indicados no pedido, e a pasta de classes `source/.NET Standard/Unimake.Business.DFe/Xml/AACBS`, já fornecida neste chat. Raiz de schemas: `source/.NET Standard/Unimake.Business.DFe/Xml/Schemas/AACBS`.

Alteração de dois componentes preexistentes: `/retArquivoPagamentos/ni` e `/retArquivoRecolhimentos/ni`, namespace `http://www.unimake.com.br/dfe/aacbs`, versão `1.00`. São o segundo elemento obrigatório da sequência, correspondentes a `RetArquivoPagamentos.Ni` e `RetArquivoRecolhimentos.Ni`, ambos `string` com `[XmlElement("ni", Order = 1)]`. Troca local de `Identificacao8` por união anônima de `Identificacao8` e `Identificacao14`; sem inserção, remoção, renomeação, mudança de ordem/cardinalidade ou tipo CLR. Somente summaries foram ajustados nos modelos.

O [grafo local](GRAFO-XSD.csv) resolve as dependências por arquivo e namespace. `tiposComuns_v1.00.xsd` fornece os dois tipos, os dois arquivos fornecem os tipos de retorno e `retBaixarArquivoRetorno_v1.00.xsd` os inclui diretamente na escolha do envelope. Os três fechamentos compilaram antes da alteração, com todas as localizações de schema verificadas como arquivos dentro da raiz local, sem busca remota. O envelope e os tipos globais não precisam edição.

A busca no checkout encontrou os modelos, os parsers, os registros centrais de validação, os recursos embutidos e os testes de parsing/serialização. Os nomes dos recursos, registros de configuração, classes do envelope e identificadores COM permanecem os mesmos. Não há enum novo, conversão numérica ou alteração nos envios. Os parsers passam a usar a mesma opção de `CabecalhoArquivo` já empregada em créditos, que valida exclusivamente dígitos ASCII e compara ordinalmente a raiz antes de devolver o objeto. As massas de oito dígitos continuam válidas.

Após a edição, os mesmos três fechamentos de schemas compilaram novamente. A comparação XML antes/depois, removendo apenas o nó `ni` de cada sequência raiz, produziu estruturas idênticas. `retBaixarArquivoRetorno_v1.00.xsd`, `tiposComuns_v1.00.xsd` e os schemas de envio não foram alterados.

## Resultado dos testes da DLL

SDK observado: `11.0.101`. Biblioteca `netstandard2.0`, C# 7.3, projeto de testes `net10.0`. Builds e runner xUnit v3 executados sem restore para os checks da DLL. Cada classe foi selecionada por `-class`, com `dotnet source/Unimake.DFe.Test/bin/<configuracao>/net10.0/Unimake.DFe.Test.dll`; nenhuma suíte fiscal externa foi executada.

| Classe | Debug | INTEROP_Release |
|---|---:|---:|
| `AACBSArquivosConsultasTest` | 125 | 125 |
| `AACBSArquivoDebitosTest` | 40 | 40 |
| `AACBSSerializacaoTest` | 115 | 115 |
| `AACBSLimitesContratoTest` | 99 | 101 |
| `AACBSFluxoConsultasTest` | 21 | 26 |
| Total dos filtros | **400** | **407** |

Todos os resultados tiveram zero erros, falhas, pulos ou casos não executados. Os builds da biblioteca e dos testes passaram nas duas configurações. Há avisos preexistentes `CS0618` em `Xml/NFe/EnviNFe.cs` e analisadores xUnit de outros documentos; não foram tratados neste delta. O build direto fora da solução também informa `*Undefined*Build.bat` em um pós-build com `IgnoreExitCode=true`; a compilação concluiu com exit code zero. O empacotamento oficial fornece `SolutionDir` e usa o pós-build existente, sem registro COM.

Os testes cobrem 8/14 com zeros iniciais, apuração vazia/preenchida, XML individual/envelope e objetos `Result`, round-trip, rejeição de NI de outra raiz, comprimentos/caracteres inválidos, números JSON, `null`, ausência, booleano, objeto e array. Preservam os limites de `niConsumidor`, tíquete, família, demais identificadores e pedidos com base de oito dígitos. Os casos preexistentes de débitos/créditos permanecem na regressão. A matriz antiga que rejeitava NI14 nas duas famílias foi substituída pela regra autorizada, mantendo as demais asserções.

A revisão independente não encontrou defeito de produção. Pediu casos explícitos de booleano/objeto/array; os seis casos foram acrescentados e a classe afetada passou novamente em Debug e INTEROP. Os demais quatro filtros não foram repetidos porque código e dependências permaneceram idênticos. O [checkpoint final](CHECKPOINT-VALIDADO.csv) identifica 99 arquivos de serviço, XML, schemas e testes, conferidos sem divergência após a execução.

## Fontes oficiais e documentação

As páginas de [pagamentos, revisão 1.4 de 09/12](https://docs.receitafederal.gov.br/apuracao-cbs/pagamentos.html) e [recolhimentos, mesma revisão](https://docs.receitafederal.gov.br/apuracao-cbs/recolhimentos.html) continuam especificando `cnpj` de envio e `ni` de retorno com oito dígitos. Os JSON Schemas de [pagamento](https://docs.receitafederal.gov.br/apuracao-cbs/schemas/pagamento-retorno.schema.json) e [recolhimento](https://docs.receitafederal.gov.br/apuracao-cbs/schemas/recolhimento-retorno.schema.json) mantêm `ni` como string com pattern de oito dígitos. Foram consultadas somente essas fontes técnicas públicas; não foi consumida API fiscal.

O [contrato vigente](../../contratos/CONSULTAS.md), a matriz de campos, o fluxo de acesso, a especificação, o guia e os requisitos distinguem esse desvio de compatibilidade da Unimake.DFe de uma alteração oficial da Receita. A [auditoria de créditos de novembro](../AACBS-005/tentativa-0001/AUDITORIA-NI-CREDITOS.md) recebeu apenas nota de contexto posterior; resultados e checkpoints antigos foram preservados. Os exemplos sintéticos com NI8 continuam válidos.

## Pacote offline e consumidor

O fluxo oficial `source/Packaging/Pack-DFe.ps1 -Mode Offline -StartDate '09/12/2026 00:00:00' -EndDate '11/12/2026 23:59:59'` gerou e validou o pacote **20261211.1031.50**, assembly **2026.12.11.1031**, no feed `C:\projetos\NuGetOffline`. O script verificou conteúdo, dependências, hashes e assets exclusivamente em `lib/netstandard2.0`, incluindo `GeradorCIOTShared.dll`. Consultas de metadados públicos de release notes fazem parte desse fluxo; não são chamadas fiscais. Nenhum pacote foi enviado ao nuget.org.

O projeto rastreado da DLL foi restaurado byte a byte após confirmar que o fluxo alterara somente `AssemblyVersion`/`FileVersion`; o pacote local imutável continua com sua própria versão. Não houve substituição do pacote rastreado de distribuição. Os logs detalhados estão na pasta ignorada `.local/aacbs-exemplos-ni-pagrec/validacao-2026-12-11`.

O UniNFe passou a referenciar localmente essa versão exata em 21 manifestos: dez pares `.csproj`/`packages.config` e o `PackageReference` de `UniNFe.Test`. Seu checkout estava limpo antes da alteração; os conteúdos originais foram guardados por byte/hash na pasta local de logs. As referências offline não devem ser commitadas antes de a versão existir no nuget.org.

| Check do consumidor | Resultado |
|---|---|
| Restore somente por feed/cache locais | Aprovado. O restore SDK atende o `PackageReference`; o MSBuild do Visual Studio materializou também os `packages.config`. `NuGet.Config` temporário, sem alteração de configuração versionada |
| Solução UniNFe Debug, Beta e Release | Aprovadas, zero avisos e erros em cada configuração |
| Testes `FullyQualifiedName~UniNFe.Test.AACBS`, Debug/net481 | **351 aprovados**, zero falhas ou ignorados |
| Casos novos do pacote | **6 aprovados**: quatro para NI8/14 nos arquivos/envelopes de pagamentos e recolhimentos, dois para pedido aceitar oito e rejeitar 14 |
| Identidade efetivamente restaurada/carregada | `Unimake.DFe/20261211.1031.50` em `project.assets.json`, assembly `2026.12.11.1031`, ProductVersion `20261211.1031.50+7df6995eea4599737ab473916edab73ad00bcd44` |
| SHA-256 dos binários | Coincidente entre os assets da nupkg, os caches e as saídas do consumidor nas três configurações. Valores completos no [registro de verificação](VERIFICACAO.json) |

O novo teste local `C:\projetos\github\UniNFe\source\UniNFe.Test\AACBS\AACBSCompatibilidadeNiPacoteTests.cs` usa as classes públicas, serialização e XSDs do pacote, com XMLs sintéticos. Essa prova é separada dos testes de tarefas do consumidor, cujo executor é simulado. O parsing JSON e a correlação de raiz/tíquete são comprovados nos testes da DLL. Pagamentos/recolhimentos continuam fora das operações aceitas pelo ERP legado; não foi ampliado seu escopo funcional.

## Arquivos e limites da entrega

- Produção: `Servicos/AACBS/RespostaAACBS.Arquivos.cs`, `Xml/AACBS/RetArquivoPagamentos.cs`, `RetArquivoRecolhimentos.cs` e os dois XSDs de retorno. Somente os dois mapeamentos, os summaries e o tipo local de `ni` foram modificados.
- Testes: `AACBSArquivosConsultasTest`, `AACBSSerializacaoTest`, `AACBSLimitesContratoTest` e seu helper `AACBSFixture`. Não foi alterada infraestrutura compartilhada de transporte.
- Documentação: contrato/matriz de consultas, acesso e fluxo, especificação, requisitos, guia de uso e índice AACBS. A nota na auditoria antiga de créditos não substitui seus resultados históricos.
- Sem mudança: versão XML, enums, tipos CLR e COM, envelope `RetBaixarArquivoRetorno`, registros de configuração/validação, recursos embutidos e todos os schemas de envio. O consumo transitivo dos dois tipos do envelope foi validado pelos testes.

Não foi necessário teste real, modificação de credenciais, emissão de DARF, pagamento, alteração da RAD-01, commit, push Git ou publicação pública. O relato de NI14 não reconcilia os HTTP 404 históricos nem autoriza repetir aberturas ambíguas. Os documentos e a [verificação final](VERIFICACAO.json) registram somente as provas executadas, com o consumidor usando o pacote local novo.

## Aceite consolidado — 14/12/2026

Estado atual deste complemento: **APPROVED**. O DEV aprovou expressamente as entregas concluídas que ainda aguardavam aceite e determinou manter as pendências para tratamento futuro: "se tiver qualquer coisa pendente de aprovação minha, já pode atualizar como aprovado". O [PDCA](../../PDCA.md) registra essa autoridade e a [consolidação aprovada de 14/12](../CONSOLIDACAO-APROVADA-2026-12-14/ENTREGA.md) reúne as entregas e os limites vigentes.

O aceite é da correção e das provas offline já registradas; não modifica resultados, checkpoints ou fontes desta entrega, não comprova consumo real nem reconcilia RAD-01, PCONT HTTP 403 ou as demais pendências operacionais. A pausa dos testes reais permanece vigente, sem nova emissão ou pagamento autorizados.

A atualização da DLL/pacote no exemplo C# será feita posteriormente pelo DEV. Uma instalação INTEROP/COM atualizada ainda precisa ser conferida no ambiente consumidor; esta aprovação não declara sua realização.
