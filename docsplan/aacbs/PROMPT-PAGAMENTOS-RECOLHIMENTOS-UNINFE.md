# Prompt — completar pagamentos e recolhimentos AACBS no UniNFe

**Nota de 12/12/2026:** este prompt pertence a tarefa separada no UniNFe. O incremento PRR deste checkout não implementa consumidores nem executa os comandos abaixo. Conferir seleção independente de ambiente, contexto de tíquetes e validação com pacote novo em [PENDENCIA-PRR-UNINFE.md](PENDENCIA-PRR-UNINFE.md); testes reais continuam pausados.

Implemente no UniNFe as consultas de pagamentos e recolhimentos da Apuração Assistida da CBS (AACBS), com o fluxo completo por arquivos XML: abertura, consulta de situação, obtenção do link, download, entrega do retorno ao ERP, retomada local, modelos e testes offline.

Repositório de implementação: `C:\projetos\github\UniNFe`.
Solução: `source\uninfe.sln`.
Tarefas AACBS: `source\NFe.Service\AACBS`.
Modelos XML: `exemplos xml\AACBS`.
Testes: `source\UniNFe.Test\AACBS`.

Leia o `AGENTS.md` e as instruções aplicáveis do UniNFe antes de editar. Execute a implementação e a validação autorizadas; não entregue somente um plano ou duas classes sem integração.

## 1. Limites e decisões já aprovadas

- Preserve as alterações locais existentes. Registre o estado inicial com Git e delimite os arquivos e trechos desta tarefa. Não faça reset, limpeza, stash, substituição integral de arquivos modificados ou inclusão de alterações externas na entrega.
- Toda validação deve ser offline, com dados sintéticos, empresas e pastas temporárias e execução simulada. Não faça chamadas reais à Receita, nem mesmo autenticação ou consulta de situação.
- Não leia credenciais, tokens, configurações reais de empresas, arquivos de `.local/aacbs` ou registros da RAD-01. Não inicie o aplicativo, serviço ou monitores com cadastros e pastas operacionais.
- Não emita DARF, faça pagamentos, envie mensagens externas, publique pacotes, faça commit ou push.
- O pacote `Unimake.DFe` já está atualizado. A versão oficial verificada neste checkout é `20261211.1140.10`, inclusive no `UniNFe.Test`, e contém os serviços e a compatibilidade NI 8/14 necessários. Preserve as referências e versões existentes; não gere outro pacote nem atualize dependências como parte desta tarefa.
- Debug, Beta e Release devem continuar consumindo a DLL por NuGet. Não adicione `ProjectReference` nem referência binária direta ao checkout da DLL. O checkout da DLL é somente fonte de consulta nesta tarefa.
- AACBS continua sendo uma integração transversal, configurada em sua aba para qualquer tipo de empresa já suportado. Não crie `TipoAplicativo.AACBS`, outra tela, cadastro ou credencial persistida.
- OAuth continua auxiliar e interno. Não crie um pedido XML de autenticação. O download continua usando a autorização da URL assinada, sem buscar token por iniciativa do UniNFe.
- Somente XML: sem conversão ou retorno TXT, FTP, impressão via UniDANFE, abertura automática de PDF ou pagamento automático.
- O ERP guarda o tíquete e decide quando avançar. Cada arquivo executa uma operação explícita. Não crie polling, espera por horas, scheduler, receptor de webhook, retentativa automática ou encadeamento das quatro etapas.

Este pedido substitui especificamente as exclusões de pagamentos e recolhimentos dos prompts antigos. Preserve as demais decisões e os serviços já existentes. Não edite documentos históricos para apresentar esta integração como já executada.

## 2. Estado atual e resultado esperado

A DLL oferece as duas consultas. O UniNFe ainda as intercepta e rejeita localmente; o download também rejeita suas famílias. Atualizar o NuGet ou criar apenas as tarefas não resolve o fluxo.

Ao final, o UniNFe deve oferecer nove operações por XML:

| Operação no UniNFe | Serviço da DLL em `Unimake.Business.DFe.Servicos.AACBS` | Tratamento |
| --- | --- | --- |
| `TaskAACBSConsultarDebitos` | `ConsultarDebitos` | Preservar |
| `TaskAACBSConsultarCreditos` | `ConsultarCreditos` | Preservar |
| `TaskAACBSConsultarPagamentos` | `ConsultarPagamentos` | Criar e integrar |
| `TaskAACBSConsultarRecolhimentos` | `ConsultarRecolhimentos` | Criar e integrar |
| `TaskAACBSConsultarSituacaoSolicitacao` | `ConsultarSituacaoSolicitacao` | Reutilizar também para os novos tíquetes |
| `TaskAACBSConsultarLinkDownload` | `ConsultarLinkDownload` | Reutilizar também para os novos tíquetes |
| `TaskAACBSBaixarArquivoRetorno` | `BaixarArquivoRetorno` | Ampliar para as duas novas famílias |
| `TaskAACBSGerarDarfAdquirente` | `GerarDarfAdquirente` | Preservar o fluxo assíncrono RAD |
| `TaskAACBSGerarDarfContribuinte` | `GerarDarfContribuinte` | Preservar o fluxo assíncrono PCONT |

Serão seis famílias de download: `DEBITOS`, `CREDITOS`, `PAGAMENTOS`, `RECOLHIMENTOS`, `DARF_ADQUIRENTE` e `DARF_CONTRIBUINTE`. Não crie serviços separados de situação, link e download para cada família. `RetArquivoPagamentos` e `RetArquivoRecolhimentos` são modelos de resultado, não novos endpoints.

Consultar pagamentos e recolhimentos apenas consulta dados: não confundir essas operações com executar um pagamento ou emitir DARF.

## 3. Fontes e divisão de responsabilidades

Analise o fluxo AACBS já implementado no UniNFe, principalmente:

- `source/NFe.Service/AACBS/TaskAACBSConsultarDebitos.cs` e `TaskAACBSConsultarCreditos.cs`;
- `TaskAACBSConsultarSituacaoSolicitacao.cs`, `TaskAACBSConsultarLinkDownload.cs` e `TaskAACBSBaixarArquivoRetorno.cs`;
- `TaskAACBS.cs`, `AACBSTentativa.cs` e `AACBSRetornos.cs`;
- `source/NFe.Components/Enums.cs`, `Propriedade.cs` e `AACBSArquivos.cs`;
- `source/NFe.Service/Processar.cs` e `NFe.Service.csproj`;
- `source/NFe.Threadings/FileSystemWatcher.cs`, `ThreadControl.cs` e `ThreadControlEvents.cs`;
- os testes de `source/UniNFe.Test/AACBS`, os modelos e a documentação já existentes.

Use como referência de leitura a DLL em:

`C:\projetos\github\Unimake.DFe\source\.NET Standard\Unimake.Business.DFe`

Consulte `Servicos/AACBS`, `Xml/AACBS`, `Xml/Schemas/AACBS`, os validadores e as configurações dos serviços. Os exemplos de contrato também estão em:

`C:\projetos\github\Unimake.DFe\docsplan\aacbs\uso\exemplos`

Há exemplos `consultarPagamentos.xml`, `consultarRecolhimentos.xml`, seus recibos e os arquivos `retArquivoPagamentos.xml` e `retArquivoRecolhimentos.xml`. Reaproveite sua estrutura, conferindo-a com o pacote efetivamente restaurado.

Namespace dos modelos: `Unimake.Business.DFe.Xml.AACBS`.
Namespace XML: `http://www.unimake.com.br/dfe/aacbs`.
Versão dos XMLs internos: `1.00`.

A DLL cuida de OAuth, cache, transporte, JSON, parsing, validação fiscal e conversão para XML. O UniNFe identifica o pedido, usa a configuração da empresa, executa o serviço e entrega o XML ao ERP. Não duplique rotas CBS, `HttpClient`, Basic, parsers JSON, schemas ou regras fiscais no UniNFe.

## 4. Novas tarefas, classificação e encaminhamento

Crie as tarefas seguindo as aberturas de débitos e créditos:

| Nova tarefa | Enum do UniNFe e enum `Servico` da DLL | Raiz do pedido | Raiz do retorno |
| --- | --- | --- | --- |
| `TaskAACBSConsultarPagamentos` | `AACBSConsultarPagamentos` | `consultarPagamentos` | `retConsultarPagamentos` |
| `TaskAACBSConsultarRecolhimentos` | `AACBSConsultarRecolhimentos` | `consultarRecolhimentos` | `retConsultarRecolhimentos` |

As tarefas devem herdar de `TaskAACBS`, instanciar o serviço correspondente da DLL com XML e `Configuracao` e passar `abertura: true` à base. Apesar de o nome começar com Consultar, essas operações abrem solicitações remotas e precisam da proteção de abertura existente.

Faça os registros coordenados:

1. Acrescente os dois serviços ao final de `Servicos`, em `NFe.Components/Enums.cs`, preservando todos os valores numéricos preexistentes.
2. Acrescente os dois valores de `Propriedade.TipoEnvio` e registre as extensões com o helper `ExtensaoAACBS`. Preserve os valores anteriores do enum.
3. Inclua as operações no mapa de `AACBSArquivos`. Remova somente pagamentos e recolhimentos da lista de exclusões explícitas. Autenticação por XML e operações desconhecidas continuam rejeitadas localmente.
4. Amplie `CriarTarefaAACBS` em `Processar.cs`, compartilhada com processamento e reconciliação. Confira `TentarClassificarAACBS`, `ProcessarAACBS` e `ReconciliarPedidoAACBS`.
5. Inclua os novos arquivos com `Compile Include` no `NFe.Service.csproj` clássico. Não regrave referências ou versões externas.
6. Confira o caminho real do monitor, da reivindicação para `Temp`, do worker e da identificação de retornos. Amplie os catálogos centrais; altere o monitor somente se houver necessidade demonstrada. Não crie outra fila ou monitor.

Use os retornos próprios de AACBS. Não acrescente casos indiscriminadamente ao processamento fiscal ou ao `GravaErroERP` legado quando o fluxo AACBS já resolver o contrato.

Contrato de nomes, com identificador livre do ERP:

| Operação | Pedido | Retorno normal | Erro local |
| --- | --- | --- | --- |
| Pagamentos | `<id>-ped-aacbs-consultar-pagamentos.xml` | `<id>-ret-ped-aacbs-consultar-pagamentos.xml` | `<id>-ret-ped-aacbs-consultar-pagamentos.err` |
| Recolhimentos | `<id>-ped-aacbs-consultar-recolhimentos.xml` | `<id>-ret-ped-aacbs-consultar-recolhimentos.xml` | `<id>-ret-ped-aacbs-consultar-recolhimentos.err` |

Situação, link e download mantêm seus sufixos compartilhados atuais. Preserve identificadores com hífens e termos como `-ped`, `-env` e `-ret`, sem truncar ou confundir pedidos com os próprios retornos.

## 5. Fluxo completo e integridade da retomada

Para cada nova família, implemente e teste:

1. O ERP grava o pedido de abertura na pasta de envio da empresa.
2. O UniNFe valida o pedido e a configuração, executa a abertura e grava o recibo em Retorno. O recibo contém `tiqueteSolicitacao` e a estimativa `tEASegundos`, conforme o contrato da DLL; não contém ainda os dados da apuração.
3. O ERP guarda o tíquete e envia o pedido de situação quando decidir. Respeite os estados do contrato; não transforme pendência em falha nem prossiga automaticamente.
4. Quando a solicitação estiver concluída, o ERP pede o link com o mesmo tíquete.
5. O ERP envia o pedido de download com a família correta, a mesma base de CNPJ, o tíquete e a URL completa. O UniNFe entrega o envelope XML final ao ERP.

Reaproveite o lock, o registro durável e a identidade das tentativas existentes em `AACBSTentativa`. A abertura deve registrar seu início antes da execução remota. Duplicidade, reinício, timeout, falha ao gravar o retorno ou resultado indeterminado não podem provocar outro POST de abertura automaticamente.

Preserve a recuperação de `.tentativa`, `.entrega`, cópia local e XML já publicado. A identidade deve continuar isolando empresa/contexto e nome completo do pedido. Recuperar um desfecho local não executa novamente o serviço.

Não aplique por conveniência as exceções específicas de `EhAberturaDarf` às novas consultas. Siga o padrão das aberturas de débitos/créditos e mantenha as proteções particulares de RAD/PCONT.

Preserve a publicação atômica, os destinos capturados para a empresa da tentativa, a movimentação do pedido e a sanitização de `.err`. Mantenha status OAuth separado do HTTP fiscal, `CodigoOAuth` sanitizado e a indicação de resultado indeterminado quando aplicável. Não classifique todo HTTP 400 como credencial inválida.

## 6. Download, família, tíquete e NI

Amplie o seletor de família de `TaskAACBS`:

| `tipoConsulta` do pedido | Ramo dentro de `retBaixarArquivoRetorno` |
| --- | --- |
| `PAGAMENTOS` | `retArquivoPagamentos` |
| `RECOLHIMENTOS` | `retArquivoRecolhimentos` |

Confira todos os caminhos de entrega e recuperação, especialmente `IdentificarDownload`, `ReferenciaDownloadRecuperada`, `ConferirEnvelope`, leitura da cópia local e retomada de `.entrega`.

O envelope precisa corresponder à família solicitada, com raiz, namespace e versão esperados. Garanta também a correspondência exata do tíquete nos dois novos ramos, inclusive quando a resposta vier do registro ou XML local. Não aceite um arquivo válido de outra solicitação ou família como resposta deste pedido. Se generalizar a referência hoje chamada `TiqueteDarf`, faça uma alteração pequena e preserve o comportamento anterior de DARF e a política existente de recuperação legada de débitos/créditos.

Não substitua as validações da DLL: o CNPJ-base dos pedidos de abertura e download continua sendo uma string de exatamente oito dígitos ASCII. O `ni` dos arquivos de retorno de pagamentos e recolhimentos admite oito ou 14 dígitos, com a mesma raiz do pedido. Preserve integralmente o valor recebido, inclusive zeros iniciais. Não converta em número, trunque para oito dígitos, complete com zeros ou substitua pelo CNPJ do pedido. Essa aceitação é compatibilidade da DLL com o retorno observado da Receita, não autorização para ampliar o campo de envio.

Preserve `niConsumidor`, tíquete, datas, decimais, grupos e registros retornados. Apuração vazia é um resultado possível e não deve gerar `.err` somente por estar vazia.

Nos arquivos de pagamentos e recolhimentos, a apuração é agrupada por `dataArrecadacao`, com registros em `apuracao/item/pagamentos/item` nas duas famílias. Não copie o agrupamento de débitos/créditos por período de apuração. Use os modelos e XSDs da DLL para as regras condicionais de RAD/PCONT, identificação de adquirente/contribuinte/fornecedor e composição. Preserve `numeroDARF` como texto, datas civis ou instantes com fuso conforme o campo e valores decimais; não recalcule totais recebidos nem imponha igualdade com uma soma que o contrato não exija.

Preserve a URL assinada completa, inclusive comprimento acima de 255 caracteres, query e escapes. Não decodifique/reencode arbitrariamente e não registre a URL em logs. `urlAssinadaExpiraEm` continua opcional; quando vier no retorno do link, deve poder ser copiada ao pedido. Expiração conhecida já vencida não deve causar nova abertura nem renovação automática.

## 7. Modelos XML de envio e retorno

Crie dois ciclos completos em `C:\projetos\github\UniNFe\exemplos xml\AACBS`. Os pedidos ficam na raiz; os retornos correspondentes, em `Retornos`.

| Família | Arquivos de envio a criar |
| --- | --- |
| Pagamentos | `pagamentos-0001-ped-aacbs-consultar-pagamentos.xml` |
| Pagamentos | `pagamentos-0002-ped-aacbs-consultar-situacao-solicitacao.xml` |
| Pagamentos | `pagamentos-0003-ped-aacbs-consultar-link-download.xml` |
| Pagamentos | `pagamentos-0004-ped-aacbs-baixar-arquivo.xml` |
| Recolhimentos | `recolhimentos-0001-ped-aacbs-consultar-recolhimentos.xml` |
| Recolhimentos | `recolhimentos-0002-ped-aacbs-consultar-situacao-solicitacao.xml` |
| Recolhimentos | `recolhimentos-0003-ped-aacbs-consultar-link-download.xml` |
| Recolhimentos | `recolhimentos-0004-ped-aacbs-baixar-arquivo.xml` |

Crie os oito XMLs de retorno, mantendo os mesmos identificadores e substituindo `-ped-` por `-ret-ped-`. O retorno da etapa `0004` é o envelope `retBaixarArquivoRetorno` com o ramo da família; não entregue somente o ramo isolado como se fosse o retorno do serviço.

São 16 novos XMLs obrigatórios: oito pedidos e oito retornos. A base conferida tinha 18 pedidos e 18 retornos; mantendo-a, o conjunto passa a 26 pedidos e 26 retornos. Confira novamente o checkout e preserve modelos externos acrescentados depois dessa análise.

Requisitos dos modelos:

- XML em UTF-8, namespace e versão corretos e estrutura validada pelo pacote instalado.
- Somente dados sintéticos; use domínios `example.com`, não credenciais, documentos ou URLs reais.
- Tíquete distinto por família e coerente nas quatro etapas, mesma base de CNPJ e mesma URL/expiração entre link e pedido de download.
- Retornos finais com registros sintéticos válidos, para demonstrar a leitura dos grupos, e exemplos de `ni` completo com zeros iniciais. Cubra também o NI de oito dígitos e a apuração vazia nos testes.
- Preservação de query e escapes; `&` deve aparecer como `&amp;` no XML, mantendo o valor correto após leitura.
- Comentário nos dois pedidos de download: `urlAssinadaExpiraEm` é opcional, mas, quando informada em `retConsultarLinkDownload`, é recomendado copiar o mesmo valor para o pedido de baixa.
- Não adicione campos de filtro, período ou opção de pagamento que não existam no contrato dessas consultas.

Atualize `exemplos xml/AACBS/README.md` para seis ciclos e nove serviços. Explique as etapas, os nomes dos arquivos, NI 8/14 no retorno e CNPJ-base 8 no envio, sem sugerir emissão ou pagamento nessa consulta.

## 8. Testes offline obrigatórios

Reaproveite `AACBSTestFixture`, a coleção `AACBS Serial`, `TaskAACBS.ExecutarServico`, as fixtures de monitoramento, as configurações sintéticas e as pastas temporárias. Restaure delegates e estado global ao finalizar. Não use configurações reais ou transporte de rede. Não simule somente o resultado final sem exercitar classificação, despacho e publicação.

Revise pelo menos estes pontos existentes, adequando o código efetivamente encontrado:

| Arquivo/teste | Ajuste necessário |
| --- | --- |
| `AACBSModelosTests.Pedidos` | Incluir as duas aberturas e as três continuações de cada nova família |
| `AACBSModelosTests.SeteOperacoesESeusModelosTemContratoAACBS` | Atualizar nome e asserções para nove operações e catálogo completo |
| `ModelosReconstroemOFluxoDoTiqueteEArquivoFiscal` | Incluir as duas famílias, NI e seus ramos finais |
| `AACBSProcessamentoTests.Operacoes` | Incluir aberturas e downloads P/R no percurso real de `Processar` |
| `FalhaNaFronteiraDaDllRetornaErroLocalSemDadosSensiveis` | Incluir P/R entre as aberturas ao verificar resultado indeterminado |
| `AACBSRejeicaoERetomadaTests.OperacoesIndisponiveisSaoRejeitadasLocalmente` | Remover somente P/R dos casos indisponíveis; preservar autenticação por XML e operações desconhecidas |
| `DownloadRejeitaFamiliasForaDoContrato` | Remover somente P/R dos casos proibidos e acrescentar testes positivos |
| Helper `ModeloAbertura` | Mapear P/R explicitamente; não deixar essas famílias caírem no XML padrão de débitos |
| `AACBSRejeicaoERetomadaTests.IntegridadeDasAberturas` | Ampliar os dados das teorias de integridade, timeout, publicação e retorno indisponível com os pedidos corretos de P/R |
| `AACBSClassificacaoArquivosTests` | Novos serviços, extensões, raízes, retornos, IDs e rejeição TXT |
| `AACBSMonitoramentoTests` | Novas operações no caminho monitorado, `Temp`, exclusão mútua e reconciliação |
| `AACBSContextoRetornoTests` | Publicação, recuperação, isolamento por empresa e família/tíquete corretos |
| `AACBSCompatibilidadeNiPacoteTests` | Preservar e complementar, se necessário, sem confundir teste isolado do modelo com integração do dispatcher |

Para ambas as famílias, cubra com testes significativos:

1. Abertura, situação, link e download passando por `Processar`, com XML normal no nome correto e nenhum `.err` indevido. Use respostas compatíveis com os modelos do pacote.
2. Ciclo completo independente para pagamentos e recolhimentos, um serviço por arquivo, sem chamadas adicionais ou avanço automático. Conte as execuções simuladas de cada etapa.
3. Classificação por sufixo e conteúdo, raiz/namespace/versão incompatíveis, CNPJ do envio inválido ou de outra matriz, integração desabilitada, origem incorreta e pedido TXT: rejeição antes da execução.
4. Retorno vazio e preenchido, datas e decimais preservados e `ni` de oito/14 dígitos com zeros iniciais no XML entregue e no objeto desserializado.
5. Validação dos modelos de envio, recibos, arquivos individuais e envelopes pelos XSDs do pacote, com serialização/desserialização. O XSD verifica formato e estrutura; a correspondência entre a raiz do NI e o pedido é validação fiscal da DLL. Não recrie essa regra no UniNFe nem apresente o executor simulado como prova dela. Use a validação local pública do pacote quando aplicável e disponível, mantendo no dispatcher a prova de preservação dos valores válidos. Registre o alcance de cada teste.
6. Famílias cruzadas, ramo ausente ou incompatível, múltiplos ramos, tíquete diferente e XML local de outra solicitação: rejeitar sem publicar como sucesso. Cobrir resposta nova e recuperação do registro/cópia local. A existência de um ramo com o namespace correto, isoladamente, não prova que o envelope pertence à operação.
7. URL longa, query/escapes preservados, expiração presente e ausente e expiração conhecida vencida, sem reabertura ou renovação automática.
8. Duplicidade do identificador, concorrência, reinício, resultado indeterminado, registro ilegível/adulterado e falha de publicação/movimentação: não repetir a abertura. Recuperar retorno conhecido sem nova execução.
9. Erros HTTP, transporte, contrato e autenticação auxiliar, com diagnóstico sanitizado e status OAuth separado do fiscal. Sem segredo, token, URL assinada ou resposta bruta em `.err` e logs.
10. Funcionamento com os tipos de empresa já suportados, empresa dona da pasta, troca de configuração durante a tentativa, proxy e coexistência com os demais serviços. Exercite o watcher e o dispatcher, incluindo reinício e recuperação quando a pasta de retorno voltar. AACBS não deve solicitar certificado nem bloquear a fila fiscal que aguarda A3. Reaproveite a parametrização existente, evitando cópias de testes equivalentes e condições que confundam todas as famílias diferentes de débitos com DARF.
11. Regressão de débitos, créditos, RAD e PCONT, preservando os contratos e as proteções anteriores. Não ampliar a tarefa para reimplementar essas quatro famílias.

Teste com transporte simulado não comprova disponibilidade operacional da Receita. Não apresente os testes do delegate como prova de OAuth real ou de correção dos HTTP 404 históricos.

## 9. Compilação, execução e evidências

O `UniNFe.Test` usa xUnit v2 e `net481`. Não copie o runner xUnit v3 da solução da DLL. Use a suíte AACBS focada e os builds Debug, Beta e Release, sem rodar toda a suíte por padrão.

Comandos de referência, a partir da raiz do UniNFe:

```powershell
dotnet test source/UniNFe.Test/UniNFe.Test.csproj -c Debug --no-restore --filter "FullyQualifiedName~UniNFe.Test.AACBS"
dotnet build source/uninfe.sln -c Debug --no-restore
dotnet build source/uninfe.sln -c Beta --no-restore
dotnet build source/uninfe.sln -c Release --no-restore
```

Use o MSBuild do Visual Studio se necessário para os projetos clássicos e seus recursos WinForms. Se precisar restaurar, use exclusivamente cache ou fontes locais, sem fallback para rede, e mantenha a versão exata; não transforme uma falha de restauração em atualização de dependências. Uma limitação de ferramenta deve ser relatada com precisão.

Execute os builds sequencialmente: há projetos com saída compartilhada em `bin/Release`. Um único executor deve controlar builds e testes para não sobrescrever os binários de outra configuração. Confira que o pacote esperado foi realmente carregado nos testes.

Registre comandos, contagem de testes, resultados e limitações em evidências simples. Logs e TRX devem ficar em pasta temporária ou ignorada conforme o padrão do projeto; não versionar binários, pacotes, segredos ou grandes logs.

## 10. Documentação do UniNFe

Use a skill `.agents/skills/uninfe-documentacao/SKILL.md` do UniNFe e suas referências aplicáveis. Documente somente o comportamento implementado e comprovado offline.

- Atualize `docs/servicos/aacbs/consulta-debitos-creditos.md`, preservando seu caminho e a âncora `configuracao-da-empresa`, para apresentar as nove operações e as seis famílias. Atualize as listas fechadas que hoje omitem pagamentos/recolhimentos.
- Crie `docs/servicos/aacbs/consultar-pagamentos.md` e `consultar-recolhimentos.md`, seguindo o padrão local: finalidade, configuração, arquivos, XMLs, recibo/tíquete, continuidade, retorno e falhas.
- Amplie as páginas `consultar-situacao-solicitacao.md`, `consultar-link-download.md` e `baixar-arquivo-retorno.md`, incluindo os novos ramos, a correspondência do tíquete e NI 8/14 nos retornos.
- Revise a descrição da aba AACBS em `docs/configuracao/telas-cadastros-configuracoes.md` somente onde o escopo descrito precisar mudar; não invente controles nem alterações de UI.
- Atualize o README dos modelos, `docs/index.md`, `docs/_catalogo-documentacao.md` e os links necessários. Procure outras afirmações atuais que limitem a integração a sete operações/quatro famílias.
- Regenere os índices pelo fluxo oficial: `node viewer/build-docs-index.js`, a partir de `docs`, incluindo os artefatos gerados necessários.

Preserve o histórico e os limites reais. Esta implementação não comprova que a Receita já resolveu HTTP 404 de pagamentos/recolhimentos, não reconcilia a RAD-01 e não autoriza emissão ou pagamento.

## 11. Organização e entrega

Se usar agentes, divida responsabilidades por arquivos: integração/fluxo, testes e modelos/documentação. Coordene os catálogos e fixtures compartilhados; não permita edição concorrente do mesmo arquivo. Use um único executor para builds/testes. Ajuste o esforço das tarefas sem reduzir os critérios de qualidade.

Ao finalizar, entregue:

1. Resumo das duas consultas integradas e do fluxo de quatro etapas.
2. Nomes exatos das nove operações, dos seis ramos de download e dos novos sufixos de pedido/retorno/erro.
3. Relação dos arquivos alterados e dos 16 novos modelos XML, com links para os dois ciclos completos.
4. Testes e builds executados, contagens, resultados e limitações comprovadas.
5. Explicação breve das proteções de retomada, família/tíquete, NI 8/14 e preservação do diagnóstico OAuth.
6. Conferência final do diff e confirmação de preservação das alterações locais externas.
7. Confirmação de que não houve chamadas reais, leitura de credenciais reais, emissão, pagamento, publicação, commit ou push.

Conclua toda a implementação e validação offline autorizadas. Não pare após criar as tarefas sem integrar classificação, dispatcher, download, recuperação, modelos, documentação e testes.
