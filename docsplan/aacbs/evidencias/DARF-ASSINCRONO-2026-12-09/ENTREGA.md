# Entrega offline — DARF RAD e PCONT assíncronos

Estado: **APPROVED — aceite explícito do DEV em 09/12/2026**. Autorização inicial e dispensa de compatibilidade com o DARF anterior preservadas. A atividade é adicional ao fechamento histórico aprovado da AACBS-005. A [consolidação do aceite e dos exemplos posteriores](../CONSOLIDACAO-APROVADA-2026-12-09/ENTREGA.md) transcreve a aprovação. Os resultados, checkpoints, logs e `VERIFICACAO.json` abaixo são a fotografia da entrega para revisão, anterior ao aceite; não foram reexecutados ou reescritos.

## Resultado entregue

Os serviços `GerarDarfAdquirente` e `GerarDarfContribuinte` abrem solicitações com CNPJ base e corpo JSON do contrato atual. Seus resultados XML representam recibo HTTP 201 com tíquete/estimativa ou erro estruturado. Não retornam a guia no próprio POST, não encadeiam chamadas e não repetem o envio.

O consumidor guarda o tíquete, consulta a situação, obtém o link e baixa o arquivo explicitamente. `TipoConsultaAACBS.DarfAdquirente` (5) e `DarfContribuinte` (6) selecionam os novos resultados `RetBaixarArquivoRetorno.ArquivoDarfAdquirente` e `ArquivoDarfContribuinte`. O tíquete do arquivo é obrigatório e deve corresponder ao pedido. O JSON final vira `retArquivoDarfAdquirente` ou `retArquivoDarfContribuinte`, com dados do DARF/pagamento ou erro.

O RAD usa lista `chaveDFE/item`, opção global e valores parciais na mesma ordem das chaves, de 1 a 99 itens, sem duplicadas. O PCONT mantém período e valor escalar; parcial exige valor. `urlRetorno` ausente ou vazio vira string vazia na API. Dados inválidos estruturados preservam ordem, campo, valor e distinção texto/número, incluindo o léxico numérico.

As quatro consultas existentes e os valores COM 1 a 4 foram preservados. Foram atualizados os modelos, os XSDs, os parsers, os registros de validação, o catálogo, o guia e seis exemplos DARF. Há **26 raízes XML e 27 XSDs** (incluindo os tipos comuns). Os novos XSDs entram pelo glob de recursos já existente, sem alterar a versão do projeto ou criar referências.

## Validação executada

SDK observado: **11.0.100**. Biblioteca `netstandard2.0`, C# 7.3; projeto de testes `net10.0`, runner xUnit v3 executado diretamente. Todos os comandos usaram `--no-restore` quando aplicável e telemetria CLI desativada. O SDK precisou executar fora do sandbox por bloqueio de acesso ao registro em sua inicialização; nenhuma validação de certificado ou de transporte foi enfraquecida.

| Verificação | Resultado | Evidência |
|---|---|---|
| Build principal Debug | Aprovado, zero erros | [build-debug.log](build-debug.log) |
| Build dos testes Debug | Aprovado, zero erros | [build-testes-debug.log](build-testes-debug.log) |
| Suíte AACBS Debug | **627 testes, zero erros, zero falhas, zero pulos** | [testes-debug.log](testes-debug.log) |
| Build principal INTEROP_Release | Aprovado, zero erros | [build-interop.log](build-interop.log) |
| Build dos testes INTEROP_Release | Aprovado, zero erros | [build-testes-interop.log](build-testes-interop.log) |
| Suíte AACBS INTEROP_Release | **637 testes, zero erros, zero falhas, zero pulos** | [testes-interop.log](testes-interop.log) |
| Revisão independente | Achados corrigidos, sem pendências remanescentes | [REVISAO.md](REVISAO.md) |

Os testes atravessam serviços/executores reais da DLL com transporte substituído. Cobrem abertura, situações, link, arquivo, erros estruturados, limites, Unicode, nulos, tíquete divergente, precisão, variantes de data, URL longa, expiração, ausência de Bearer/cookies/redirecionamentos no storage, erros HTTP/transporte, resposta anterior descartada e ausência de requests extras. Incluem as regressões das quatro famílias anteriores.

A [primeira rodada](testes-debug-inicial.log) teve 627 testes e três falhas de round-trip de nulos; o reparo está descrito na revisão e a evidência final permaneceu verde sem enfraquecer os testes. Alguns builds registram quatro avisos `CS0618` em `Xml/NFe/EnviNFe.cs`, fora do incremento; não houve erro de compilação. O build Debug final incremental não registrou avisos.

O [checkpoint inicial](CHECKPOINT-ANTES.csv) identifica a primeira execução. O [checkpoint de validação](CHECKPOINT-VALIDACAO.csv) e o [checkpoint final](CHECKPOINT-FINAL.csv) conferem integralmente em **156 arquivos** após o reparo. Os [hashes e versões dos binários](BINARIOS-VALIDADOS.csv) confirmam que cada DLL carregada pelos testes coincide com a respectiva compilação Debug/INTEROP. Nenhum arquivo de produção ou teste foi alterado após essa validação.

## Decisões e limites preservados

- A revisão oficial 1.1 substitui os contratos DARF anteriores diretamente na versão XML Unimake 1.00 por decisão expressa do DEV; não há adaptador para o corpo antigo.
- O schema JSON RAD permite ausência dos grupos da guia/pagamento. Cada grupo presente é validado; não se fabrica grupo e o código `DARF_GERADO` isolado não comprova dados completos. PCONT exige ambos os grupos.
- Os nomes documentais `dataMaximaPagamento` e `dataVencimento` continuam sendo alternativas exclusivas preservadas. O mínimo RAD de R$ 10,00 depende da elegibilidade apurada pela Receita; a DLL preserva o erro de situação sem inventar principal ou saldo.
- Não foi inferida cota de DARF a partir das quatro consultas. Consumo indevido continua sujeito ao transporte/diagnóstico HTTP existentes; não foi acrescentada sonda ou reconhecedor fiscal AACBS por texto arbitrário.
- Não foi executado pacote, publicação, atualização de referência ou validação de consumidores. O incremento solicitado é da DLL; os DARFs não integravam os fluxos de consulta disponibilizados no UniNFe e nos exemplos. A ampliação do download é coberta pela suíte offline, preservando as quatro famílias. Integração futura de DARF em consumidores exige escopo próprio e o pacote efetivamente restaurado.

## Proteção da RAD-01 e prova real futura

**Zero chamadas reais, autenticações, emissões, pagamentos, downloads de PDF ou mensagens externas.** Não foram abertos credenciais, tokens, propostas, cache ou ledger em `.local/aacbs`. Os testes usaram somente dados sintéticos e transporte simulado. Os registros e o resultado indeterminado da RAD-01 permanecem intocados; o executor privado antigo não foi executado ou adaptado.

Esta entrega não comprova que o HTTP 404 foi resolvido nem que as APIs estejam operacionais. Antes de eventual prova real, revalidar fonte/ambiente, analisar a reconciliação da RAD-01, escolher um cenário elegível e submeter parâmetros e orçamento ao DEV. Somente sua confirmação específica pode liberar chamadas reais. Nenhum commit ou publicação integra esta entrega.

Referências de uso: [contrato DARF](../../contratos/DARF.md), [matriz por campo](../../contratos/DARF-CAMPOS.csv), [catálogo XML](../../contratos/CATALOGO-XML.csv) e [guia com exemplos](../../uso/README.md).
