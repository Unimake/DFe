# Consolidação aprovada do plano AACBS — 14/12/2026

Estado atual dos aceites: **APPROVED**, por autorização explícita do DEV. Esta consolidação documental reúne as entregas concluídas e as análises dos consumidores, preservando os resultados de cada execução e o histórico. Não cria nova etapa de implementação. A fonte única dos estados é o [PDCA](../../PDCA.md).

**Complemento posterior de 14/12/2026:** o DEV concluiu e versionou a atualização do C# e do UniNFe para `20261214.1700.25`, instalou a INTEROP e pediu encerrar essas pendências. A [conferência da adoção](ADOCAO-PACOTE.md) registra os commits, referências, binários e COM atualizados, além dos testes/documentação de domínios implementados no consumidor. As referências antigas e as pendências descritas abaixo retratam a consolidação inicial, antes dessa atualização; não substituem o encerramento posterior. A pausa e as pendências reais permanecem intactas. O registro de verificação original conserva suas contagens daquele checkpoint.

## Autorização e alcance

O DEV solicitou:

> Atualize a documentação do plano com tudo que foi feito e se tiver qualquer coisa pendente de aprovação minha, já pode atualizar como aprovado pq já avançamos muito bem.
>
> O que ainda tem de pendente, mantenha, vamos ver mais para frente.
>
> Terminado, já faz o commit no ticket.
>
> O exemplo em C# depois eu atualizo a DLL e subo ela.

O aceite se aplica às entregas concluídas que ainda aguardavam aprovação: PRR, domínios atuais, NI 8/14 de pagamentos/recolhimentos e as consultas dessas duas famílias nos cinco exemplos, incluindo o reparo Lazarus. As etapas AACBS-000 a AACBS-005 e AACBS-DARF-ASYNC mantêm seus aceites anteriores. Não há aceite humano pendente dessas entregas offline.

O trabalho ainda não executado permanece pendente. O DEV fará depois a atualização da DLL/pacote no exemplo C# e sua disponibilização. O commit desta consolidação e do prompt já produzido foi solicitado no ticket corrente `ID #190572`; não inclui push, publicação pelo agente ou qualquer retomada fiscal.

## Entregas e evidências preservadas

| Entrega concluída | Situação e referência |
|---|---|
| Integração original AACBS-000 a AACBS-005 | Encerramento técnico aprovado em 30/11, com os critérios reais não comprovados explicitamente aceitos como ressalvas. [Fechamento histórico](../../FECHAMENTO-2026-11-30.md) |
| DARF RAD/PCONT assíncronos e cinco exemplos | Aceite de 09/12 preservado. CNPJ-base de oito dígitos, recibo/tíquete, situação, link e download explícitos, sem compatibilidade com o contrato síncrono substituído. [Consolidação de 09/12](../CONSOLIDACAO-APROVADA-2026-12-09/ENTREGA.md) |
| NI 8/14 em pagamentos/recolhimentos | Complemento aprovado nesta consolidação. Retorno preserva texto, zeros iniciais e raiz do pedido; envio continua com oito dígitos. Provas de parser, XML/XSD, INTEROP e pacote/consumidor mantidas no [dossiê de 11/12](../NI-PAGAMENTOS-RECOLHIMENTOS-2026-12-11/ENTREGA.md), versionado em `abb68023b` |
| Pagamentos/recolhimentos nos cinco exemplos | Complemento aprovado, incluindo botões/menu, seis famílias, fluxo explícito e correção da asserção de situação Lazarus. Contagens nativas e simuladas permanecem no [dossiê de 11/12](../EXEMPLOS-PAGAMENTOS-RECOLHIMENTOS-2026-12-11/ENTREGA.md), consolidado em `b9dc4d9fb` |
| Produção Restrita na DLL e nos cinco exemplos | AACBS-PRR aprovado. Seleção explícita de ambiente e rotas publicadas, preservação de produção, isolamento e ausência de fallback. A execução original teve 879 casos Debug e 889 INTEROP; os cinco exemplos tiveram verificações offline próprias. [Dossiê PRR](../PRR-2026-12-12/ENTREGA.md), documentação em `18912ff1b` |
| Domínios atuais de débitos/créditos | AACBS-DOMINIOS aprovado. Parser e XSDs usam 23 origens de débito, cinco de crédito e 13 documentos por família, sem união legada. XML `1.00`, propriedades `int`, NI e rotas preservados. Commits `8e175a0c4`, `a1beab1c3` e `545d65ce8`. [Dossiê de domínios](../DOMINIOS-2026-12-14/ENTREGA.md) |
| Revisão e revalidação dos domínios | O reparo ampliou a cobertura negativa das origens exclusivas de débito em crédito. Execuções integrais iniciais: 1.144 Debug e 1.154 INTEROP. Revalidação final das duas classes afetadas: 292 Debug e 292 INTEROP, sem falhas. Não somar esses resultados nem apresentá-los como nova execução integral. Revisão técnica final sem achados no escopo |
| Empacotamento e compatibilidade temporária do UniNFe | Fluxo oficial DryRun aprovado e pacote offline imutável `20261214.1511.29` gerado. Foram aprovados 506 testes AACBS do consumidor e builds Debug/Beta/Release; referências temporárias restauradas e trabalho externo preservado. [Identidade da DLL validada](../DOMINIOS-2026-12-14/CONSUMIDOR-PACOTE.json). Não houve publicação nem adoção permanente do pacote por essa prova |

Os números acima são resultados anteriores vinculados aos respectivos checkpoints. Nenhum teste, build ou empacotamento foi repetido para registrar esta aprovação. As capturas públicas, CSVs de hashes, registros de verificação e artefatos históricos permanecem preservados.

## Análise do UniNFe

A inspeção somente leitura de 14/12 confirmou que o fluxo de `TaskAACBS` usa `BaixarArquivoRetorno` da DLL e entrega seu XML ao ERP. Não foram encontradas listas locais de origem/documento no UniNFe. O caminho de recuperação de registros/cópias revalida o XML usando os schemas do pacote; códigos removidos poderão ser recusados nessa recuperação, sem migração ou remapeamento automático.

Os projetos clássicos e `UniNFe.Test` ainda referenciam `20261212.1044.38`, cujo XSD embutido conserva os domínios anteriores. Algumas saídas `bin` ainda contêm `20261214.1511.29`, resíduo da validação temporária. Isso não comprova atualização permanente das referências. Esta análise não fez restore, build, teste ou alteração no consumidor.

O [prompt de adoção dos domínios](../../PROMPT-DOMINIOS-CONSULTAS-UNINFE.md) foi preparado para execução no chat do próprio UniNFe. Prevê comprovar o pacote efetivo, testes de XSD/modelos, entrega dos novos códigos e retomada sem nova execução, documentação e três builds. Sua preparação está concluída; a execução do prompt continua pendente. O modelo público de créditos com origem `0` e documento `55` continua válido; o exemplo de débitos demonstra retorno vazio.

A [adaptação funcional PRR do consumidor](../../PENDENCIA-PRR-UNINFE.md) permanece separada: configuração da aba AACBS, persistência/validação de `AACBSAmbiente`, contexto de tíquetes e retomada por ambiente. Os 506 testes anteriores comprovam compatibilidade do pacote no fluxo já existente, sem comprovar essa adaptação futura.

## Exemplos de uso da DLL

Foram inspecionados somente os fontes, testes e materiais pertinentes às cinco linguagens em `Exemplos`, sem executar operações. Nenhum exemplo mantém listas locais de origem/documento ou converte os códigos recebidos. O download recebe e preserva `RetornoWSString`/`Result`; as mudanças da DLL não exigem alteração funcional de chamadas, botões ou campos por este motivo.

| Exemplo | Resultado da análise e próximo cuidado |
|---|---|
| C# — TreinamentoDLL | Referencia `20261212.1044.38`; a DLL local de Debug também é de 12/12 e a de Release ainda é `20261211.1140.10`. A referência e as saídas não contêm a correção de domínios. O DEV atualizará depois o pacote/DLL, recompilará e fará sua disponibilização |
| Object Pascal/Lazarus | Código compatível; usa COM e preserva o XML. Depende de instalação INTEROP com a correção |
| Visual FoxPro | Código compatível; usa COM e preserva o XML. Depende de instalação INTEROP com a correção |
| VB6 | Código compatível; usa COM e preserva o XML. Depende de instalação INTEROP com a correção |
| xHarbour | Código compatível; usa COM e preserva o XML. Depende de instalação INTEROP com a correção |

A versão COM instalada não foi inspecionada nem atualizada. Os mocks de débitos/créditos dos quatro exemplos COM usam apuração vazia: acrescentar XMLs preenchidos com códigos novos é melhoria futura de cobertura da preservação do XML, sem substituir os testes offline do parser/XSD da DLL. Atualizar as notas de domínios nos READMEs e sincronizar a versão mencionada no README C# também ficam pendentes. Não foi alterado nenhum arquivo de `Exemplos` nesta consolidação.

## Pendências e condições de retomada

| Pendência preservada | Situação e condição para tratar depois |
|---|---|
| Pausa operacional | Consumo real pausado desde 11/12. O DEV precisa encerrar explicitamente a pausa e definir operações, ambiente e orçamento. Aceite offline não autoriza tráfego |
| RAD-01 | Resultado indeterminado após a única tentativa autorizada com HTTP 404. Preservar journal, artefatos protegidos e bloqueio de reenvio. Reconciliação oficial da tentativa original precede a avaliação de qualquer nova emissão |
| PCONT HTTP 403 | Sem recibo/tíquete confirmado. Autorização da credencial do cliente e processamento não comprovados. Esclarecer contexto/habilitação e reconciliar a tentativa; não atribuir causa só pelo status |
| Pagamentos/recolhimentos | HTTP 404 históricos e relato posterior de pagamentos HTTP 502 ainda sem reconciliação e sem ciclo real completo comprovado no plano. Esclarecer cada abertura antes de eventual repetição |
| Novos cenários reais RAD/PCONT | Adiados. Dependem de contribuinte autorizado, cenário elegível, período/chaves, opção e valor parcial quando aplicável, confirmação específica do DEV e reconciliação pertinente |
| Débitos com registros reais | Ciclo comprovado somente com arquivo vazio; itens seguem cobertos sinteticamente |
| PRR real e roteiro | URI documentada e DLL aprovada offline; habilitação, acesso e funcionamento real não comprovados. `AROTEIRO-PRR` continua pendente de adaptação e testes offline antes de qualquer uso real |
| UniNFe | Adoção permanente do pacote corrigido, testes específicos de domínios/retomada e execução do prompt pendentes. Configuração e retomada funcional PRR permanecem na tarefa própria |
| Distribuição e exemplos | Atualização do C# pelo DEV, disponibilização do pacote corrigido e instalação INTEROP a conferir. Melhorias de documentação/testes dos exemplos ficam para tratamento futuro |
| Atendimento à Receita | Protocolo `202601396763` e resposta de manutenção preservados; sem novo esclarecimento que reconcilie as tentativas. [Canal e histórico](../../encaminhamento-receita/README.md) |
| IBS e demais expansões | Dependem de documentação e escopo próprios. Pagamento continua fora do plano |

As [condições operacionais detalhadas da pausa](../PAUSA-TESTES-REAIS-2026-12-11/REGISTRO.md) e as [condições históricas de retomada](../../ENCERRAMENTO-TECNICO.md#condições-de-retomada-e-responsáveis) continuam vigentes. Não houve acesso a credenciais, journals, dados privados, portal autenticado, envio externo, nova emissão ou pagamento.

## Verificação desta consolidação

O agente raiz atualizou os documentos centrais, a pendência do consumidor, este dossiê e incluiu o prompt já produzido. O agente `consolidacao_aacbs_aprovacoes`, com modelo/esforço herdados da sessão, auditou os estados e atualizou somente as quatro notas de aceite dos dossiês NI, exemplos, PRR e domínios. O agente `consolidacao_aacbs_revisao_final`, também com modelo/esforço herdados, concluiu revisão documental independente sem achados concretos. Foram conferidos os 12 Markdown em UTF-8, 230 destinos de links locais e o diff, sem reexecutar suítes de código ou alterar evidências binárias. O resultado está em [VERIFICACAO.json](VERIFICACAO.json).
