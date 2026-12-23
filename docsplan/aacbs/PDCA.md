# PDCA da integração AACBS

Este arquivo é a fonte única dos estados e do histórico das etapas. O escopo e os critérios de cada entrega ficam em [PLANO.md](PLANO.md). Aprovação técnica de agentes ou testes verdes não substituem a aprovação humana do DEV.

## Etapas

| Etapa | Entrega abrangente | Estado | Dependência |
|---|---|---|---|
| AACBS-000 | Planejamento e revisão das fontes, decisões, requisitos e estratégia de execução | APPROVED | Aprovação explícita do DEV em 24/11/2026 |
| AACBS-001 | Qualificação das fontes e especificação dos contratos de todas as famílias, campo a campo; autenticação somente documental | APPROVED | Aprovação explícita do DEV, incluindo datas e retorno global RAD |
| AACBS-002 | Classes XML, XSDs de envio e retorno, validação, integração com recursos da DLL e testes | APPROVED | Aprovação explícita do DEV após correções e nova revisão do ticket |
| AACBS-003 | Infraestrutura, autenticação, configuração e transporte; débitos com prova offline seguida de ciclo real | APPROVED | Aprovação explícita do DEV em 24/11/2026, liberando AACBS-004 |
| AACBS-004 | Créditos, pagamentos, recolhimentos e DARF RAD/PCONT; cobertura integral e provas reais incrementais | APPROVED | Aprovação explícita do DEV em 25/11/2026; limitações reais registradas para consolidação na 005 |
| AACBS-005 | Consolidação dos resultados reais, INTEROP, pacote, documentação de uso, revisão e entrega final | APPROVED | DEV aprovou explicitamente o encerramento técnico da etapa e do plano em 30/11/2026: DARFs reais adiados, pagamentos/recolhimentos sem prova real devido aos 404 e débitos reais somente com retorno vazio. Pendências e condições de retomada preservadas |
| AACBS-DARF-ASYNC | Adaptação do contrato RAD/PCONT assíncrono, XML/XSD, serviços e testes offline | APPROVED | DEV aprovou explicitamente a entrega offline em 09/12/2026 e determinou consolidar as evidências da DLL e dos exemplos. Pendências reais e RAD-01 preservadas; sem liberação de chamadas reais, emissões, pagamentos ou publicação |
| AACBS-PRR | Seleção explícita Produção/PRR, rotas publicadas em 11/12, isolamento de ambiente, cinco exemplos, testes e documentação offline | APPROVED | DEV aprovou a entrega offline na consolidação de 14/12/2026. Resultados de 12/12 preservados; pacote validado posteriormente no incremento de domínios. Integração funcional PRR do UniNFe, roteiro e acesso real continuam pendentes |
| AACBS-DOMINIOS | Domínios atuais de origem/documento de débitos/créditos, parser/XSD coerentes e testes/documentação offline, sem códigos legados | APPROVED | DEV aprovou a entrega offline na consolidação de 14/12/2026. Após o reparo de cobertura, 292 casos das duas classes afetadas passaram em Debug e INTEROP; execuções integrais anteriores de 1.144/1.154 e consumidor 506 preservadas. Posteriormente o DEV adotou 20261214.1700.25 no C#/UniNFe e instalou INTEROP; referências, commits, binários e schemas conferidos, sem nova execução de suítes |

Os complementos concluídos de NI 8/14 em pagamentos/recolhimentos e das duas consultas nos cinco exemplos, incluindo o reparo da asserção Lazarus, também receberam aceite explícito nesta consolidação. Não há aprovação humana pendente das entregas offline concluídas. A [consolidação de 14/12](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ENTREGA.md) reúne as evidências, a análise dos consumidores e as pendências futuras, sem aprovar trabalho ainda não executado.

## Situação operacional dos testes reais — 11/12/2026

**Comparação em Produção em 23/12:** o DEV autorizou um teste de débitos na rota de Produção. Uma autenticação HTTP 200, cache cifrado separado por ambiente e um único POST fiscal com **HTTP 503**, contrato incompatível, sem tíquete confirmado. Nova abertura `AberturaAmbigua` de Produção preservada ao lado das três PRR, sem migrar tíquetes ou alterar o cadastro local PRR. Sem retentativa automática ou demais operações. O resultado difere do 403 PRR e não comprova causa ou ausência de processamento. [Evidência](evidencias/RETOMADA-DEBITOS-PRR-2026-12-23/ENTREGA.md#comparação-com-produção-autorizada-posteriormente).

**Atualização de 23/12:** o DEV informou ausência de resposta ao atendimento **202601489805** e autorizou novo teste único de débitos PRR com persistência do token. O token anterior estava expirado; uma autenticação HTTP 200 gerou novo token, salvo em DPAPI antes do único POST fiscal. A abertura voltou a retornar HTTP 403 com contrato incompatível, sem tíquete. O journal preserva três aberturas `AberturaAmbigua`, incluindo as duas anteriores, sem reconciliação ou repetição automática. Conferência posterior somente de leitura confirmou token cifrado válido naquele momento. [Dossiê de 23/12](evidencias/RETOMADA-DEBITOS-PRR-2026-12-23/ENTREGA.md). Nenhuma nova chamada programada; manter acompanhamento da Receita e demais pendências.

**Atualização de 18/12:** o DEV autorizou obter/persistir token e retomar apenas débitos PRR. Windows PowerShell 5.1/.NET Framework: OAuth HTTP 200, token salvo cifrado antes do POST, abertura HTTP 403 sem resposta contratual ou tíquete. Posteriormente, autorizou expressamente uma única nova abertura mesmo sem reconciliação da anterior: ela reutilizou o token válido e retornou novamente HTTP 403, sem tíquete. Journal com duas aberturas `AberturaAmbigua`, preservadas e sem repetição automática. O DEV informou o protocolo **202601489805** para investigar débitos PRR; aguardar resposta da Receita, sem status formal informado. A prova de autenticação e o chamado não reconciliam os resultados fiscais indeterminados; ver [evidência de 18/12](evidencias/RETOMADA-DEBITOS-PRR-2026-12-18/ENTREGA.md). Estados técnicos aprovados, protocolo anterior e demais pendências preservados.

**Atualização de 17/12:** pausa parcialmente encerrada pelo DEV para testar somente débitos em PRR, uma família por vez. O roteiro recebeu seleção explícita PRR/produção e modo de abertura única, com provas offline. Uma tentativa OAuth retornou HTTP 429 e interrompeu o fluxo antes da abertura fiscal; zero POSTs de débitos, sem repetição. A autorização posterior para retirar bloqueios locais de ambiente, inclusive para testes futuros em produção, não foi usada para trocar o ambiente desta tentativa. Ver [dossiê da retomada](evidencias/RETOMADA-DEBITOS-PRR-2026-12-17/ENTREGA.md). Os relatos abaixo preservam a pausa original e as pendências das demais famílias.

Em seguida, o DEV determinou retirar também a espera local de uma hora e deixar a Receita controlar os limites, preservando cache e proteção de resultado indeterminado. Foram removidos cooldown e quotas locais de autenticação/abertura diária, com regressões offline aprovadas. Não houve nova chamada real nessa alteração; o HTTP 429 anterior não foi repetido, nem houve POST de débitos. As tentativas e os dados de retomada permanecem protegidos no journal.

**Reteste explicitamente autorizado em 17/12, às 15:42:49 de Brasília:** o cache não forneceu token utilizável e a autenticação voltou a retornar HTTP 429, sem erro OAuth reconhecido. Uma chamada OAuth nessa execução, zero chamadas fiscais e nenhum tíquete novo; sem repetição automática ou agendamento de tentativa. A espera local já estava removida. O dossiê diferencia as duas tentativas explícitas, preservando a falta de prova do endpoint fiscal de débitos.

**PAUSADOS por decisão explícita do DEV.** A pausa se refere ao consumo real e permanece vigente após o aceite consolidado de 14/12; os aceites offline não foram reabertos. O DEV relatou PCONT HTTP fiscal 403, resposta incompatível com o contrato e ausência de recibo/tíquete confirmado. A habilitação da credencial de um cliente não foi verificada; não há prova de geração nem de ausência de processamento. Preservar também pagamentos 502, os 404 históricos, a RAD-01 e as demais lacunas reais.

O [registro operacional](evidencias/PAUSA-TESTES-REAIS-2026-12-11/REGISTRO.md) reúne a evidência informada, os dados ainda desconhecidos e os responsáveis pela retomada. Nenhum tráfego durante a pausa; eventual retomada exige orientação explícita do DEV, reconciliação aplicável e confirmação específica dos parâmetros antes de nova emissão.

Em 12/12, a publicação documental de PRR e a adaptação offline não suspendem essa pausa. O PCONT HTTP 403 e a RAD-01 continuam sem reconciliação; o relato de encerramento de Beta em 14/12 não autoriza migrar fluxos ou tíquetes para PRR. [Dossiê PRR](evidencias/PRR-2026-12-12/ENTREGA.md)

## Estados

| Estado | Significado |
|---|---|
| PLANNED | Pendente de execução; predecessora ainda não aprovada ou etapa ainda não iniciada |
| IN_PROGRESS | Executando somente o escopo liberado |
| BLOCKED | Condição externa ou decisão indispensável impede o trabalho necessário; motivo e retomada registrados |
| DELIVERED_FOR_REVIEW | Entrega e evidências disponíveis, aguardando revisão humana |
| REWORK | DEV solicitou correção ou revisão da entrega; abrir nova tentativa |
| APPROVED | DEV aprovou explicitamente a entrega e liberou a próxima etapa |

Fluxo usual: `PLANNED → IN_PROGRESS → DELIVERED_FOR_REVIEW → APPROVED`. Retrabalho segue `DELIVERED_FOR_REVIEW → REWORK → IN_PROGRESS`; bloqueio pode interromper a execução e volta a `IN_PROGRESS` quando sua condição for resolvida. Registrar todas as transições com motivo verificável.

## Gate humano e avanço

- Somente o DEV aprova uma etapa. O agente registra a aprovação citando a resposta real e a data; nunca preenche aprovação por presunção, silêncio ou resultado automático.
- Conforme decisão do DEV, aprovar a etapa N libera executar N+1. Registrar aprovação e início em transições distintas, sem solicitar uma segunda autorização ritual.
- Entregar N não libera N+1. Nenhum agente começa arquivos, implementação ou testes da sucessora antes da resposta humana que aprova N.
- O início da sucessora também depende dos requisitos técnicos da etapa. Se faltar fonte, contrato ou ambiente indispensável, registrar o bloqueio e a condição de retomada.
- Dentro da etapa já liberada, o orquestrador pode executar testes offline e reais previstos, corrigir falhas e repetir os checks afetados dentro do ambiente, operações e orçamento definidos, sem confirmação por chamada. Isso não antecipa a sucessora. Disponibilizar credenciais não equivale a aprovar uma etapa.
- Testes reais ficam limitados à empresa e ao ambiente explicitamente configurados, sem fallback para produção. DARF RAD/PCONT exige cenário explicitamente habilitado e não inclui efetuar pagamento. Os limites e a retomada são coordenados pelo executor, com dados operacionais locais ignorados pelo Git.
- Achados técnicos posteriores exigem correção e revalidação do que foi afetado. Não reescrever resultados históricos nem transformar uma validação não executada em aprovação.
- Uma aprovação de AACBS-005 encerra este plano. Publicação NuGet e expansão IBS dependem de escopo e autorização próprios.

## Evidências e tentativas

Cada etapa usa `evidencias/<etapa>/tentativa-NNNN/ENTREGA.md`, seguindo [EVIDENCE-TEMPLATE.md](EVIDENCE-TEMPLATE.md). A primeira tentativa é `tentativa-0001`. Retrabalho abre o próximo número e preserva a entrega anterior. O dossiê identifica a base, os arquivos testados, os resultados efetivos e a aprovação humana quando recebida.

## Histórico

As transições e os relatos datados abaixo preservam o estado de cada momento. Expressões como BLOCKED ou aguardando revisão em registros antigos não substituem a tabela atual de etapas. A aprovação de novembro e o aceite do incremento de dezembro estão registrados ao final.

| Data | Etapa | De | Para | Motivo e autoridade | Tentativa |
|---|---|---|---|---|---|
| 2026-11-12 | AACBS-000 | — | PLANNED | DEV solicitou plano, etapas com aprovação humana, evidências e agentes para a integração | tentativa-0001 |
| 2026-11-12 | AACBS-000 | PLANNED | IN_PROGRESS | Investigação documental e do repositório concluída para iniciar a consolidação do plano após a entrevista | tentativa-0001 |
| 2026-11-12 | AACBS-000 | IN_PROGRESS | DELIVERED_FOR_REVIEW | Plano consolidado, revisões cruzadas e correção integradas; 10 documentos e 27 links locais conferidos; dossiê disponível | tentativa-0001 |
| 2026-11-24 | AACBS-000 | DELIVERED_FOR_REVIEW | REWORK | DEV solicitou rever o plano porque a documentação mudou e definir onde fornecer as chaves para futuros testes autônomos; não houve aprovação da AACBS-000 | tentativa-0002 |
| 2026-11-24 | AACBS-000 | REWORK | IN_PROGRESS | Revisão documental autorizada pelo pedido atual: inventário de dez serviços, testes reais incrementais, configuração local e agentes; nenhuma etapa 001+ iniciada | tentativa-0002 |
| 2026-11-24 | AACBS-000 | IN_PROGRESS | DELIVERED_FOR_REVIEW | Fontes e plano atualizados; preparo de credenciais DPAPI, revisões cruzadas e verificações sintéticas concluídos; 12 Markdown e 45 links locais conferidos | tentativa-0002 |
| 2026-11-24 | AACBS-000 | DELIVERED_FOR_REVIEW | APPROVED | DEV: "Aprovo a AACBS-000 e libero a execução da AACBS-001." | tentativa-0002 |
| 2026-11-24 | AACBS-001 | PLANNED | IN_PROGRESS | Execução documental da AACBS-001 liberada na mesma mensagem; configuração local conferida pelo modo -Verificar, exit code 0, sem valores ou requests | tentativa-0001 |
| 2026-11-24 | AACBS-001 | IN_PROGRESS | DELIVERED_FOR_REVIEW | Especificação e matrizes concluídas: 23 fontes com hashes, 269 registros, 24 raízes e dez serviços; revisão independente e verificações documentais concluídas; dossiê disponível | tentativa-0001 |
| 2026-11-24 | AACBS-001 | DELIVERED_FOR_REVIEW | APPROVED | DEV: "Aprovo a AACBS-001 e libero a execução da AACBS-002. Pode seguir com as propostas documentadas para as datas e o retorno global do DARF RAD." | tentativa-0001 |
| 2026-11-24 | AACBS-002 | PLANNED | IN_PROGRESS | Implementação offline dos modelos, XSDs, catálogo e validação liberada pela mesma resposta; sem autenticação ou transporte de negócio | tentativa-0001 |
| 2026-11-24 | AACBS-002 | IN_PROGRESS | DELIVERED_FOR_REVIEW | Modelos, schemas, catálogo e validação entregues; checkpoint de 94 arquivos, 226 testes AACBS e 66 regressões sem falhas, build INTEROP aprovado e revisão independente sem pendências materiais | tentativa-0001 |
| 2026-11-24 | AACBS-002 | DELIVERED_FOR_REVIEW | REWORK | DEV solicitou analisar e corrigir os achados da revisão do ticket ID #189855 | tentativa-0002 |
| 2026-11-24 | AACBS-002 | REWORK | IN_PROGRESS | Correções dos contratos XML e regressões offline; AACBS-003 não iniciada | tentativa-0002 |
| 2026-11-24 | AACBS-002 | IN_PROGRESS | DELIVERED_FOR_REVIEW | Quatro achados corrigidos: 239 testes Debug, 241 INTEROP e 66 regressões aprovados; builds sem erros | tentativa-0002 |
| 2026-11-24 | AACBS-002 | DELIVERED_FOR_REVIEW | APPROVED | DEV: Aprovo a AACBS-002 e libero a execução da AACBS-003. Pode seguir conforme o plano. | tentativa-0002 |
| 2026-11-24 | AACBS-003 | PLANNED | IN_PROGRESS | Execução do fluxo de débitos, autenticação e infraestrutura liberada na mesma mensagem | tentativa-0001 |
| 2026-11-24 | AACBS-003 | IN_PROGRESS | BLOCKED | Cinco serviços e roteiro implementados; 313 testes Debug, 315 INTEROP, 92 regressões e roteiro offline aprovados. Pesquisa oficial não qualificou rota PRR; acesso local verificado sem requests. Consumo real aguarda URL oficial ou seleção explícita do DEV por Beta | tentativa-0001 |
| 2026-11-24 | AACBS-003 | BLOCKED | IN_PROGRESS | DEV: "Autorizo os testes em Produção Beta. Vamos testar tudo, na dúvida vai me perguntando." Metadados locais atualizados para Beta, credencial preservada; autenticação e fluxo de débitos dentro dos limites já definidos, sem liberar etapa 004 ou emissão de DARF | tentativa-0001 |
| 2026-11-24 | AACBS-003 | IN_PROGRESS | DELIVERED_FOR_REVIEW | Ciclo real Beta finalizado: autenticação 200, uma abertura 201, situação concluída, link/download 200 e XML real cifrado validado; apuração vazia. Desvio NI 14 aprovado e corrigido com 338 testes Debug/340 INTEROP; 92 regressões de transporte válidas e roteiro offline aprovados. Aguardando revisão humana, sem iniciar 004 | tentativa-0001 |
| 2026-11-24 | AACBS-003 | DELIVERED_FOR_REVIEW | REWORK | DEV solicitou analisar e corrigir os quatro problemas da revisão: endpoints/HTTPS, interface COM de Configuracao, preservação de CR nos getters COM e switches falsos do roteiro | tentativa-0002 |
| 2026-11-24 | AACBS-003 | REWORK | IN_PROGRESS | Correções delimitadas e testes offline; sem novas chamadas reais, sem acesso às credenciais e sem iniciar 004 | tentativa-0002 |
| 2026-11-24 | AACBS-003 | IN_PROGRESS | DELIVERED_FOR_REVIEW | Quatro achados corrigidos: 341 testes Debug, 344 INTEROP, 132 regressões e roteiro offline aprovados; ITypeInfo nativo confirmado e 119 hashes estáveis. Sem novas chamadas reais; aguarda DEV | tentativa-0002 |
| 2026-11-24 | AACBS-003 | DELIVERED_FOR_REVIEW | REWORK | DEV solicitou corrigir o achado da nova revisão: falha da autenticação auxiliar atribuída à consulta de débitos e campo scope vazio sem caminho específico | tentativa-0003 |
| 2026-11-24 | AACBS-003 | REWORK | IN_PROGRESS | Correção de contexto OAuth e testes controlados; sem chamadas reais ou início da 004 | tentativa-0003 |
| 2026-11-24 | AACBS-003 | IN_PROGRESS | DELIVERED_FOR_REVIEW | Achado OAuth corrigido, 3 regressões novas, 344 testes Debug/347 INTEROP aprovados e 119 hashes estáveis; revisão independente concluída, sem novas chamadas reais | tentativa-0003 |
| 2026-11-24 | AACBS-003 | DELIVERED_FOR_REVIEW | APPROVED | DEV: Aprovo a AACBS-003 e libero a execução da AACBS-004. Consultas reais Beta autorizadas; confirmar cenário/parâmetros antes de qualquer DARF | tentativa-0003 |
| 2026-11-24 | AACBS-004 | PLANNED | IN_PROGRESS | Implementação das demais famílias e dois DARFs, prova offline seguida de consultas reais Beta. Emissão DARF ainda não autorizada por cenário | tentativa-0001 |
| 2026-11-24 | AACBS-004 | IN_PROGRESS | BLOCKED | 428 testes Debug/436 INTEROP e roteiro offline aprovados. Créditos concluídos remotamente mas NI 14 diverge do contrato 8; original cifrado e proposta aguardam DEV. Pagamentos/recolhimentos deram 404, sem replay. DARFs aguardam dados e confirmação específica antes de emissão; 005 não iniciada | tentativa-0001 |
| 2026-11-25 | AACBS-004 | BLOCKED | REWORK | DEV solicitou analisar e corrigir os três achados da revisão das alterações pendentes | tentativa-0002 |
| 2026-11-25 | AACBS-004 | REWORK | IN_PROGRESS | Correção de resolução do checkout, filtro OAuth e testes de webhook; sem chamadas reais e sem presumir decisões pendentes | tentativa-0002 |
| 2026-11-25 | AACBS-004 | IN_PROGRESS | BLOCKED | Três achados corrigidos: 21 testes Debug/26 INTEROP da classe afetada e roteiro offline passaram; revisão independente e 131 hashes + 2 externos estáveis. Sem chamadas reais. Bloqueios anteriores de NI, HTTP 404 e cenários DARF preservados | tentativa-0002 |
| 2026-11-25 | AACBS-004 | BLOCKED | APPROVED | DEV: Aprovo a AACBS-004 e libero a execução da AACBS-005. Limitações reais permanecem documentadas; não há confirmação específica de NI ou cenário de emissão DARF nessa mensagem | tentativa-0002 |
| 2026-11-25 | AACBS-005 | PLANNED | IN_PROGRESS | Consolidação, documentação de uso, smoke tests, compatibilidade e empacotamento oficial DryRun; nenhuma nova abertura/emissão por iniciativa da consolidação | tentativa-0001 |

AACBS-000, AACBS-001 e AACBS-002 aprovadas explicitamente pelo DEV; tentativas anteriores preservadas. AACBS-003 aprovada pelo DEV após revisão e correções. A aprovação pontual do NI 8/14 foi uma decisão de contrato e não substitui a aprovação da etapa. AACBS-004 foi aprovada pelo DEV em 25/11/2026, e AACBS-005 foi entregue para revisão humana; as limitações reais permanecem documentadas. Os resultados reais e a limitação da massa vazia estão no [dossiê](evidencias/AACBS-003/tentativa-0001/ENTREGA.md); a [pesquisa dos ambientes](evidencias/AACBS-003/tentativa-0001/PESQUISA-AMBIENTES.md) conserva a limitação da rota PRR.

O [retrabalho da AACBS-003](evidencias/AACBS-003/tentativa-0002/ENTREGA.md) consolida as quatro correções anteriores e sua validação offline. A prova real da tentativa-0001 permanece histórica; não houve novo consumo real no retrabalho.

A entrega corrente está na [tentativa-0003](evidencias/AACBS-003/tentativa-0003/ENTREGA.md): correção do diagnóstico OAuth auxiliar e testes controlados concluídos; aprovada explicitamente pelo DEV. Não houve novas chamadas reais.

Na tentativa-0001, a AACBS-004 alcançou o limite dos testes reais então qualificáveis. A [entrega parcial e condições de retomada](evidencias/AACBS-004/tentativa-0001/ENTREGA.md) registra os impedimentos daquela rodada; a aprovação posterior está no histórico abaixo. Nenhuma emissão DARF ou repetição de abertura foi executada.

As [correções da revisão AACBS-004](evidencias/AACBS-004/tentativa-0002/ENTREGA.md) foram concluídas offline em 25/11/2026. Essas correções, por si, não dispensaram as condições reais da tentativa-0001; a aprovação posterior pertence ao DEV e está registrada abaixo.

O DEV aprovou expressamente a AACBS-004 em 25/11/2026 e liberou a AACBS-005. Os registros históricos de bloqueio foram preservados. As limitações reais são transferidas à matriz final, sem declarar testes não executados como aprovados; decisões específicas pendentes continuam identificadas.

Decisão específica recebida em 25/11/2026 durante AACBS-005: DEV aprovou NI 8/14 somente no retorno de créditos, preservando o valor integral e a raiz do pedido. Implementação e validação do original cifrado pertencem à tentativa-0001 da AACBS-005; essa decisão não autoriza emissões DARF.

| Data | Etapa | De | Para | Registro | Tentativa |
|---|---|---|---|---|---|
| 2026-11-25 | AACBS-005 | IN_PROGRESS | DELIVERED_FOR_REVIEW | NI 8/14 de créditos aprovado e original integral validado: 2 PAs/27 créditos, XML cifrado/journal finalizado, zero HTTP novo. 499 testes Debug/509 INTEROP, COM nativo dez operações, pacote oficial DryRun e revisão independente concluídos. Pagamentos/recolhimentos 404 e DARFs sem cenário confirmado permanecem lacunas reais, submetidas ao DEV | tentativa-0001 |

A [entrega da AACBS-005](evidencias/AACBS-005/tentativa-0001/ENTREGA.md), o [guia de uso](uso/README.md) e a [matriz final](evidencias/AACBS-005/tentativa-0001/MATRIZ-ACEITE-FINAL.md) estão disponíveis para revisão humana. Nenhum critério real pendente foi contado como sucesso. A aprovação pertence exclusivamente ao DEV; emissão real DARF continua sujeita à confirmação do cenário e dos parâmetros.

## Orientação posterior de ambiente — 25/11/2026

Após a [pesquisa aprofundada de PRR](evidencias/PESQUISA-PRR-2026-11-25/RESULTADO.md), o DEV determinou registrá-la no plano, continuar da forma atual e retomá-la depois. A execução permanece em Produção Beta dentro das autorizações existentes; PRR fica adiada, com responsável técnico e ponto de retomada no dossiê. A configuração local e a credencial foram preservadas; a pesquisa não gerou token nem chamada fiscal.

Este registro é uma orientação de continuidade, sem transição de aceite: AACBS-005 permanece DELIVERED_FOR_REVIEW. As lacunas reais de pagamentos/recolhimentos e DARF continuam identificadas. Emissão RAD/PCONT exige confirmação específica do cenário e dos parâmetros; não repetir as aberturas ambíguas apenas porque PRR foi adiada.

## Retomada autorizada da AACBS-005 — 25/11/2026

| Data | Etapa | De | Para | Registro | Tentativa |
|---|---|---|---|---|---|
| 2026-11-25 | AACBS-005 | DELIVERED_FOR_REVIEW | IN_PROGRESS | DEV autorizou investigar HTTP 404 de pagamentos/recolhimentos e preparar cenários reais RAD/PCONT. Antes de qualquer emissão, confirmar parâmetros com o DEV. Beta mantida; PRR adiada; tentativa anterior preservada | tentativa-0002 |

A [tentativa-0002](evidencias/AACBS-005/tentativa-0002/ENTREGA.md) concentra a retomada; a entrega técnica anterior permanece válida no checkpoint registrado, sem transformar suas lacunas reais em sucesso.
| Data | Etapa | De | Para | Registro | Tentativa |
|---|---|---|---|---|---|
| 2026-11-25 | AACBS-005 | IN_PROGRESS | DELIVERED_FOR_REVIEW | Rotas/contratos dos 404 conferidos sem defeito demonstrado do cliente; causa remota/tíquetes indeterminados. RAD-01 cifrado preparado, sem emissão e sem aprovação específica; PCONT sem saldo, DEV obterá outra empresa. Cinco novos testes Debug e cinco INTEROP aprovados, revisão independente e 143 hashes estáveis; zero chamadas fiscais | tentativa-0002 |

A [tentativa-0002](evidencias/AACBS-005/tentativa-0002/ENTREGA.md) e sua [matriz](evidencias/AACBS-005/tentativa-0002/MATRIZ-RETOMADA.md) registram o avanço possível enquanto a massa real é providenciada. A aprovação da etapa e a confirmação de emissão continuam distintas e pertencem ao DEV.
## RAD-01 — confirmação e execução pontual em 25/11/2026

| Data | Etapa | De | Para | Registro | Tentativa |
|---|---|---|---|---|---|
| 2026-11-25 | AACBS-005 | DELIVERED_FOR_REVIEW | IN_PROGRESS | DEV confirmou os parâmetros privados e ser adquirente; autorizou uma tentativa RAD-01 total em Beta vinculada ao hash D663880BB7351232C3896C18BD5D60F16B1A42E41D3C259F3E6294F74056F4D1 | tentativa-0003 |
| 2026-11-25 | AACBS-005 | IN_PROGRESS | BLOCKED | Autenticação aceita, uma execução RAD recebeu HTTP 404 sem XML/código fiscal validado. Journal ResultadoIndeterminado bloqueia nova tentativa; registros anteriores preservados, sem pagamento ou replay. Reconciliação/ativação/habilitação dependem de esclarecimento da Receita | tentativa-0003 |

A [tentativa-0003](evidencias/AACBS-005/tentativa-0003/ENTREGA.md) registra a autorização e o resultado. Não há confirmação de geração nem prova de ausência de processamento. Não repetir a RAD-01 ou tratar uma nova aprovação como reconciliação do envio anterior. PCONT segue sem cenário elegível e PRR permanece adiada.
## Consolidação documental entregue — 25/11/2026

O DEV solicitou preparar o encerramento técnico e a comunicação à Receita, sem chamadas, novas emissões ou envio externo. Foram entregues o [encerramento com ressalvas](ENCERRAMENTO-TECNICO.md), a [solicitação consolidada](encaminhamento-receita/SOLICITACAO-CONSOLIDADA.md) e o [guia de encaminhamento/anexos](encaminhamento-receita/README.md). O DEV é o responsável por encaminhar e retornar o protocolo/resposta para análise técnica. Não existe protocolo recebido ou resposta da Receita nesta consolidação.

**Estado operacional mantido: BLOCKED.** A consolidação está disponível para revisão técnica/humana, sem transição para APPROVED nem declaração de validação real integral. Retomada condicionada à reconciliação da RAD-01, esclarecimento das duas aberturas de consulta e/ou massa elegível PCONT. A [matriz de condições e responsáveis](ENCERRAMENTO-TECNICO.md#condições-de-retomada-e-responsáveis) distingue recuperação de documento existente, abertura nova e eventual nova emissão sujeita à confirmação específica. Os registros antigos, cotas e bloqueios permanecem preservados.
## Solicitação enviada pelo DEV — 25/11/2026

Após a revisão do texto para até 5.000 caracteres, o DEV informou: "Enviado, agora temos que aguardar." Encaminhamento registrado como enviado pelo DEV, aguardando resposta; protocolo, horário e canal efetivamente utilizado ainda não informados. Não houve envio pelo Codex, nova chamada fiscal, geração ou alteração dos journals. Estado AACBS-005 mantido BLOCKED nos critérios reais. O envio não equivale à reconciliação ou aprovação de nova tentativa.
## Correções da revisão consolidada do ticket — 25/11/2026

| Data | Etapa | De | Para | Registro | Tentativa |
|---|---|---|---|---|---|
| 2026-11-25 | AACBS-005 | BLOCKED | REWORK | DEV solicitou analisar e corrigir os três achados da revisão do ID #189855. Escopo exclusivamente offline; bloqueios reais preservados | tentativa-0004 |
| 2026-11-25 | AACBS-005 | REWORK | BLOCKED | Publicação consistente do acesso, verificação compartilhada e preservação de espaços no validador corrigidas. 171 casos Debug/173 INTEROP e testes PowerShell 5.1/7.6 aprovados, roteiro offline aprovado e revisão independente sem achados. Reparos entregues para revisão humana; pendências reais não resolvidas | tentativa-0004 |

A [entrega dos reparos](evidencias/AACBS-005/tentativa-0004/ENTREGA.md) identifica as provas e limitações. A correção não libera consumo, não modifica o acesso real, não reconcilia RAD-01 e não constitui aprovação da etapa. Continuamos aguardando a Receita e as massas elegíveis conforme o encerramento técnico.
## DryRun do pacote após as correções — 25/11/2026

O DEV autorizou somente a validação do empacotamento oficial em modo DryRun, sem publicação, alterações de consumidores ou chamadas à Receita. A [tentativa-0005](evidencias/AACBS-005/tentativa-0005/ENTREGA.md) concluiu o fluxo Offline -DryRun com exit 0 no HEAD 3efc0eae7, incluindo os reparos da tentativa-0004. Pacote temporário 20261125.1158.32 validado com quatro assets netstandard2.0, dependências e hash CIOT conferidos; DLL Release com 25 XSDs e duas configurações AACBS. Projeto/pacote rastreado restaurados/preservados, sete hashes sem divergências. O aviso NU1900 limita a prova de auditoria de vulnerabilidades do feed configurado, sem impedir build/pack. Nenhum teste unitário, consumo fiscal ou consumidor foi executado nesta verificação. Não houve commit.

Estado AACBS-005 mantido BLOCKED nos critérios reais. Esta prova complementar não reconcilia as chamadas anteriores nem substitui o aceite humano.
## Dados do atendimento informados pelo DEV — 25/11/2026

Atendimento **202601396763**, origem **Receita Atende**, data **25/11/2026**, serviço **Apuração Assistida**, status **Aguardando atendimento**. O DEV confirmou o endereço onde abriu e deve consultar o chamado: [Portal Tributação sobre Consumo — categoria 146](https://consumo.tributos.gov.br/lista-grupo?categoria=146). Os dados e o link estão centralizados no [registro do protocolo](encaminhamento-receita/README.md#protocolo-e-consulta-do-chamado). O horário de abertura não foi informado.

Registro baseado na mensagem do DEV, sem consultar o portal, enviar mensagem, chamar APIs ou alterar journals. Não há resposta da Receita registrada. O protocolo de atendimento não é tíquete fiscal nem comprova geração/ausência de DARF. AACBS-005 permanece BLOCKED nos critérios reais, sem nova autorização de consumo.

## Encerramento sem prova real de DARF — 30/11/2026

| Data | Etapa | De | Para | Registro |
|---|---|---|---|---|
| 2026-11-30 | AACBS-005 | BLOCKED | DELIVERED_FOR_REVIEW | DEV informou que a Receita não respondeu e determinou adiar DARF para encerrar o plano sem essa execução. Critério DARF real dispensado para este fechamento; entrega técnica submetida ao aceite final, com pagamentos/recolhimentos 404 e débitos sem itens como ressalvas ainda explícitas |

A [matriz vigente de fechamento](FECHAMENTO-2026-11-30.md) define o restante: aceite final do DEV com as limitações identificadas e commit dos registros quando solicitado. Não há implementação, teste, build ou empacotamento adicional previsto por esta alteração documental. Não houve nova execução fiscal, consulta ao portal ou alteração de dados privados. A mudança não reconcilia RAD-01, não libera repetição e não aprova automaticamente a etapa. Os registros anteriores de BLOCKED permanecem como histórico da exigência real então vigente.

## Aprovação final e encerramento técnico — 30/11/2026

| Data | Etapa | De | Para | Registro |
|---|---|---|---|---|
| 2026-11-30 | AACBS-005 | DELIVERED_FOR_REVIEW | APPROVED | DEV aprovou explicitamente a etapa e o encerramento técnico do plano, com DARFs reais adiados, pagamentos/recolhimentos sem prova real devido aos HTTP 404 e débitos reais somente com retorno vazio |

Aprovação recebida: "Aprovo o encerramento técnico da AACBS-005 e do plano AACBS, com DARFs reais adiados, pagamentos e recolhimentos sem comprovação real devido aos HTTP 404 e débitos reais validados somente com retorno vazio. Preserve as pendências e condições de retomada para tratamento futuro."

**Plano AACBS encerrado tecnicamente com ressalvas aprovadas.** Etapas 000 a 005 APPROVED. Não há sucessora automática nem execução técnica restante no escopo encerrado. Os [registros de fechamento](FECHAMENTO-2026-11-30.md) aguardam somente versionamento quando solicitado. Reconciliação da RAD-01, consultas ambíguas, PCONT elegível, débitos preenchidos e PRR permanecem pendências futuras, sem sucesso presumido, sem remoção dos journals e sem autorização de replay. Publicação e integração de consumidores permanecem fora do escopo.

## Incremento autorizado após o fechamento — 09/12/2026

| Data | Atividade | De | Para | Registro |
|---|---|---|---|---|
| 2026-12-09 | AACBS-DARF-ASYNC | — | IN_PROGRESS | DEV autorizou adaptar a DLL ao novo fluxo assíncrono de RAD/PCONT, XMLs, XSDs, serviços e testes offline, preservar RAD-01 e registrar evidências. Esclareceu que a compatibilidade com o formato antigo é dispensável, pois ainda não há consumidores de DARF |
| 2026-12-09 | AACBS-DARF-ASYNC | IN_PROGRESS | DELIVERED_FOR_REVIEW | Implementação/contratos atualizados, Debug 627 e INTEROP 637 sem falhas ou pulos, builds aprovados, achados corrigidos, revisão independente concluída; sem prova real, credenciais ou alteração da RAD-01 |

Esse incremento não é retomada fiscal automática da AACBS-005. As [evidências e a divisão de trabalho](evidencias/DARF-ASSINCRONO-2026-12-09/EXECUCAO.md) são independentes. O pedido original de implementação não autorizava chamadas reais, pagamento, alteração da RAD-01, publicação ou commit. As solicitações posteriores de versionamento e exemplos estão relacionadas na consolidação abaixo.

## Aceite do incremento e consolidação dos exemplos — 09/12/2026

| Data | Atividade | De | Para | Registro |
|---|---|---|---|---|
| 2026-12-09 | AACBS-DARF-ASYNC | DELIVERED_FOR_REVIEW | APPROVED | DEV aprovou expressamente a entrega offline e autorizou consolidar plano e evidências da DLL e dos exemplos já entregues. Preservar o histórico, as pendências reais e a RAD-01; sem chamadas reais, emissões, pagamentos ou publicação |

Aprovação recebida: "Aprovo a entrega offline AACBS-DARF-ASYNC. Consolide o plano e as evidências com as adaptações da DLL e os exemplos já entregues, preservando o histórico, as pendências reais e a RAD-01. Não faça chamadas reais, emissões, pagamentos ou publicação."

A [consolidação aprovada](evidencias/CONSOLIDACAO-APROVADA-2026-12-09/ENTREGA.md) relaciona os contratos, os resultados offline da DLL e as adaptações em C#, Object Pascal/Lazarus, xHarbour, Visual FoxPro e VB6, com fontes e commits. Os resultados anteriores permanecem vinculados às respectivas execuções; esta consolidação não repete testes ou builds nem transforma o prompt do UniNFe em prova de implementação.

Etapas AACBS-000 a AACBS-005 e incremento AACBS-DARF-ASYNC aprovados. Não há nova etapa ou aceite humano pendente para essas entregas offline. Reconciliação da RAD-01, cenários reais RAD/PCONT, pagamentos/recolhimentos, débitos com itens e PRR continuam sujeitos às condições de retomada documentadas; não existe autorização automática de consumo. Esta atualização documental não inclui commit.

## Pausa dos testes reais informada pelo DEV — 11/12/2026

DEV: "vou deixar para testar mais para frente. Por hora vamos pausar." Em seguida, determinou anotar a pausa e o PCONT HTTP 403 sem recibo confirmado, preservar pendências/retomada e não fazer chamadas reais ou novas emissões. Solicitou o versionamento documental no ticket corrente ID #190456. O [registro de 11/12](evidencias/PAUSA-TESTES-REAIS-2026-12-11/REGISTRO.md) diferencia essa tentativa dos cenários históricos e da RAD-01. Este evento não é transição de aceite: as entregas técnicas continuam `APPROVED`; os testes reais ficam pausados, sem retomada automática.

## Incremento PRR autorizado — 12/12/2026

| Data | Atividade | De | Para | Registro |
|---|---|---|---|---|
| 2026-12-12 | AACBS-PRR | — | IN_PROGRESS | DEV autorizou adaptar a DLL e os cinco exemplos às rotas PRR publicadas em 11/12, com seleção explícita de ambiente, testes e documentação offline. UniNFe excluído deste checkout; pacote e validação do consumidor ficam pendentes em tarefa separada. Sem credenciais, tráfego fiscal, emissões, pagamentos, commit, push ou publicação |
| 2026-12-12 | AACBS-PRR | IN_PROGRESS | DELIVERED_FOR_REVIEW | Debug 879 e INTEROP 889 casos AACBS sem falhas/pulos, builds aprovados, cinco exemplos com verificações nativas/simuladas aprovadas, roteiro sintético aprovado e revisão independente concluída. Produção e XML 1.00 preservados; dossiê com hashes/fontes. Pausa real, PCONT 403 e RAD-01 preservados; UniNFe/pacote/roteiro PRR real pendentes |

A [entrega própria](evidencias/PRR-2026-12-12/ENTREGA.md) registra fontes, responsáveis e verificações deste incremento. Os aceites AACBS-000 a AACBS-005 e AACBS-DARF-ASYNC não foram reabertos. O novo incremento está em `DELIVERED_FOR_REVIEW`; não há aprovação humana presumida nem liberação de sucessora. A publicação qualifica a URI, mas não comprova habilitação ou funcionamento real, não reconcilia tentativas anteriores e não muda os journals privados.

## Incremento de domínios autorizado — 14/12/2026

| Data | Atividade | De | Para | Registro |
|---|---|---|---|---|
| 2026-12-14 | AACBS-DOMINIOS | — | IN_PROGRESS | DEV autorizou aplicar estritamente os domínios atuais de origem/documento de débitos/créditos, com parser/XSD, testes offline e documentação. Dispensou compatibilidade com códigos antigos. Capturar somente dois HTMLs e dois JSON Schemas públicos; preservar XML 1.00, API/COM int, ni de oito/14 dígitos, rotas Produção/PRR, pausa de 11/12, PCONT HTTP 403 e RAD-01. Sem tráfego fiscal/token, credenciais/dados privados, alteração funcional de UniNFe/PRO, commit/push ou publicação pública; validação temporária de pacote/consumidor segue AGENTS.md e autorização local já registrada no chat |
| 2026-12-14 | AACBS-DOMINIOS | IN_PROGRESS | DELIVERED_FOR_REVIEW | Domínios exatos 23/5/13 aplicados no parser e XSDs, sem legado; 265 casos novos incluídos em 1.144 Debug/1.154 INTEROP aprovados, zero falhas/pulos. Pacote oficial DryRun e offline 20261214.1511.29 aprovados; 506 testes AACBS do UniNFe e builds Debug/Beta/Release passaram. Dez hashes finais e preservação de 21 referências/11 arquivos externos conferidos; revisão independente concluída, sem chamadas reais nem commit |

O [dossiê AACBS-DOMINIOS](evidencias/DOMINIOS-2026-12-14/ENTREGA.md) recebe os resultados efetivos do checkpoint integrado. Os estados e registros humanos anteriores não foram alterados. A [captura atual](fontes/2026-12-14/README.md) qualifica os domínios, sem provar respostas fiscais ou liberar retomada operacional. Não há aprovação humana presumida deste incremento.

## Correção da revisão dos domínios — 14/12/2026

| Data | Atividade | De | Para | Registro |
|---|---|---|---|---|
| 2026-12-14 | AACBS-DOMINIOS | DELIVERED_FOR_REVIEW | REWORK | DEV autorizou corrigir achados coerentes e repetir a revisão até não restarem problemas. Confirmada a falta das nove novas origens exclusivas de débito nos negativos de crédito |
| 2026-12-14 | AACBS-DOMINIOS | REWORK | IN_PROGRESS | Vetor negativo ampliado com 24/25/26/27/28/29/33/34/56, alimentando parser e schemas. Sem alteração funcional da DLL, pacote ou consumidor |
| 2026-12-14 | AACBS-DOMINIOS | IN_PROGRESS | DELIVERED_FOR_REVIEW | Duas classes afetadas: 292 casos Debug e 292 INTEROP aprovados, zero falhas/pulos. Evidências/contagens/checkpoint atualizados e estado corrente do README corrigido. Retorno à revisão técnica; o aceite humano e a pausa fiscal permanecem separados |

## Aceite consolidado e análise dos consumidores — 14/12/2026

| Data | Atividade | De | Para | Registro |
|---|---|---|---|---|
| 2026-12-14 | AACBS-PRR | DELIVERED_FOR_REVIEW | APPROVED | DEV autorizou registrar como aprovadas as entregas concluídas ainda pendentes de aceite. Aprovação offline; integração funcional PRR do UniNFe, roteiro e comprovação real permanecem para tratamento futuro |
| 2026-12-14 | AACBS-DOMINIOS | DELIVERED_FOR_REVIEW | APPROVED | Mesmo aceite explícito do DEV. Parser, XSDs, testes, documentação e correções de revisão concluídos, versionados em 8e175a0c4, a1beab1c3 e 545d65ce8. Pendências do consumidor e provas reais preservadas |
| 2026-12-14 | Complemento NI 8/14 de pagamentos/recolhimentos | Entregue com validação offline em 11/12 | APPROVED | Aceite do complemento concluído, com seus testes e limites originais; não constitui confirmação de mudança no schema oficial ou reconciliação das chamadas reais |
| 2026-12-14 | Complemento pagamentos/recolhimentos nos cinco exemplos | Entregue com validação offline em 11/12 | APPROVED | Aceite dos exemplos, interface e reparo da asserção Lazarus. O DEV fará depois a atualização da DLL/pacote no exemplo C# e sua disponibilização; nenhuma instalação COM foi confirmada nesta consolidação |

Autorização recebida: "Atualize a documentação do plano com tudo que foi feito e se tiver qualquer coisa pendente de aprovação minha, já pode atualizar como aprovado pq já avançamos muito bem. O que ainda tem de pendente, mantenha, vamos ver mais para frente. Terminado, já faz o commit no ticket. O exemplo em C# depois eu atualizo a DLL e subo ela."

A [consolidação documental](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ENTREGA.md) registra também a análise somente leitura do UniNFe e dos cinco exemplos e o [prompt para o consumidor](PROMPT-DOMINIOS-CONSULTAS-UNINFE.md). A existência desse prompt não comprova sua execução. Nenhum teste, build, pacote, publicação, alteração de consumidor, credencial ou journal real foi executado para este aceite. O commit desta documentação foi solicitado no ticket corrente `ID #190572`; não há autorização de push ou de consumo real.

## Adoção concluída pelo DEV e encerramento documental — 14/12/2026

O DEV informou: "Já atualizei a DLL no exemplo de C# e já instalei a nova DLL interop no computador. Só conferir e atualizar o plano e encerrar isso. Já atualizei no uninfe tbm, pode encerrar. Commits de ambos já foram feitos."

Foram encerradas as pendências de disponibilização/adoção do pacote corrigido no C# e no UniNFe, de instalação INTEROP e de implementação dos testes/documentação de domínios no consumidor. C# e os 21 arquivos de referência do UniNFe usam `20261214.1700.25`; commits `6c79c6f53` e `f549a26e`. Os testes e a documentação do consumidor estão em `bd0a8ca5` e `aaae1b71`. A DLL .NET do pacote e as saídas consultadas C# Debug/UniNFe coincidem por hash; a INTEROP registrada em COM 32/64 bits também contém os XSDs corrigidos. O [registro de adoção](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ADOCAO-PACOTE.md) identifica as versões, o resíduo antigo de C# Release e os limites da conferência.

Nenhuma suíte ou build foi reexecutado, nenhum COM foi ativado e nenhuma operação real foi feita para este encerramento. As contagens anteriores continuam históricas. Integração funcional PRR do UniNFe, roteiro PRR, melhorias opcionais dos exemplos e todas as pendências reais permanecem abertas; a pausa de 11/12, RAD-01 e PCONT HTTP 403 continuam vigentes. Os aceites técnicos permanecem `APPROVED`, sem nova aprovação necessária dessas entregas concluídas.
