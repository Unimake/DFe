# AACBS — Apuração Assistida da CBS

Plano de integração da DLL Unimake.DFe com as APIs de apuração assistida da Receita Federal. Elaborado em 12/11/2026, revisto em 24/11/2026 e consolidado com o aceite do DEV em 14/12/2026. As entregas offline concluídas, incluindo Produção Restrita, domínios atuais, NI 8/14 e os cinco exemplos, estão aprovadas. O histórico e a pausa de testes reais permanecem preservados.

**AACBS é a sigla deste domínio no plano aprovado.** Pastas e namespaces de código usam `AACBS`; esta pasta de planejamento usa `aacbs`.

**Comparação com Produção em 23/12/2026:** a pedido explícito do DEV, uma abertura de débitos na rota de Produção retornou **HTTP 503**, sem resposta contratual ou tíquete, após OAuth 200 e persistência cifrada do token em contexto separado. Nenhuma repetição; cadastro local permanece PRR e as três tentativas PRR foram preservadas. [Resultado e limites da comparação](evidencias/RETOMADA-DEBITOS-PRR-2026-12-23/ENTREGA.md#comparação-com-produção-autorizada-posteriormente).

**Reteste de 23/12/2026:** sem resposta ao protocolo **202601489805**, o DEV autorizou uma única nova abertura de débitos PRR. O token anterior estava expirado; OAuth retornou HTTP 200 e o novo token foi salvo cifrado antes do POST, que retornou novamente **HTTP 403**, sem tíquete confirmado. Três aberturas indeterminadas preservadas, sem repetição automática. [Evidência e validade do cache](evidencias/RETOMADA-DEBITOS-PRR-2026-12-23/ENTREGA.md).

**Retomada de 18/12/2026:** no teste .NET Framework autorizado pelo DEV, OAuth retornou HTTP 200 e o token foi persistido no cache DPAPI antes da abertura de débitos PRR. A primeira abertura retornou **HTTP 403 com resposta incompatível**, sem tíquete confirmado. Uma única nova abertura, expressamente autorizada mesmo sem reconciliação da anterior, reutilizou o token válido e retornou novamente 403. O journal preserva as duas tentativas em `AberturaAmbigua`, sem repetição automática. O DEV registrou o chamado **202601489805**; aguardar resposta da Receita, com status formal ainda não informado. [Resultado, protocolo e condições de retomada](evidencias/RETOMADA-DEBITOS-PRR-2026-12-18/ENTREGA.md)

**Retomada de 17/12/2026:** o DEV liberou testar débitos em PRR e remover os bloqueios locais de ambiente, cooldown e quota. A configuração protegida e os testes offline passaram. Duas tentativas reais explicitamente solicitadas receberam **HTTP 429 no OAuth**, inclusive após remover a espera local, antes de qualquer POST fiscal; nenhum tíquete novo de débitos foi obtido e não houve repetição automática. O [resultado e as condições de retomada](evidencias/RETOMADA-DEBITOS-PRR-2026-12-17/ENTREGA.md) não comprovam falha do endpoint de débitos. Demais famílias e pendências reais permanecem separadas.

**Atualização posterior ao aceite de 14/12 — adoção encerrada:** o DEV atualizou e versionou o pacote `20261214.1700.25` no exemplo C# (`6c79c6f53`) e no UniNFe (`f549a26e`), e instalou a INTEROP. Foram conferidos as referências, os binários consultados e o registro COM 32/64 bits, incluindo os XSDs com os domínios corrigidos. Os testes/documentação de domínios do UniNFe também estão versionados. Essas pendências de atualização estão encerradas; PRR funcional, roteiro, melhorias opcionais e provas reais permanecem separadas. A saída Release antiga do C# é identificada como artefato residual, sem novo build nesta conferência. [Verificação e limites do encerramento](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ADOCAO-PACOTE.md)

**Aceite consolidado de 14/12/2026:** o DEV aprovou todas as entregas offline concluídas que ainda aguardavam seu aceite. O [PDCA](PDCA.md) registra `APPROVED` para PRR e domínios, além do aceite dos complementos de NI e exemplos. A [consolidação](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ENTREGA.md) preserva as evidências e as pendências no momento do aceite; seu [complemento de adoção](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ADOCAO-PACOTE.md) encerra posteriormente a atualização feita pelo DEV. Nenhuma tarefa futura ou prova real ausente é declarada concluída.

**Incremento AACBS-DOMINIOS de 14/12/2026, aprovado:** o DEV autorizou aplicar estritamente os domínios atuais de origem/documento em débitos e créditos e dispensou compatibilidade com os códigos antigos. A [captura de quatro fontes públicas](fontes/2026-12-14/README.md) confirma coincidência entre tabelas HTML 1.5 e enums JSON atuais. O [contrato](contratos/CONSULTAS.md#débitos-e-créditos) separa as 23 origens de débito das cinco de crédito e usa os 13 documentos atuais nas duas famílias, rejeitando os removidos. API/COM continuam com `int`, XML `1.00` e `ni` de oito/14 dígitos. O [dossiê](evidencias/DOMINIOS-2026-12-14/ENTREGA.md) reúne os resultados efetivos da validação offline, da correção de cobertura após revisão e o aceite posterior; o histórico permanece no [PDCA](PDCA.md). Não há prova real nova ou liberação para retomar consumo.

**Incremento PRR de 12/12/2026, aprovado em 14/12:** as oito operações tiveram suas rotas de Produção Restrita publicadas em 11/12 e capturadas em 12/12. Produção continua em `https://api.receitafederal.gov.br/apuracao-cbs/v2`; PRR usa `https://api.receitafederal.gov.br/prr-apuracao-cbs/v2`. A seleção é explícita: `TipoAmbiente.Producao=1` e `TipoAmbiente.Homologacao=2`, respectivamente. O emissor de ambos permanece `POST https://api.receitafederal.gov.br/token`; o download usa a URL assinada do ambiente original, sem Bearer. A [matriz](MATRIZ-APIS.md), a [captura](fontes/2026-12-12/README.md) e o [dossiê](evidencias/PRR-2026-12-12/ENTREGA.md) registram o contrato, a verificação offline e o aceite posterior no [PDCA](PDCA.md).

O relato do DEV de encerramento de Beta em 14/12 não altera as URLs de produção e não comprova funcionamento de PRR. A pausa de 11/12, o PCONT HTTP 403 sem recibo confirmado e a RAD-01 indeterminada continuam vigentes. O UniNFe está excluído da implementação neste checkout; sua [pendência concreta de configuração, retomada e validação com pacote novo](PENDENCIA-PRR-UNINFE.md) fica separada.

O desenvolvedor fornecerá XML e receberá XML. A DLL cuidará de autenticação, parâmetros HTTP, JSON, download e conversão. A aplicação consumidora guardará os tíquetes e controlará quando consultar a situação ou baixar o resultado. O primeiro escopo é CBS; IBS depende de documentação própria e de nova autorização de escopo.

O catálogo tem **dez serviços**, incluindo as quatro aberturas de consulta, as duas aberturas DARF, situação, link, autenticação e download externo. O XML de envio e retorno usa a versão Unimake `1.00`. Os seis JSON Schemas oficiais documentam os arquivos JSON da Receita. [Matriz de APIs](MATRIZ-APIS.md) · [Catálogo XML](contratos/CATALOGO-XML.csv)

**Estado consolidado em 09/12/2026: entrega original e incremento offline aprovados pelo DEV.** A adaptação dos DARFs assíncronos RAD e PCONT usa CNPJ base de oito dígitos e confirma a abertura com tíquete e estimativa em HTTP 201. A aplicação controla situação, link e download do resultado final. O aditivo prevalece para os DARFs; o contrato síncrono permanece somente como histórico da entrega de novembro. As provas offline não comprovam disponibilidade operacional atual nem reconciliam a RAD-01. [PDCA e aceite](PDCA.md) · [Consolidação e exemplos](evidencias/CONSOLIDACAO-APROVADA-2026-12-09/ENTREGA.md) · [Contrato DARF](contratos/DARF.md) · [Entrega e resultados offline](evidencias/DARF-ASSINCRONO-2026-12-09/ENTREGA.md)

Em 11/12/2026, o DEV autorizou aceitar oito ou 14 dígitos ASCII no `ni` da raiz dos retornos de pagamentos e recolhimentos. A DLL preserva o texto recebido e confere os oito primeiros dígitos com o CNPJ base do pedido, como em débitos e créditos. A extensão é uma compatibilidade da Unimake diante do retorno relatado pelo DEV. As fontes oficiais de pagamentos e recolhimentos descrevem oito dígitos. [Contrato das consultas](contratos/CONSULTAS.md) · [Dossiê de 11/12](evidencias/NI-PAGAMENTOS-RECOLHIMENTOS-2026-12-11/ENTREGA.md)

O DEV configurou as chaves e o modo local de verificação passou na preparação original. O PDCA registra as aprovações das etapas e o roteiro local documenta a proteção dos dados e a retomada. [PDCA](PDCA.md) · [Acesso local](ACESSO-LOCAL.md)

**Atualização de 11/12/2026: testes reais pausados por decisão do DEV.** Foi relatada uma abertura PCONT no TreinamentoDLL com HTTP fiscal 403 e resposta incompatível, sem recibo/tíquete confirmado. A autorização da credencial fornecida por um cliente ainda não foi verificada; geração e ausência de processamento não estão comprovadas. O [registro da pausa, pendências e condições de retomada](evidencias/PAUSA-TESTES-REAIS-2026-12-11/REGISTRO.md) preserva também o relato de pagamentos 502, os 404 históricos e a RAD-01. As entregas técnicas aprovadas permanecem aprovadas; não executar chamadas ou emissões durante a pausa.

A especificação vigente reúne catálogo de raízes, matrizes por campo e critérios adotados nas divergências entre fontes. As duas capturas mantêm seus próprios hashes e registram as versões qualificadas antes e depois da mudança nos DARFs. [Especificação](contratos/ESPECIFICACAO.md) · [Captura de 24/11](fontes/2026-11-24/README.md) · [Captura de 09/12](fontes/2026-12-09/README.md)

## Encerramento da entrega original

A [consolidação técnica da AACBS-005](ENCERRAMENTO-TECNICO.md) reúne o entregue, os checkpoints e todas as pendências reais. O [material para a Receita](encaminhamento-receita/README.md) reúne os 404 de RAD/pagamentos/recolhimentos e anexos sanitizados mínimos. O atendimento **202601396763**, de 25/11/2026, recebeu resposta de manutenção em 04/12, fornecida pelo DEV em 09/12; o status formal posterior não foi informado. O [link de consulta e os dados do protocolo](encaminhamento-receita/README.md#protocolo-e-consulta-do-chamado) estão registrados. A versão completa preparada está cifrada localmente; o Codex não enviou mensagem. Em 30/11/2026, o DEV adiou os DARFs reais para encerrar sem essa prova. O DEV aprovou explicitamente o encerramento técnico da AACBS-005 e do plano em 30/11/2026, com todas essas ressalvas; o [PDCA](PDCA.md) registra APPROVED. O [fechamento aprovado e a matriz de pendências futuras](FECHAMENTO-2026-11-30.md) preservam as condições de retomada; PRR permanece adiada, sem replay ou nova emissão.
## Entrada e retomada

1. Ler [PDCA.md](PDCA.md), a única fonte de status e aprovações.
2. Ler [PLANO.md](PLANO.md) e [DECISOES.md](DECISOES.md).
3. Consultar [FONTES-E-REQUISITOS.md](FONTES-E-REQUISITOS.md), [MATRIZ-APIS.md](MATRIZ-APIS.md) e [ARQUITETURA-E-TESTES.md](ARQUITETURA-E-TESTES.md).
4. Seguir [AGENTES.md](AGENTES.md) para distribuir o trabalho da etapa autorizada.
5. Ao entregar uma etapa, registrar seu dossiê conforme [EVIDENCE-TEMPLATE.md](EVIDENCE-TEMPLATE.md), atualizar o PDCA e aguardar o DEV.

Uma aprovação explícita do DEV da etapa N libera a etapa N+1, conforme sua instrução. Aprovação e início são registros separados; não é necessária uma segunda confirmação para iniciar a sucessora já liberada. A entrega de um agente nunca equivale a aprovação humana.

## Entregas abrangentes

| Etapa | Resultado |
| --- | --- |
| AACBS-000 | Plano, decisões estruturais, inventário inicial, agentes e requisitos para testes reais. |
| AACBS-001 | Fontes qualificadas e especificação completa dos contratos API/XML/XSD, ainda sem implementação. |
| AACBS-002 | Classes XML, schemas de envio e retorno, validação central e testes de contratos. |
| AACBS-003 | Autenticação e infraestrutura API, com o fluxo de débitos validado offline e depois no ambiente real liberado. |
| AACBS-004 | Demais consultas e dois DARFs no contrato então síncrono, com cobertura controlada e testes reais incrementais conforme os cenários habilitados. |
| AACBS-005 | Consolidação das evidências reais, compatibilidade, empacotamento oficial, documentação e revisão final. |
| AACBS-DARF-ASYNC | Contrato assíncrono RAD/PCONT, XMLs/XSDs, serviços e testes offline; aceite explícito em 09/12/2026. |
| AACBS-PRR | Seleção explícita Produção/PRR na DLL e nos cinco exemplos, rotas e verificações offline; aceite em 14/12/2026. |
| AACBS-DOMINIOS | Origens distintas por família e documentos atuais, parser/XSD, testes e documentação; aceite em 14/12/2026. |

Na entrega de novembro, a AACBS-005 registrou 499 testes Debug, 509 INTEROP, compatibilidade NI de créditos aprovada em 25/11/2026, original com 27 créditos validado localmente, COM nativo e pacote oficial em DryRun. A prova real de pagamentos, recolhimentos e DARFs permaneceu limitada conforme o dossiê. O guia atualizado reúne os dez serviços e 26 XMLs sintéticos. [Dossiê da AACBS-005](evidencias/AACBS-005/tentativa-0001/ENTREGA.md) · [Guia de uso](uso/README.md)

## Exemplos adaptados ao contrato assíncrono

As cinco linguagens já têm as duas aberturas DARF, pagamento total/parcial e continuidade explícita pelas famílias de arquivo 5 e 6. Os testes dos exemplos usam dados sintéticos e execução simulada. A [consolidação](evidencias/CONSOLIDACAO-APROVADA-2026-12-09/ENTREGA.md) identifica commits, verificações e limites de cada entrega.

Em 11/12/2026, os cinco aplicativos receberam também as consultas de pagamentos e recolhimentos, com botões/menu e continuação manual pelas famílias 3 e 4. As seis famílias estão disponíveis, com o CNPJ-base de envio preservado em oito dígitos e o XML de retorno integral. A [entrega dos exemplos](evidencias/EXEMPLOS-PAGAMENTOS-RECOLHIMENTOS-2026-12-11/ENTREGA.md) registra os testes offline e a referência NuGet temporária do C#; não constitui nova prova real da API nem altera as pendências históricas.

| Linguagem | Guia do exemplo |
|---|---|
| C# | [AACBS](../../Exemplos/CSharp/AACBS/README.md) |
| Object Pascal/Lazarus | [AACBS](../../Exemplos/ObjectPascal/README-AACBS.md) |
| xHarbour | [AACBS](../../Exemplos/xharbour/Unimake.DFe/README-AACBS.md) |
| Visual FoxPro | [AACBS](../../Exemplos/VFP/TreinamentoUnimake/README-AACBS.md) |
| VB6 | [AACBS](../../Exemplos/VB6/Aplicativo%20de%20exemplo%201/README-AACBS.md) |

O [prompt de adaptação do UniNFe](PROMPT-ADAPTACAO-DARF-ASSINCRONO-UNINFE.md) é uma orientação para o outro projeto. Sua presença não comprova a execução da integração, que não foi verificada nesta consolidação. Nenhum consumidor ou pacote foi alterado aqui.

A análise somente leitura de 14/12 confirmou que os cinco exemplos preservam os códigos e o XML retornados pela DLL, sem listas locais de origem/documento. Não exigem adaptação funcional por essa correção. Depois dessa análise, o DEV atualizou o C# para `20261214.1700.25` e instalou a INTEROP, conferidos no [encerramento da adoção](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ADOCAO-PACOTE.md). Ajustes dos READMEs e cobertura de XMLs preenchidos nos mocks ficam como melhorias futuras. A [análise inicial](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ENTREGA.md#exemplos-de-uso-da-dll) conserva o retrato anterior à atualização.

No UniNFe, o fluxo de arquivos já usa a DLL para validar os domínios. A adoção permanente de `20261214.1700.25`, os testes específicos e a documentação de domínio/retomada estão versionados; o [prompt dessa tarefa](PROMPT-DOMINIOS-CONSULTAS-UNINFE.md) fica como referência da implementação. A [conferência posterior](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ADOCAO-PACOTE.md) não repetiu testes/builds e não declara uma nova contagem. A prova anterior de 506 testes e três builds pertence ao pacote offline; a integração funcional PRR continua registrada separadamente.

## Evidências e histórico

Os relatos abaixo identificam os resultados e impedimentos de cada tentativa. Os bloqueios e as revisões então pendentes foram preservados como histórico; o estado das entregas é o registrado no PDCA e na síntese inicial.

- AACBS-000: [plano inicial](evidencias/AACBS-000/tentativa-0001/ENTREGA.md) e [revisão das fontes e acesso](evidencias/AACBS-000/tentativa-0002/ENTREGA.md).
- AACBS-001: [contratos qualificados](evidencias/AACBS-001/tentativa-0001/ENTREGA.md).
- AACBS-002: [serialização e XSDs](evidencias/AACBS-002/tentativa-0001/ENTREGA.md) e [correções do ticket ID #189855](evidencias/AACBS-002/tentativa-0002/ENTREGA.md).
- AACBS-003: [ciclo real de débitos](evidencias/AACBS-003/tentativa-0001/ENTREGA.md), [correções e compatibilidade COM](evidencias/AACBS-003/tentativa-0002/ENTREGA.md) e [diagnóstico OAuth](evidencias/AACBS-003/tentativa-0003/ENTREGA.md). O retorno real de débitos veio vazio; grupos com itens têm cobertura sintética.
- AACBS-004: [demais serviços e testes reais incrementais](evidencias/AACBS-004/tentativa-0001/ENTREGA.md) e [correções de roteiro e webhooks](evidencias/AACBS-004/tentativa-0002/ENTREGA.md). A aprovação posterior permite a consolidação na 005; não transforma as limitações de 404 e DARF em testes reais aprovados.

A [pesquisa dos ambientes](evidencias/AACBS-003/tentativa-0001/PESQUISA-AMBIENTES.md) registra a ausência de rota PRR oficialmente qualificada naquele momento. A publicação posterior foi qualificada no [incremento de 12/12](evidencias/PRR-2026-12-12/ENTREGA.md). Produção Beta foi explicitamente autorizada pelo DEV na etapa original; essa autorização não supera a pausa real de 11/12. Antes de qualquer emissão real RAD/PCONT, o cenário e os parâmetros continuam sujeitos à confirmação específica. Nenhum pagamento será executado. Este escopo não publica pacote nem altera UniNFe ou PRO.

Em 25/11/2026, o DEV determinou preservar a [pesquisa aprofundada de Produção Restrita](evidencias/PESQUISA-PRR-2026-11-25/RESULTADO.md) e retomá-la depois, mantendo a continuidade em **Produção Beta**. O dossiê reúne [fontes e canais oficiais](evidencias/PESQUISA-PRR-2026-11-25/ORIGENS-PUBLICAS.md), [verificação local sanitizada](evidencias/PESQUISA-PRR-2026-11-25/VERIFICACAO-LOCAL.json), [roteiro de confirmação sem DARF](evidencias/PESQUISA-PRR-2026-11-25/ACESSO-SEM-DARF.md) e [solicitação técnica pronta, não enviada](evidencias/PESQUISA-PRR-2026-11-25/SOLICITACAO-TECNICA.md). A ausência de URL descrita ali é histórica e foi superada documentalmente pela publicação de 11/12; acesso PRR real continua sem comprovação e pausado.

Logs só entram quando comprovam o resultado. Credenciais, tokens, tíquetes, links temporários e dados fiscais reais ficam protegidos sob `.local/aacbs`, ignorados pelo Git; não pertencem ao dossiê.

A [retomada AACBS-005, tentativa-0002](evidencias/AACBS-005/tentativa-0002/ENTREGA.md) foi autorizada para investigar os 404 e preparar cenários DARF. O CNPJ atual não tem saldo PCONT, conforme informado pelo DEV; a cobertura complementar offline foi entregue com cinco casos aprovados em Debug e INTEROP, enquanto uma massa real elegível fica pendente. Emissão continua dependendo de confirmação específica. O PDCA identifica o estado corrente; a entrega da tentativa-0001 permanece como histórico validado.
A [RAD-01, tentativa-0003](evidencias/AACBS-005/tentativa-0003/ENTREGA.md), foi expressamente autorizada pelo DEV e executada uma vez. Recebeu HTTP 404 sem retorno fiscal validado; o journal protege o resultado indeterminado e bloqueia repetição. Isso bloqueou a prova real naquela tentativa; depois, o DEV aprovou o encerramento técnico com essa ressalva e adiou a prova fiscal. A reconciliação continua pendente. Nenhum pagamento foi executado.

Os [reparos da revisão consolidada](evidencias/AACBS-005/tentativa-0004/ENTREGA.md) corrigiram a atualização/verificação do acesso local e a contagem de espaços em chaves XML. Seus testes offline integraram o encerramento aprovado de novembro; as ressalvas reais permanecem preservadas.


O [DryRun oficial após os reparos](evidencias/AACBS-005/tentativa-0005/ENTREGA.md) passou em 25/11/2026, com assets, dependências e recursos AACBS conferidos, sem publicação ou instalação naquela execução. Essa prova pertence ao checkpoint de novembro e não é uma nova validação de empacotamento do incremento de dezembro.
