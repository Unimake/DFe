# Decisões e premissas AACBS

Registro inicial de 12/11/2026, revisado em 24/11/2026. A aprovação das etapas fica no [PDCA.md](PDCA.md); esta lista não a substitui.

Os registros anteriores preservam as fontes e condições de cada data. Para seleção de ambiente e URLs, a [decisão PRR de 12/12](#seleção-explícita-produçãoprr-e-incremento-offline--12122026) e a [matriz vigente](MATRIZ-APIS.md) prevalecem sobre a falta de rota qualificada documentada até novembro. A aprovação da entrega nova e a pausa dos reais permanecem separadas.

## Decisões explícitas do DEV

| ID | Decisão | Consequência |
| --- | --- | --- |
| D01 | O DEV usa XML; a DLL transforma o que a API necessita e entrega os retornos em XML. | Contratos públicos tipados e XSDs para envios e retornos, incluindo respostas intermediárias e finais. |
| D02 | Deve existir um serviço por endpoint. | Cobrir o catálogo qualificado: atualmente oito operações de negócio, autenticação auxiliar e download externo, conforme a matriz. |
| D03 | A aplicação controla espera e retomada; guarda tíquetes e decide quando consultar ou baixar. | Serviços individuais, sem polling ou persistência de fluxo dentro da DLL. Resposta escolhida na entrevista inicial. |
| D04 | O primeiro plano implementará CBS deste conjunto oficial; IBS fica como expansão dependente de documentação própria. | Não criar classes, endpoints ou contratos IBS por analogia. Resposta escolhida na entrevista inicial. |
| D05 | Somente o DEV aprova cada etapa; aprovar uma libera a execução da próxima. | Entrega técnica para revisão não inicia a sucessora. A aprovação permite iniciar sem nova confirmação ritual. |
| D06 | Etapas abrangentes, testes durante a produção e evidências suficientes, sem burocracia excessiva. | Seis etapas no total, um dossiê por tentativa, matriz de cobertura e testes por responsabilidade. |
| D07 | Agentes podem trabalhar em paralelo, com modelos adequados para economizar sem perder qualidade. | Orquestrador, implementador, autor de testes e executor; revisão independente usa um slot liberado. |
| D08 | O CIOT é a referência, sem a organização de provedores para este domínio. | Aproveitar contrato observável e transporte; regras CBS permanecem próprias. |
| D09 | Devem existir testes reais de consumo, com requisitos documentados para o DEV providenciar acesso. | Prova real separada da offline; na revisão atual, distribuída nas etapas 003/004 e consolidada na 005. |
| D10 | Em 24/11, DEV solicitou revisar o plano diante das atualizações do site e informou que já tem as chaves para testes. | Revisar a AACBS-000 em nova tentativa e preparar acesso local, sem inventar aprovação das etapas. |
| D11 | DEV quer que a equipe teste diretamente sem depender de participação manual contínua. | Preparação única das chaves e autonomia de execução/correção dentro da etapa, ambiente, cenários e limites liberados; preservar os gates humanos existentes. |
| D12 | DEV: "Aprovo a AACBS-000 e libero a execução da AACBS-001." | Aprovação da tentativa-0002 e início documental da AACBS-001 registrados separadamente no PDCA. |
| D13 | DEV informou ter preparado as chaves para Produção Restrita e solicitou conferência. | Verificação local passou sem exibir valores; não se confunde com token, permissão ou funcionamento remoto. |
| D14 | DEV: "Aprovo a AACBS-002 e libero a execução da AACBS-003. Pode seguir conforme o plano." | Etapa 002 aprovada após correções e nova revisão; etapa 003 liberada, sem autorização para 004. |
| D15 | DEV não encontrou endereço PRR e solicitou pesquisa dos ambientes. | Pesquisa oficial da AACBS-003 confirma ambientes distintos e credenciais compartilháveis; não qualificou rota PRR nem autoriza mudar silenciosamente para Beta. |
| D16 | DEV autorizou explicitamente os testes em Produção Beta após a pesquisa dos ambientes. | Atualizar somente metadados locais, preservar credencial DPAPI e retomar autenticação/débitos da AACBS-003; manter limites locais e DARF desabilitado. Aprovações entre etapas continuam vigentes. |
| D17 | DEV aprovou compatibilidade 8/14 somente no ni do retorno de débitos, após constatar divergência real Beta. | Preservar ni integral no XML; para 8 comparar com a base enviada, para 14 comparar seus primeiros 8. Outra raiz/tamanho/tipo permanece inválido; envio e demais famílias continuam com 8. |
| D18 | Em 25/11/2026, após a pesquisa aprofundada de PRR, DEV: "Anota tudo isso que vc já pesquisou no plano para não perdermos. Vamos seguir da forma que já estamos fazendo e depois retomamos isso." | Preservar a pesquisa e seu ponto de retomada; continuar em Produção Beta no escopo já autorizado. Investigação/habilitação PRR adiada, sem bloquear Beta, sem inferir URLs, revogar chaves ou emitir DARF. Gates humanos e confirmação específica dos cenários DARF permanecem. Ver [registro e retomada](evidencias/PESQUISA-PRR-2026-11-25/RESULTADO.md). |

## Propostas técnicas desta entrega

Estas decisões integram o plano e os contratos aprovados nas etapas 000/001/002, com o aditivo NI 8/14 expressamente aprovado durante a AACBS-003. Essa etapa foi entregue para revisão humana; restrições de fontes e cenários reais permanecem explícitas.

- **AACBS — Apuração Assistida da CBS** como sigla, `docsplan/aacbs` para planejamento e `AACBS` para diretórios/namespaces do domínio.
- Namespace XML Unimake e versão do XML independentes da versão HTTP; valores definitivos na AACBS-001.
- Autenticação preparada pela DLL, com credenciais na configuração apropriada; serviço auxiliar também especificado. O uso habitual não exige que o DEV conheça JSON ou gerencie tokens.
- Fluxo inicial sem webhook hospedado: `urlRetorno` vazia e consultas explícitas de situação. Hospedar um servidor de webhook exige outro escopo; a existência desse recurso opcional não impede a integração CBS completa.
- XSDs próprios e mappers explícitos para preservar semântica, identificadores, valores, datas, grupos repetidos e erros. Não aplicar códigos ANTT ou cStat às respostas CBS.
- Testes reais incrementais depois da prova offline de cada fluxo nas etapas 003/004; pacote e consolidação na 005, sem repetir solicitações já comprovadas por rotina. Nenhum outro repositório é editado automaticamente.
- Dez serviços no catálogo atual, incluindo dois DARFs síncronos. Geração real de DARF exige cenário habilitado separadamente; não há pagamento de guia/PIX neste plano.
- Preparador local Windows guarda o ClientSecret cifrado por DPAPI em `.local/aacbs/credenciais.local.clixml`; metadados em `configuracao.local.json`. Somente suporte de testes lê esses arquivos. A DLL recebe `Configuracao` em memória do consumidor.

Os contratos da AACBS-001 foram aprovados pelo DEV em 24/11/2026, incluindo expressamente as propostas para datas e retorno global do DARF RAD, conforme o PDCA. A [ESPECIFICACAO.md](contratos/ESPECIFICACAO.md) define namespace Unimake, XML 1.00, catálogo de 24 raízes e dez serviços, campos/tipos/cardinalidades, `Result` concreto para download e erro local sem código remoto falso. A aprovação preserva as restrições PRR e as divergências documentadas das fontes.

## Retomada das pendências da AACBS-005 — 25/11/2026

O DEV autorizou investigar HTTP 404 de pagamentos/recolhimentos e preparar cenários reais RAD/PCONT em Produção Beta, confirmando os parâmetros antes de emitir qualquer DARF. Ao pedir um PA elegível para PCONT, informou que o CNPJ configurado não tem saldo e solicitou avançar nos testes possíveis; providenciará depois outra empresa para ampliar as provas reais. A [tentativa-0002 da AACBS-005](evidencias/AACBS-005/tentativa-0002/ENTREGA.md) registra a investigação e cobertura complementar. Não inferir saldo PCONT de créditos, nem emitir para descobrir elegibilidade.
## Fatos verificados que limitam as escolhas

As fontes e os links detalhados estão em [FONTES-E-REQUISITOS.md](FONTES-E-REQUISITOS.md).

- As respostas de abertura, situação, link e arquivo final são contratos distintos. Aceitar uma solicitação não significa obter a apuração final.
- A fonte indicada pelo DEV documenta CBS. Não há contrato IBS nesse inventário.
- As páginas atuais descrevem APIs v2. O manual de plataforma de maio/2026 ajuda a localizar geração de credenciais, mas contém rotas e limites de negócio antigos.
- Em 13/11 foram publicados dois DARFs síncronos e revisão 1.3 das quatro consultas, com seis JSON Schemas de retorno. Mudaram nomes, tipos e cardinalidades; divergências antigas corrigidas permanecem somente no histórico de 12/11.
- A página de download deixou de publicar PRR sem alterar sua versão declarada. As fontes atuais de negócio não permitem preencher automaticamente endpoints de produção restrita.
- O manual primário Receita Integra 1.4, de 17/07/2026, informa validade de uma hora, limite de dois tokens/hora e cache obrigatório. Isso exige reutilização entre execuções dos testes, além do isolamento de identidade/ambiente.
- O portal permite geração de ClientId/ClientSecret. Exigir certificado A1/mTLS na chamada CBS ainda não é uma conclusão sustentada pela documentação examinada.
- O CIOT fornece serviços públicos pequenos e um fluxo reutilizável; particularidades de provedor, códigos e namespace ANTT não pertencem ao novo domínio.
- A base XML já obtém namespace de `XmlRoot`; uma mudança global nessa classe não é pré-requisito presumido.
- O transporte/parser comum materializa JSON e possui comportamentos genéricos que exigem auditoria; sua conversão automática para uma raiz `temp` não é, sozinha, o contrato XML público requerido.
- Builds compartilham saídas de compilação e documentação. Haverá um único executor por checkout.

## Hipóteses e método de validação

| Hipótese/proposta | Como validar | Limite |
| --- | --- | --- |
| O transporte existente atende às operações CBS com mudanças locais. | Executar a trilha completa com executor controlado e avaliar parsing de respostas e download. | AACBS-003; alteração comum exige regressões proporcionais. |
| A autenticação pode ser integrada sem certificado obrigatório. | Obter o manual Receita Integra vigente e qualificar o contrato, depois testar acesso real. | Não codificar requisito de certificado por suposição na AACBS-001. |
| A empresa fornecida terá dados suficientes para testar as famílias. | Verificar acesso com a configuração preparada; distinguir retorno vazio válido de massa real com itens e qualificar cenários DARF. | Antes dos reais de AACBS-003/004. |
| O consumo de memória atual é suficiente para o volume representativo. | Teste sintético de volume com medição e, quando possível, contagens reais sanitizadas. | AACBS-004/005; não prometer escala ilimitada. |

## Divergências e bloqueios conhecidos

O POST OAuth foi qualificado documentalmente pelo manual oficial do mesmo emissor (DeRE 1.0.2), sem chamada real. A especificação resolve as formas de XML de maneira explícita para revisão: variantes de data preservadas, CNPJ DARF com 14 dígitos e retorno RAD global sem inferir cada item. URLs PRR, semântica completa do lote real, limites/idempotência e contrato do PDF seguem como restrições documentadas nas fontes e na especificação comum. Não escolher silenciosamente a interpretação mais conveniente para fazer um teste passar.

O acesso local e a obtenção de token não comprovam funcionamento fiscal. Critério de conclusão será a matriz de cenários demonstrados e limitações aprovadas, sem prometer ausência absoluta de bugs ou controlar a disponibilidade da Receita.

Se uma fonte mudar, registrar o impacto nos contratos já aprovados e levar ao DEV uma alteração concreta. Questões de implementação reversíveis podem ser resolvidas pelo responsável técnico dentro do contrato aprovado; não reabrir decisões do DEV sem evidência nova.

## Autorização pontual RAD-01 — 25/11/2026

O DEV revisou CNPJ/chave/opção no visualizador local e confirmou: "Sim. Confirmo. Acabei de pesquisar para ver." A confirmação se refere a uma única tentativa RAD-01 em Produção Beta, PAGAMENTO_TOTAL, vinculada ao SHA-256 D663880BB7351232C3896C18BD5D60F16B1A42E41D3C259F3E6294F74056F4D1. Não autoriza pagamento, PCONT ou reenvio. A [execução](evidencias/AACBS-005/tentativa-0003/ENTREGA.md) recebeu HTTP 404 sem retorno fiscal validado, ficou indeterminada e exige reconciliação antes de qualquer nova emissão.
## Consolidação para encaminhamento — 25/11/2026

O DEV determinou consolidar o encerramento técnico com pendências reais explícitas e preparar a solicitação à Receita para reconciliar RAD-01 e esclarecer os 404 de RAD, pagamentos e recolhimentos. Proibiu repetir chamadas, emitir novos DARFs e enviar mensagens externas; o material deve ficar pronto para encaminhamento pelo próprio DEV. A [consolidação](ENCERRAMENTO-TECNICO.md) e o [guia de envio](encaminhamento-receita/README.md) registram a entrega. A orientação não aprova integralmente a etapa, não reconcilia as tentativas e não libera novo consumo. O responsável pelo contato é o DEV; a equipe técnica retomará a análise quando houver resposta ou massa autorizada, conforme os critérios documentados.
## Adiamento de DARF real para encerramento — 30/11/2026

O DEV informou ausência de resposta da Receita e determinou: "Anote no plano para fazermos o DARF em outro momento e vamos encerrar o plano sem ele." A prova real de RAD/PCONT deixa de ser condição de encerramento deste plano. Implementação e provas offline permanecem entregues. Não remover serviços, schemas, XMLs, journals ou bloqueios; a RAD-01 continua indeterminada e exige reconciliação antes de eventual reemissão. O cenário PCONT permanece futuro. Sem novas chamadas ou consulta ao atendimento.

O [fechamento atualizado](FECHAMENTO-2026-11-30.md) registra a exceção explícita e os passos restantes. Essa decisão não declara pagos/emitidos DARFs nem comprova pagamentos/recolhimentos reais. Essas consultas e débitos sem itens devem constar do aceite final com ressalvas do DEV. Não foi presumida aprovação integral da AACBS-005.
## Aceite final com ressalvas — 30/11/2026

O DEV aprovou explicitamente o encerramento técnico da AACBS-005 e do plano AACBS, incluindo DARFs reais adiados, pagamentos/recolhimentos sem comprovação real devido aos HTTP 404 e débitos reais validados somente com retorno vazio. Determinou preservar as pendências e condições de retomada para tratamento futuro. Aprovação e transição para APPROVED estão no PDCA; a matriz vigente está em [FECHAMENTO-2026-11-30.md](FECHAMENTO-2026-11-30.md).

A aprovação encerra o plano técnico com essas limitações aceitas; não comprova execução real ausente, não reconcilia RAD-01 e não autoriza novas emissões, pagamentos, publicação ou alterações em consumidores. Não foi realizado consumo fiscal, acesso privado, build, teste, pacote ou commit para registrar esta aprovação.

## Espera pelo esclarecimento dos HTTP 404 — 02/12/2026

O DEV informou que o atendimento **202601396763** está **em análise, sem resposta**. Após considerar a retomada do DARF, determinou aguardar o esclarecimento e a resolução dos HTTP 404 antes de preparar novos cenários ou executar testes reais. A decisão mantém o encerramento técnico aprovado e os bloqueios operacionais existentes. Não houve autorização para repetir a RAD-01, emitir outro DARF ou efetuar pagamento.

O [registro do atendimento](encaminhamento-receita/README.md) foi atualizado a partir da informação do DEV, sem consulta ao portal. A [retomada](ENCERRAMENTO-TECNICO.md#condições-de-retomada-e-responsáveis) continua exigindo a reconciliação da tentativa original e a confirmação específica dos parâmetros antes de eventual emissão. Nenhuma chamada à API, leitura de credenciais ou alteração de estado privado integrou este registro.

## Verificação da atualização dos DARFs — 09/12/2026

O DEV pediu verificar a atualização da Receita e forneceu a resposta de 04/12/2026 13:52. A resposta informa manutenção desde 02/12 e orienta acompanhar o restabelecimento; não confirma liberação em 08/12, causa dos 404 de novembro ou resultado da RAD-01. A [transcrição](encaminhamento-receita/RESPOSTA-2026-12-04.md) preserva o texto fornecido, sem consulta ao portal.

A [análise e as fontes capturadas](evidencias/RETOMADA-DARF-2026-12-09/RESULTADO.md) comprovam mudança documental de RAD/PCONT para fluxo assíncrono, com CNPJ8, novos payloads e recibo de abertura. A implementação antiga não está apta a esse fluxo. Este levantamento não altera código, contratos XML aprovados, estado APPROVED do fechamento, credenciais ou journals. Não houve teste fiscal real ou nova autorização de emissão. A adaptação deve ser definida e validada offline antes de eventual cenário real, preservando a reconciliação da RAD-01 e a confirmação prévia dos parâmetros pelo DEV.

## Autorização da adaptação offline, sem contrato legado — 09/12/2026

O DEV autorizou: "Pode adaptar a DLL ao novo fluxo assíncrono de DARF RAD e PCONT, atualizando XMLs, XSDs, serviços e testes offline. Registre as evidências no plano, preserve a RAD-01 e não faça chamadas reais sem minha confirmação."

Em seguida, dispensou a compatibilidade: "Não precisa manter compatibilidade com o que já foi feito, pode mudar sem medo, ninguém está usando ainda." A decisão aplica-se ao contrato DARF substituído. As quatro consultas existentes continuam preservadas. Os formatos XML DARF são atualizados diretamente na versão Unimake 1.00, sem adaptador síncrono, divisão silenciosa de lote ou repetição de requisição. O pedido não autoriza geração real ou pagamento.

O [contrato comum e os responsáveis](evidencias/DARF-ASSINCRONO-2026-12-09/EXECUCAO.md) documentam a implementação. Mínimo RAD depende da elegibilidade calculada pela Receita; os dois nomes documentais da data são preservados como escolha exclusiva. Grupos opcionais no schema RAD permanecem opcionais, sem fabricar documento completo a partir de código isolado. No PCONT parcial, valor é obrigatório por validação condicional. A evidência do incremento é separada do fechamento histórico.

## Aceite da entrega offline e consolidação — 09/12/2026

O DEV aprovou expressamente: "Aprovo a entrega offline AACBS-DARF-ASYNC. Consolide o plano e as evidências com as adaptações da DLL e os exemplos já entregues, preservando o histórico, as pendências reais e a RAD-01. Não faça chamadas reais, emissões, pagamentos ou publicação."

O [PDCA](PDCA.md) registra a transição do incremento para APPROVED. A [consolidação](evidencias/CONSOLIDACAO-APROVADA-2026-12-09/ENTREGA.md) relaciona implementação, testes e exemplos já entregues; não cria uma nova etapa de aprovação. Os relatos datados anteriores preservam suas conclusões no momento da análise e não representam falta atual de adaptação da DLL.

Essa decisão encerra o aceite offline, sem resolver o resultado indeterminado da RAD-01, os HTTP 404 anteriores, a ausência de cenário PCONT com saldo, a cobertura real de débitos com itens ou a qualificação de PRR. Retomadas fiscais continuam sujeitas às condições registradas e à confirmação específica do DEV. Nesta consolidação não serão acessados dados privados, executados testes/builds, alterados consumidores, publicados pacotes ou feitos commits.

## Seleção explícita Produção/PRR e incremento offline — 12/12/2026

O DEV informou a publicação de PRR em 11/12 e o encerramento de Beta em 14/12, autorizando a adaptação offline da DLL, dos cinco exemplos e da documentação. A captura pública de 12/12 confirmou as oito rotas de negócio em `https://api.receitafederal.gov.br/prr-apuracao-cbs/v2`. A produção publicada continua em `https://api.receitafederal.gov.br/apuracao-cbs/v2`; o relato sobre Beta não altera seu endereço nem prova o funcionamento de PRR. [Fontes](fontes/2026-12-12/README.md) · [Matriz](MATRIZ-APIS.md)

Decisões do incremento: produção por `TipoAmbiente.Producao=1` e PRR por `TipoAmbiente.Homologacao=2`; endpoint de token explícito `POST https://api.receitafederal.gov.br/token` nos dois ambientes, sem `/prr/token`; download da URL assinada sem Bearer em ambos. O cache isola o token por ambiente e credencial; a cota conservadora de duas emissões/hora permanece coordenada por emissor e ClientID. Não há fallback entre ambientes.

O serviço fixa o ambiente ao inicializar. Mudança posterior em `Configuracao.TipoAmbiente` exige reinicialização explícita e deve ser recusada antes de autenticação ou tráfego. O consumidor conserva ambiente original, contribuinte, família, credencial e tíquete; situação, link e download usam esse mesmo contexto. A versão XML `1.00`, o CNPJ8 de envio e a compatibilidade de `ni` de oito/14 dígitos nos quatro retornos de consulta permanecem vigentes. A nota de revisão de domínios em débitos/créditos 1.5 demanda análise própria e não amplia este escopo.

O DEV excluiu a implementação UniNFe deste checkout. Registrar [AACBS-UNINFE-PRR e AROTEIRO-PRR](PENDENCIA-PRR-UNINFE.md), sem editar outro repositório, usar pacote anterior como prova do código novo ou liberar o roteiro real histórico. Pacote oficial offline e validação do consumidor serão feitos na tarefa separada autorizada; o empacotamento/DryRun que consulta NuGet/GitHub fica fora desta verificação estritamente offline, sem fluxo paralelo.

As aprovações anteriores continuam válidas. A nova [entrega](evidencias/PRR-2026-12-12/ENTREGA.md) terá revisão humana própria; agentes não a aprovam. Não foram autorizados consumo real, leitura de credenciais, emissão, pagamento, alteração de journals, commit, push ou publicação. A pausa de 11/12, o PCONT HTTP 403 sem recibo confirmado, a RAD-01 e demais lacunas reais permanecem sem reconciliação.

## Domínios atuais sem compatibilidade legada — 14/12/2026

O DEV autorizou o incremento AACBS-DOMINIOS e dispensou explicitamente a compatibilidade com os domínios antigos de débitos/créditos. Aplicar os conjuntos atuais por família, conforme as quatro fontes públicas capturadas nesta data. As tabelas HTML 1.5 de 11/12 e os enums JSON coincidem. O rótulo 1.0.0 é anunciado nos HTMLs; os JSONs não têm data/revisão interna, e os hashes identificam seu conteúdo. [Fontes e comparação](fontes/2026-12-14/README.md)

Débitos aceitam 23 origens e créditos somente `0, 20, 23, 32, 52`. Os documentos atuais das duas famílias são `55, 57, 62, 63, 65, 66, 67, 83, 91, 92, 93, 97, 98`. Rejeitar documentos removidos `64/94`, as nove origens antigas removidas de crédito e demais valores exclusivos de débito em crédito. Não criar uma união legada, fallback de domínio ou remapeamento inteiro. A origem de débito `55` conserva o número com a descrição atual de devolução por perecimento, substituindo a descrição histórica de multa/juros. [Conjuntos exatos](contratos/CONSULTAS.md#débitos-e-créditos)

O parser JSON e os XSDs aplicam a mesma política, inclusive nos XMLs independentes e no envelope de download. Preservar propriedades públicas `int` em API/COM, XML `1.00`, `ni` de oito/14 dígitos nas quatro consultas, rotas Produção/PRR e demais contratos. A implementação e a validação são offline; documentação pública não comprova processamento fiscal nem altera os aceites históricos. Os estados do PDCA continuam sob autoridade do DEV.

Não foram liberados tráfego fiscal/token, dados privados/credenciais, alteração funcional de UniNFe/PRO, scripts reais, emissão/pagamento, commit/push ou publicação no nuget.org. O AGENTS.md exige pacote offline novo e validação local do consumidor: as referências do UniNFe são temporárias para os testes e devem ser restauradas, preservando o trabalho externo; essa validação local já foi autorizada neste chat. A pausa de 11/12, PCONT HTTP 403, RAD-01 e demais pendências permanecem. Os resultados efetivos do incremento serão registrados em seu [dossiê próprio](evidencias/DOMINIOS-2026-12-14/ENTREGA.md).

## Aceite consolidado e responsabilidades futuras — 14/12/2026

O DEV determinou atualizar o plano com tudo que foi concluído e registrar como aprovadas as entregas ainda pendentes de seu aceite. Essa é aprovação explícita de PRR, domínios e complementos de NI 8/14 e dos cinco exemplos; não é aprovação presumida por testes verdes. O [PDCA](PDCA.md) registra as transições e a [consolidação atual](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ENTREGA.md) relaciona evidências, análises e pendências. Os relatos datados anteriores conservam o estado e os resultados de suas próprias execuções.

O DEV informou: "O exemplo em C# depois eu atualizo a DLL e subo ela." A atualização da referência NuGet no TreinamentoDLL, sua recompilação e a disponibilização da versão corrigida ficam sob responsabilidade do DEV para outro momento. Não atualizar pacote, binários, instalador ou referências de consumidores nesta consolidação. As quatro linguagens COM continuam compatíveis no código e precisam de uma instalação INTEROP que contenha a correção; essa instalação não foi conferida nem executada.

A análise somente leitura confirmou o impacto indireto no UniNFe pelo pacote e pela revalidação de arquivos locais. O [prompt de domínios](PROMPT-DOMINIOS-CONSULTAS-UNINFE.md) prepara a adoção e os testes específicos, sem declarar a tarefa executada. A adaptação PRR do consumidor e do roteiro, as melhorias opcionais dos exemplos e as lacunas reais ficam pendentes. A pausa, a reconciliação da RAD-01/PCONT e a confirmação específica antes de eventual emissão continuam vigentes.

O usuário autorizou o commit desta documentação no ticket corrente `ID #190572`. Não autorizou push, publicação pelo agente, alteração de credenciais/journals, chamadas reais ou novas emissões. Não repetir testes/builds ou empacotamento apenas para registrar os aceites documentais.

## Encerramento da atualização dos consumidores e INTEROP — 14/12/2026

Depois do aceite consolidado, o DEV informou que concluiu a atualização do C#, do UniNFe e da INTEROP e que os commits já foram realizados, solicitando somente conferência, atualização do plano e encerramento. As referências `20261214.1700.25`, commits, binários consultados, registro COM 32/64 bits e domínios dos XSDs foram conferidos em leitura. A [evidência de adoção](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ADOCAO-PACOTE.md) encerra essas pendências e a implementação dos testes/documentação de domínios no UniNFe, sem nova execução de suítes, builds ou operações remotas.

A atribuição anterior ao DEV foi cumprida; as referências antigas e o futuro descritos nos registros iniciais permanecem como histórico. Não refazer os commits dos projetos nem alterar suas referências. A saída C# Release antiga deve ser regenerada antes de usar ou distribuir esse binário. PRR funcional, roteiro, melhorias opcionais e provas reais continuam pendentes; nenhum aceite ou atualização de pacote reconcilia RAD-01, PCONT HTTP 403 ou as aberturas ambíguas.
