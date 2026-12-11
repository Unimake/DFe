# Pausa dos testes reais AACBS — 11/12/2026

**Testes reais pausados por decisão expressa do DEV.** O registro preserva os resultados conhecidos e as condições para eventual retomada. As etapas AACBS-000 a AACBS-005 e a entrega offline AACBS-DARF-ASYNC continuam aprovadas; a pausa operacional não reabre o plano nem altera os aceites. O [PDCA](../../PDCA.md) é a fonte dos estados e aprovações.

## Decisão e alcance

Em 11/12/2026, no fuso America/Sao_Paulo, o DEV informou: "vou deixar para testar mais para frente. Por hora vamos pausar." Depois solicitou registrar a pausa e o PCONT com HTTP 403, sem recibo confirmado, preservando pendências e condições de retomada, sem chamadas reais ou novas emissões.

Durante a pausa, não executar autenticação, abertura de consulta, situação, link, download, geração de DARF ou pagamento. Não há polling, acompanhamento automático, consulta ao atendimento ou envio de mensagem externa autorizado por este registro. Receber uma resposta da Receita, localizar uma rota ou dispor de credenciais não encerra a pausa automaticamente.

## PCONT informado pelo DEV

| Informação | Evidência disponível |
| --- | --- |
| Origem | Execução pelo próprio DEV no exemplo C# TreinamentoDLL, botão de DARF PCONT |
| Serviço | `GerarDarfContribuinte`, abertura assíncrona `POST /apuracao-cbs/v2/pcont/{cnpj-base}`; o exemplo está configurado para Produção Beta |
| Etapa local exibida | `EXECUTAR_SERVICO`; a etapa local não comprova processamento remoto |
| HTTP | **403 fiscal/download**, não HTTP OAuth |
| Falha | `System.FormatException`, código técnico `0x80131537`, resposta incompatível com o contrato AACBS em `$` |
| Recibo e tíquete | **Sem recibo/tíquete confirmado**; não houve retorno de aplicação reconhecido no relato |
| Resultado de negócio | **Indeterminado**: não há confirmação de geração de DARF nem de ausência de processamento. O 403 não foi convertido em sucesso nem em erro fiscal estruturado |
| Contexto de acesso | DEV informou usar credenciais fornecidas por um cliente e não possuir acesso ao gov.br desse cliente. A autorização específica para PCONT e sua correspondência com a matriz não foram verificadas |
| Dados não informados | Horário da chamada, identificação de correlação remota, CNPJ/base, período de apuração, opção total/parcial e eventual valor parcial. Nenhum desses dados foi presumido ou obtido de arquivos privados |
| Limite desta evidência | Transcrição do diagnóstico fornecido no chat, sem acesso ao corpo/cabeçalhos remotos, credenciais, XML fiscal ou journal operacional. A data acima é a do relato e da decisão; não é um timestamp remoto da requisição |

O manual Receita Integra associa 403 à falta de escopo/permissão para o recurso e informa que os erros podem vir do gateway ou do backend. Essa referência orienta a investigação, mas não identifica a regra ou a camada que recusou esta chamada. A causa concreta permanece pendente; não afirmar credencial inválida, falta de saldo, indisponibilidade global ou geração de DARF. [Manual Receita Integra, tabela de erros](https://cgibs.gov.br/upload/arquivos/202609/05164748-08-manual-de-integracao-tecnica-receita-integra-v-1-4.pdf#page=5)

O contrato PCONT documenta recibo HTTP 201 com tíquete/estimativa e erros com `codigoErro`/`mensagemErro`. O parser da DLL admite HTTP 403 quando acompanhado de erro no contrato. A exceção observada indica que a resposta não foi reconhecida; não basta o status para escolher a causa. Não houve alteração do parser para aceitar conteúdo desconhecido. [Contrato local DARF](../../contratos/DARF.md) · [Documentação PCONT](https://docs.receitafederal.gov.br/apuracao-cbs/gerar-darf-contrib.html)

Este registro documental não cria um journal operacional, não atribui à tentativa o identificador de um cenário preparado anteriormente e não confirma quantidade total de chamadas. O tíquete de outra solicitação não identifica este PCONT. Nenhum pagamento foi relatado; não há prova de pagamento neste dossiê.

## Pendências preservadas

| Pendência | Estado ao pausar |
| --- | --- |
| PCONT HTTP 403 do TreinamentoDLL | Sem recibo confirmado; verificar autorização/contexto com o cliente ou a Receita e reconciliar a tentativa antes de eventual reenvio |
| Consulta de pagamentos no TreinamentoDLL | DEV também relatou HTTP 502 na abertura, com resposta incompatível e sem tíquete confirmado. Não há ciclo real válido comprovado por esse relato; preservar a tentativa e esclarecer seu resultado antes de eventual repetição |
| Pagamentos/recolhimentos HTTP 404 de novembro | Continuam sem reconciliação das aberturas originais e sem comprovação do ciclo real naquele checkpoint. O 502 posterior não esclarece os 404; o novo relato não atualiza o resultado de recolhimentos |
| RAD-01 | Permanece com resultado indeterminado após HTTP 404, bloqueada para repetição. Preservar ledger, artefatos protegidos, proposta e condições originais de reconciliação; este PCONT é uma tentativa distinta |
| Débitos com itens reais | A prova registrada da DLL veio vazia; grupos preenchidos continuam sem comprovação real no plano |
| Produção Restrita | Pesquisa e qualificação de acesso permanecem adiadas, sem rota inferida ou fallback |
| Atendimento à Receita | Preservar o protocolo histórico `202601396763` e a resposta de manutenção. Eles não são recibo fiscal nem protocolo específico do novo PCONT 403; não foi informado atendimento que o reconcilie |

Os resultados anteriores e suas limitações permanecem vinculados às respectivas datas. A [matriz do encerramento](../../ENCERRAMENTO-TECNICO.md#condições-de-retomada-e-responsáveis) e o [fechamento aprovado](../../FECHAMENTO-2026-11-30.md) continuam válidos como histórico e condições complementares.

## Condições de retomada e responsáveis

1. **DEV:** encerrar explicitamente a pausa e delimitar o escopo de consumo real, operações e orçamento. A aprovação técnica anterior ou a autorização para este registro/commit não libera chamadas.
2. **Cliente responsável pela credencial, com apoio do DEV:** conferir autorização para PCONT e vínculo com a matriz pretendida. Não é necessário compartilhar login gov.br, senha, ClientSecret ou token com o Codex. Se a permissão não puder ser confirmada, obter esclarecimento oficial antes de propor nova geração.
3. **DEV/cliente/Receita:** reunir por meio protegido os dados disponíveis da tentativa PCONT e esclarecer se houve criação de solicitação ou outro registro. Se existir tíquete, recuperar o mesmo fluxo somente no contexto correto e dentro da nova autorização. Se a resposta for inconclusiva, manter bloqueado o reenvio desta tentativa. A ausência de documento localizado não é, isoladamente, confirmação de ausência de processamento.
4. **DEV/Receita:** reconciliar separadamente a abertura de pagamentos 502 e as aberturas históricas 404 antes de eventual repetição correspondente. Não usar outra chamada, empresa, família ou tíquete como prova do desfecho anterior.
5. **Equipe técnica/DEV:** antes de eventual nova emissão PCONT, preparar e validar offline o cenário concreto: CNPJ-base autorizado, período elegível em MM/AAAA, opção total/parcial e valor no parcial. Obter confirmação específica do DEV dos parâmetros finais, depois de resolver a reconciliação aplicável. A credencial fornecida pelo cliente não comprova saldo ou elegibilidade.
6. **Equipe técnica:** conferir o contrato vigente, ambiente, contexto de acesso, cache e limites antes do tráfego novamente liberado. Cada etapa continua explícita; não criar reenvio, nova autenticação, rota alternativa ou emissão para diagnosticar o acesso. Pagamento permanece fora do escopo.
7. **Todos:** manter a RAD-01 bloqueada nos termos originais, com artefatos e ledger intactos. O esclarecimento do PCONT ou de outra rota não reconcilia a RAD-01 nem autoriza sua repetição. Preservar também as pendências de débitos preenchidos e PRR para seus próprios cenários futuros.

## Alcance deste registro

Registro baseado nas mensagens do DEV e nas referências já conferidas nesta conversa. Nenhuma chamada real, autenticação, emissão, pagamento, consulta autenticada ao portal, envio externo, leitura de credenciais/journal privado, alteração de configuração ou desbloqueio de tentativa integra esta atualização.

Os testes offline e a revisão do diagnóstico HTTP do C# são uma entrega separada, já versionada no ticket ID #190456. Não foram repetidos testes, builds ou empacotamento para registrar esta pausa, que altera somente documentos do plano.

Conferência documental: cinco Markdown em UTF-8, 138 links locais com destino existente, sete etapas/aceites `APPROVED` preservados e diff sem erros de whitespace. Revisão independente somente de leitura concluída sem achados pendentes. Essas verificações não acessam APIs nem validam o resultado fiscal das tentativas relatadas.
