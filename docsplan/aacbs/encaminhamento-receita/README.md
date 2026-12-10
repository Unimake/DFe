# Material para encaminhar à Receita

O diagnóstico da DLL neste registro antecede a adaptação assíncrona de RAD/PCONT. O DEV aprovou a entrega offline posterior em 09/12/2026. Os HTTP 404 de pagamentos e recolhimentos seguem sem resolução e a RAD-01 permanece indeterminada. [Consolidação aprovada](../evidencias/CONSOLIDACAO-APROVADA-2026-12-09/ENTREGA.md) · [PDCA](../PDCA.md)

Situação registrada em 09/12/2026: **RESPOSTA DE MANUTENÇÃO RECEBIDA; RETOMADA OPERACIONAL NÃO COMPROVADA**. Nessa data, o DEV forneceu a resposta datada de 04/12. O Codex não consultou o portal, não abriu atendimento nem enviou mensagem. O status formal atual do atendimento não foi informado.

## Protocolo e consulta do chamado

| Campo | Informação fornecida pelo DEV |
|---|---|
| Número do atendimento | 202601396763 |
| Origem | Receita Atende |
| Data | 25/11/2026 |
| Serviço | Apuração Assistida |
| Último status formal informado | Em análise, sem resposta, em 02/12/2026 |
| Retorno recebido | Resposta de 04/12/2026 13:52 fornecida pelo DEV em 09/12/2026; status formal posterior não informado |
| Última atualização informada pelo DEV | 09/12/2026 |
| Abertura e consulta | [Portal Tributação sobre Consumo — categoria 146](https://consumo.tributos.gov.br/lista-grupo?categoria=146) |

O DEV confirmou que abriu o chamado nesse endereço e que deve consultá-lo ali. Estes dados foram registrados a partir de sua mensagem; não houve consulta ao portal ou confirmação independente de atualização do status. O horário da abertura não foi informado. O protocolo identifica o atendimento e não é tíquete fiscal ou prova de processamento da RAD-01. Em 30/11/2026, o DEV informou que ainda não recebeu resposta e adiou a validação real dos DARFs para encerrar o plano sem ela. O DEV aprovou o encerramento técnico com ressalvas em 30/11/2026, e a AACBS-005 está APPROVED; os bloqueios operacionais das tentativas ambíguas permanecem. Ver [fechamento revisto](../FECHAMENTO-2026-11-30.md).

Em 02/12/2026, o DEV confirmou que o atendimento está em análise e sem resposta. Determinou aguardar o esclarecimento e a resolução dos HTTP 404 antes de preparar novos cenários ou executar testes reais de DARF. A RAD-01 permanece indeterminada; nenhuma emissão, reenvio ou pagamento foi autorizado. A retomada seguirá as [condições preservadas](../ENCERRAMENTO-TECNICO.md#condições-de-retomada-e-responsáveis), incluindo a reconciliação da tentativa original e a confirmação dos parâmetros pelo DEV.

Em 09/12/2026, o DEV solicitou verificar as atualizações e forneceu a [resposta de 04/12](RESPOSTA-2026-12-04.md). Ela informa manutenção desde 02/12 e ausência de verificação da apuração, sem data de restabelecimento ou reconciliação da RAD-01. A [análise anterior à adaptação](../evidencias/RETOMADA-DARF-2026-12-09/RESULTADO.md) identificou mudança dos dois DARFs para processamento assíncrono e incompatibilidade da DLL com esse contrato. A atualização documental não confirma a disponibilidade operacional nem libera reemissão.

## Mensagem

A [minuta pública consolidada](SOLICITACAO-CONSOLIDADA.md) reúne RAD, pagamentos e recolhimentos e permanece como base histórica da preparação. O DEV recebeu também uma versão resumida em texto simples, limitada a 5.000 caracteres, antes de informar o envio; a minuta cifrada não é comprovação do texto exato submetido. Ela usa marcadores em lugar dos identificadores fiscais. A versão completa foi preparada sob DPAPI em `.local/aacbs/encaminhamento-receita`, com os dados da proposta RAD-01 já aprovada; não contém credenciais ou token.

Na raiz do repositório, na mesma conta Windows que protegeu os dados, o DEV pode abrir a versão completa em console privado:

```powershell
pwsh -NoProfile -File ".local/aacbs/encaminhamento-receita/Visualizar-Solicitacao.ps1"
```

O visualizador somente lê o texto protegido. A opção `-SomenteVerificar` confere sua integridade sem mostrar identificadores. Nenhum desses modos autentica, envia mensagem ou chama serviço. O [atendimento do Portal Piloto](https://piloto-cbs.tributos.gov.br/servico/atendimento/home) permanece como referência da pesquisa inicial; o canal efetivamente utilizado pelo DEV é o link de consulta registrado acima. O chamado já foi enviado e não deve ser reenviado.

## Anexos sanitizados, caso o atendimento solicite

| Arquivo | Utilidade |
|---|---|
| [Log original de pagamentos](../evidencias/AACBS-004/tentativa-0001/real-pagamentos.log) | HTTP/fase e horário da observação, sem corpo fiscal |
| [Log original de recolhimentos](../evidencias/AACBS-004/tentativa-0001/real-recolhimentos.log) | HTTP/fase e horário da observação, sem corpo fiscal |
| [Resultado RAD-01](../evidencias/AACBS-005/tentativa-0003/RESULTADO-REAL-RAD01.json) | Uma execução fiscal, HTTP 404 e ausência de retorno validado |
| [Metadados sanitizados do journal RAD](../evidencias/AACBS-005/tentativa-0003/JOURNAL-SANITIZADO.json) | Horário, estado indeterminado e hash do arquivo aprovado |

Enviar somente o que o atendimento precisar. Os GUIDs/hashes locais servem à integridade da evidência, não são protocolos da Receita. Não anexar `.local`, credenciais, tokens, journal completo, XML fiscal real, chave PIX ou URL temporária. O corpo desta mensagem já identifica a empresa e a NF-e na versão privada apropriada ao canal protegido.

## Depois do encaminhamento

Registrar protocolo, canal, data e a resposta no ponto de retomada do [encerramento técnico](../ENCERRAMENTO-TECNICO.md). O protocolo do atendimento não equivale a tíquete de consulta ou confirmação de geração de DARF. Preservar a resposta original com seus dados privados fora do Git; registrar aqui apenas a conclusão sanitizada e referência local. Não zerar cotas ou remover bloqueios enquanto se aguarda resposta.
