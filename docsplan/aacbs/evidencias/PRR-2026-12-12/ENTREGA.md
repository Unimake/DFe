# Incremento offline Produção Restrita — 12/12/2026

Estado na entrega original: **DELIVERED_FOR_REVIEW**, em 12/12/2026. Implementação e verificações offline concluídas; a aprovação humana pertence ao DEV. AACBS-000 a AACBS-005 e AACBS-DARF-ASYNC mantêm seus aceites anteriores; não foram reabertos.

## Autorização e limites

O DEV informou que as URLs PRR foram publicadas em 11/12/2026 e que Beta se encerra em 14/12. Autorizou adaptar DLL, cinco exemplos e documentação ao ambiente PRR e verificar somente offline. Excluiu a implementação no UniNFe deste checkout. A consulta documental confirmou as oito rotas PRR publicadas; o relato de encerramento de Beta não altera as URLs de produção e não comprova funcionamento de PRR.

Nenhuma autorização para autenticar de verdade, ler credenciais, abrir/acompanhar solicitação fiscal real, emitir ou pagar DARF, baixar arquivo real/PDF, modificar journals, fazer commit/push ou publicar pacote. A pausa operacional de 11/12 continua vigente; PCONT HTTP 403 sem recibo confirmado e RAD-01 indeterminada não foram reconciliados. [Pausa e responsáveis](../PAUSA-TESTES-REAIS-2026-12-11/REGISTRO.md) · [RAD-01](../AACBS-005/tentativa-0003/ENTREGA.md)

## Fontes e contrato qualificado

A [captura de 12/12](../../fontes/2026-12-12/README.md) contém os oito HTMLs de operação e o guia comum. O [manifesto](../../fontes/2026-12-12/MANIFESTO-FONTES.csv) registra URI, UTC, bytes e SHA-256; a [comparação](../../fontes/2026-12-12/COMPARACAO-FONTES-ANTERIORES.csv) preserva as referências dos arquivos de 24/11 e 09/12. As fontes, snapshots e hashes anteriores não foram substituídos. O manual Receita Integra 1.4 já qualificado permanece identificado no manifesto de 24/11; não foi recapturado.

| Contexto | Produção | PRR |
| --- | --- | --- |
| `Configuracao.TipoAmbiente` | `TipoAmbiente.Producao` / COM `1` | `TipoAmbiente.Homologacao` / COM `2` |
| Base das oito operações de negócio | `https://api.receitafederal.gov.br/apuracao-cbs/v2` | `https://api.receitafederal.gov.br/prr-apuracao-cbs/v2` |
| Autenticação explícita | `POST https://api.receitafederal.gov.br/token` | `POST https://api.receitafederal.gov.br/token` |
| Download externo | `GET` na `urlAssinada` da própria solicitação, sem Bearer | `GET` na `urlAssinada` da própria solicitação, sem Bearer |

Os oito sufixos são POST `/debitos/{cnpj}`, `/creditos/{cnpj}`, `/pagamentos/{cnpj}`, `/recolhimentos/{cnpj}`, `/rad/{cnpj}` e `/pcont/{cnpj}`, todos com CNPJ base de oito dígitos, e GET `/situacao/{tiqueteSolicitacao}` e `/download/{tiqueteSolicitacao}`. Não se deriva `/prr/token`. [Matriz completa](../../MATRIZ-APIS.md) · [Contrato de acesso](../../contratos/ACESSO-E-FLUXO.md)

O incremento preserva o XML Unimake `1.00` e a compatibilidade de `ni` com oito/14 dígitos nos quatro arquivos de consulta. As notas de débitos/créditos 1.5 também mencionam domínios de origem/documento; sua revisão fiscal fica fora deste incremento e necessita análise própria. As seis famílias, a numeração COM e os contratos DARF assíncronos permanecem vinculados às respectivas fontes e aceites.

## Comportamento e critérios offline

- Seleção explícita do ambiente nas oito operações, sem fallback ou troca de credencial/empresa para obter sucesso; token no emissor compartilhado e download sem Bearer em ambos.
- Ambiente fixado na inicialização: mudança de `Configuracao.TipoAmbiente` já presente ao iniciar `Executar()` é recusada sem tráfego; exige reinicialização explícita. Se a mudança ocorrer durante OAuth, a autenticação já iniciada pode concluir, mas o request fiscal e qualquer fallback são bloqueados. O transporte controlado cobre os dois momentos.
- Cache de tokens particionado por ambiente/emissor/identidade derivada da credencial. Cota conservadora de duas emissões/hora coordenada por emissor e ClientID; trocar ambiente ou segredo não reinicia a cota.
- Tíquete, família, contribuinte, credencial e ambiente persistidos juntos pelo consumidor. Situação, link e URL assinada retomam a abertura original; a DLL não descobre o ambiente por um tíquete opaco.
- Cinco exemplos com seleção de ambiente e contexto de retomada preservado, sem introduzir tráfego automático, polling, pagamento ou alteração do XML fiscal.

## Equipe e propriedade dos arquivos

| Responsável | Escopo | Execução |
| --- | --- | --- |
| Orquestrador `/root` | Configuração/serviços/cache AACBS, integração das entregas, único executor de builds/testes e evidência final | Modelo e esforço herdados da sessão, sem override |
| `/root/prr_testes_dll` | Testes AACBS e transporte controlado; autoria de 44 casos de ambiente, sem execução de builds | Modelo e esforço herdados da sessão, sem override |
| `/root/prr_exemplos` | Cinco aplicativos de exemplo e suas verificações atribuídas, conforme contrato comum | Modelo e esforço herdados da sessão, sem override |
| `/root/prr_documentacao` | Somente documentação `docsplan/aacbs` e captura de documentos públicos; sem código, scripts executáveis, builds ou testes | Modelo e esforço herdados da sessão, sem override |
| `/root/prr_revisao_core` | Revisão independente somente leitura da configuração, base, testes e cinco exemplos, sem achado material | Modelo e esforço herdados da sessão, sem override |

Não houve builds concorrentes de agentes. A propriedade de arquivos separou biblioteca, testes, exemplos e documentação. O orquestrador integra e revalida o checkpoint final.

## Resultados da verificação

Resultados efetivamente observados em 12/12/2026. A captura pública é documental; não equivale a chamada fiscal ou a teste real de PRR. Os comandos reproduzíveis estão em [VERIFICACOES.md](VERIFICACOES.md).

| Verificação | Resultado / evidência |
| --- | --- |
| Captura de documentos públicos | Nove HTMLs obtidos em 12/12; manifesto com SHA-256/bytes/UTC. Nenhum acesso ao host da API fiscal, endpoint de token, URL assinada ou credencial. Primeira tentativa no shell restrito falhou DNS; nova tentativa autorizada acessou somente o host de documentação. |
| Validação documental local | Os SHA-256 e tamanhos dos 23 arquivos de 24/11, oito de 09/12 e nove de 12/12 coincidem com seus manifestos: 40 arquivos, zero divergência. Nenhum diff nas duas pastas antigas de fontes. Na consolidação final foram conferidos 352 links locais em 23 documentos Markdown alterados/novos, sem destino ausente. A checagem final do índice exclui somente os nove HTMLs brutos oficiais, que preservam whitespace da origem e são validados por SHA-256/tamanho. O `.gitattributes` da captura impede conversão de fim de linha desses HTMLs; demais documentos/código passaram na checagem de whitespace. |
| Checkpoint do código/testes | Base Git `d72ea19968586a340f34ae7615f83b2935bec989`, com alterações não commitadas deste incremento. [CHECKPOINT-CODIGO.csv](CHECKPOINT-CODIGO.csv): SHA-256/bytes de 27 fontes, testes e scripts modificados/novos. Comparação dos dez serviços com HEAD: 30 campos de produção/login/método sem divergência, versão `1.00` em todos; nenhum diff em modelos ou XSDs AACBS. |
| Build principal e INTEROP | Debug e INTEROP_Release: exit 0, zero erros. Respectivamente quatro e 11 avisos CS0618 preexistentes de NFe. Builds dos testes: Debug sem avisos/erros; INTEROP_Release com quatro avisos xUnit2002 existentes em NFCom/NFSe, zero erros. Todos sem restore. |
| Testes offline DLL AACBS | Filtro `DFe=AACBS`, runner xUnit v3: Debug **879/879** e INTEROP_Release **889/889**, zero erros, falhas, pulos ou casos não executados. Incluem os 44 novos casos de ambiente e regressões OAuth, cache/cota, DARF assíncrono, NI 8/14 e XML/XSD. Os 44 também passaram isoladamente, sem serem somados novamente aos totais. |
| Cinco exemplos | C# Debug/Release compilados (três avisos NFSe obsoleta existentes em cada build); interface WinForms **129** verificações. Lazarus helper **488** e interface **263**; VFP **933**; VB6 **1.964**; xHarbour **948**. Zero falhas nos resultados finais, usando mocks/objetos simulados e credenciais sintéticas. Ver limites e correção intermediária abaixo. |
| Roteiro PowerShell legado | `Executar-AACBS003.ps1 -Offline`: exit 0, verificações sintéticas concluídas; nenhum acesso local real importado nem API chamada. A mensagem de bloqueio PRR agora informa a pendência de adaptação do roteiro, preservando o bloqueio. |
| Revisão independente | Base/configuração/testes e cinco exemplos revisados somente por leitura; nenhum bug material identificado. Precisões documentais do PDCA, roteiro legado e descrição da mudança durante OAuth foram corrigidas. |
| Pacote oficial e UniNFe | Fora da execução autorizada neste checkout; pendência separada, descrita abaixo. Não usar pacote anterior como prova da implementação PRR nova. |
| API fiscal, token real, emissão e pagamento | Não executados; proibidos pelo escopo offline e pela pausa operacional. |

O primeiro runner VFP encontrou erro local 1734 num contexto legado `Empty`, sem a nova propriedade `TipoAmbiente`. A correção preserva Produção `1` quando o membro está ausente, mantém a seleção explícita `2` e rejeita valor explícito inválido antes de COM. Foram acrescentadas regressões e executado novamente o runner: **933 verificações, zero falhas**. Nenhuma outra linguagem ou fonte da DLL mudou após suas verificações finais. Esse ajuste não migra contexto antigo para PRR.

Os testes nativos verificam os helpers/interfaces com objetos simulados; não registram COM e não comprovam uma instalação nova da DLL na máquina do DEV. O WinForms usa o pacote oficial previamente instalado `20261211.1140.10` para compilar a interface. A prova do helper C# contra a implementação nova está na suíte xUnit, que inclui seu fonte e referencia o projeto da DLL alterada. A referência NuGet do aplicativo permanece sem alteração; usar PRR de verdade exige depois pacote/instalador com esta implementação.

## Pendências separadas e limites da prova

**AACBS-UNINFE-PRR:** implementar em tarefa futura a seleção na aba AACBS e a persistência de `Empresa.AACBSAmbiente`, valores/rejeições `1/2` independentes do ambiente NF-e, mapeamento para a DLL, contexto de retomada, modelos, documentação e testes. Quando essa tarefa for executada, gerar pacote offline novo pelo fluxo oficial, restaurar sua versão exata no consumidor e executar seus testes/builds pertinentes. Nenhum arquivo do outro repositório ou referência do consumidor foi alterado neste incremento. [Tarefa concreta](../../PENDENCIA-PRR-UNINFE.md)

O pacote NuGet anteriormente instalado no exemplo C# ou no UniNFe pode comprovar somente compatibilidade da superfície pública usada por aquele build. Ele não prova as rotas, o isolamento ou as recusas introduzidos neste checkout. Testes do helper do exemplo compilados contra a DLL alterada devem ser identificados separadamente pelo orquestrador. Não se exige rodar o consumidor com pacote antigo como prova substituta do código novo.

O fluxo oficial de empacotamento, inclusive `Pack-DFe.ps1 -DryRun`, consulta NuGet/GitHub e pode restaurar dependências. Ele não foi executado porque a entrega exige verificação estritamente offline; não foi criado fluxo de pacote paralelo. A validação do pacote e o consumidor ficam pendentes, sem publicação.

**AROTEIRO-PRR:** o roteiro real histórico ainda bloqueia PRR em `Assert-RealEnvironment` e monta produção em `New-AACBSConfiguracao`. Antes de eventual retomada, adaptar e testar offline o mapeamento `2`, gates, orçamentos, journals/cache por ambiente e tratamento dos snapshots/contratos legados. Não reinterpretar metadados antigos como autorização, nem remover bloqueios. [Descrição e aceite futuro](../../PENDENCIA-PRR-UNINFE.md#aroteiro-prr--suporte-real-legado-antes-de-eventual-retomada) · [Acesso local](../../ACESSO-LOCAL.md)

A publicação PRR resolve somente a lacuna documental de URI. Habilitação de credencial/cliente, autorização para o contribuinte e funcionamento real não foram comprovados. A pausa de 11/12 continua ativa; PCONT HTTP 403, RAD-01, 404 históricos, relato de pagamentos 502, débitos reais com itens e demais lacunas continuam nas evidências anteriores. Qualquer consumo futuro depende de liberação explícita do DEV e das condições de reconciliação, cenário e orçamento já registradas. Este incremento está entregue para revisão humana; não há autoaprovação nem sucessora iniciada.

## Aceite consolidado — 14/12/2026

Estado atual do incremento **AACBS-PRR: APPROVED**. O DEV aprovou expressamente as entregas concluídas que ainda aguardavam aceite e determinou manter as pendências para tratamento futuro: "se tiver qualquer coisa pendente de aprovação minha, já pode atualizar como aprovado". A transição posterior à entrega de 12/12 consta do [PDCA](../../PDCA.md) e da [consolidação aprovada de 14/12](../CONSOLIDACAO-APROVADA-2026-12-14/ENTREGA.md); o estado original e suas provas permanecem no histórico.

A ausência de DryRun, pacote novo e teste do consumidor descrita acima retrata a execução de **12/12**. Posteriormente, no [incremento de domínios de 14/12](../DOMINIOS-2026-12-14/ENTREGA.md), o fluxo oficial passou em DryRun e produziu o pacote offline `20261214.1511.29`; com ele, 506 testes AACBS do UniNFe e os builds Debug, Beta e Release passaram. As referências temporárias foram restauradas após a validação. Essas provas posteriores não concluem a adaptação funcional PRR do UniNFe, a adoção oficial do pacote, o roteiro real PRR ou a habilitação e o funcionamento real do ambiente.

O aceite é offline e não autoriza retomada fiscal, emissão ou pagamento. A pausa de 11/12, PCONT HTTP 403 sem recibo confirmado, RAD-01 indeterminada e demais pendências continuam preservados. O DEV fará posteriormente a atualização da DLL/pacote no exemplo C#; a instalação INTEROP/COM atualizada ainda precisa ser conferida no ambiente consumidor.
