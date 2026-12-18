# Débitos PRR: token persistido e abertura HTTP 403 — 18/12/2026

## Atendimento da Receita

O DEV informou o protocolo **202601489805** para o chamado sobre o HTTP 403 na abertura de débitos em Produção Restrita. O chamado está vinculado aos testes de 18/12/2026 às 07:52:23 e 08:20:50 de Brasília, ambos sem tíquete confirmado, e à conferência do serviço `Apuração de CBS (v2) - P.Rest` marcado no portal.

**Acompanhamento:** aguardar resposta da Receita; o status formal do atendimento não foi informado. O protocolo anterior **202601396763**, relativo aos problemas históricos de outras operações, permanece separado. Este registro não reconcilia as duas aberturas, não libera novos testes e não altera as pendências de RAD-01 ou PCONT. Nenhuma credencial, token ou captura contendo segredo integra este registro.

## Validação offline antes do versionamento

Em 18/12/2026, passaram novamente, com código de saída 0, `Executar-DebitosFramework.ps1 -Offline` em Windows PowerShell 5.1 e `Invoke-AACBSOffline` em PowerShell 7 usando a DLL da saída `source/Unimake.DFe.Test/bin/Debug/net10.0`. A primeira prova cobre carga da DLL, instância PRR, cache DPAPI sintético e bloqueio de abertura indeterminada; a segunda cobre o roteiro com transporte controlado, cache, retomadas e regressões das consultas. Nenhuma API foi chamada, nenhuma credencial real foi importada pelos testes e o journal real permaneceu intacto. `git diff --check` dos ajustes do plano/roteiro também passou. Não houve alteração da biblioteca principal nem geração de pacote nesta validação.

## Autorização excepcional de uma nova abertura

Após conferir as telas do portal, o DEV autorizou explicitamente uma única nova abertura de débitos em Produção Restrita mesmo sem reconciliação da anterior, com credenciais locais, reuso do token válido e sem repetição automática. A tentativa anterior permanece indeterminada; não deve ser marcada como reconciliada, rejeitada ou apagada.

A execução excepcional deve ser limitada ao identificador da tentativa anterior já registrado no journal. A liberação é somente desta execução em processo novo, sem remover a proteção geral do roteiro. A nova abertura deve ser acrescentada ao mesmo journal/contexto antes do POST. Situação, link, download, outras famílias e DARFs não fazem parte desta autorização.

### Resultado da abertura excepcional

Executada em Windows PowerShell 5.1/.NET Framework, com a mesma DLL `20261214.1700.25`. Às **11:20:50 UTC de 18/12/2026 (08:20:50 de Brasília)**, o único novo POST de débitos PRR retornou novamente **HTTP 403**, com contrato incompatível em `$` e sem tíquete confirmado. Foi utilizado o token persistido ainda válido: nenhuma chamada ao `/token` ocorreu nesta execução.

A autorização foi aplicada apenas no processo descartável, condicionada à tentativa anterior esperada e ao seu estado `AberturaAmbigua`/403; não houve mudança permanente em `Get-Run`. A nova tentativa foi acrescentada ao mesmo journal antes do envio, sem mudar a fase da anterior. Não houve repetição automática, consulta de situação/link/download, outra operação fiscal ou exposição de corpo remoto/token. A retomada não resolveu o acesso: as duas tentativas permanecem sem reconciliação e a proteção normal do roteiro continua aplicável.

O DEV autorizou retomar débitos em Produção Restrita, obter um token se necessário e guardá-lo para reutilização. Foi usado o roteiro `Executar-DebitosFramework.ps1 -Executar` em Windows PowerShell 5.1/.NET Framework, com a DLL do exemplo C# `20261214.1700.25`. Nenhuma credencial ou token foi colocado nos argumentos ou nos registros versionados.

## Resultado observado

| Etapa | Resultado |
|---|---|
| Autenticação | HTTP **200**, observado em 18/12/2026 às **10:52:23 UTC** (07:52:23 de Brasília) |
| Persistência do token | Cache cifrado DPAPI salvo antes do POST fiscal, em `.local/aacbs/execucoes/execucao-<identidade-derivada>.dpapi`, ignorado pelo Git |
| Conferência posterior do cache | Leitura do arquivo protegido confirmou um token utilizável para a mesma credencial/ambiente. Reuso calculado pelo roteiro até **11:51:22 UTC** (08:51:22 de Brasília), com margem de segurança; esse horário não é uma promessa de validade além do contrato remoto |
| Abertura de débitos PRR | Um POST, observado às **10:52:23 UTC**, retornou HTTP **403** |
| Contrato do retorno | A DLL rejeitou a resposta como incompatível em `$`; não foi obtido código de aplicação reconhecido |
| Tíquete confirmado | Não |
| Journal | Uma abertura registrada para esse contexto, fase `AberturaAmbigua`, HTTP 403 |
| Repetições | Nenhuma; uma autenticação e uma abertura nesta execução |

A rota fiscal selecionada foi `https://api.receitafederal.gov.br/prr-apuracao-cbs/v2/debitos/{cnpjBase}`, com os oito primeiros dígitos da matriz configurada. A autenticação foi em `/token`, conforme a configuração explícita da DLL. Nenhuma chamada de situação, link, download, outra família ou DARF foi realizada.

A conferência do cache e do journal depois da tentativa foi somente de leitura: não autenticou nem reenviou a abertura. Token, corpo remoto, Authorization, cabeçalhos e identificadores operacionais privados não foram exibidos ou copiados para este dossiê.

## Interpretação e retomada

A autenticação passou nesta execução, diferentemente dos HTTP 429 anteriores. Isso não estabelece a causa dos 429 nem comprova que a política remota mudou. O erro agora alcançado é da abertura fiscal: HTTP 403 com conteúdo não reconhecido pelo contrato da DLL.

O status pode motivar a verificação de habilitação/contexto de acesso da credencial para débitos PRR e do contribuinte, mas não identifica sozinho o componente ou a causa da recusa. Sem resposta contratual/tíquete não há confirmação de criação nem de ausência de solicitação. Preservar a abertura indeterminada para reconciliação; não fazer outro POST apenas para testar novamente.

O token continuará sendo reutilizado enquanto estiver válido no cache desse contexto. Depois de expirar, o roteiro não deve tratá-lo como utilizável. Não há autorização de nova abertura indeterminada, de uso de outro ambiente como fallback ou de execução das demais famílias nesta tentativa.

As pendências RAD-01, PCONT e demais operações permanecem intactas. A alteração preexistente no `.csproj` principal e os arquivos de outros trabalhos foram preservados. Não houve build, instalação, alteração de consumidor, commit, publicação, emissão ou pagamento.
