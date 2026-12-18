# Retomada de débitos em PRR — 17/12/2026

Pesquisa posterior, sem novas chamadas: o DEV confirmou HTTP 200 em emissão nova no ERP e no exemplo C#. O [parecer sobre limites OAuth e diferenças entre clientes](PESQUISA-TOKEN-429.md) registra o limite documental de dois tokens/hora, a ausência de prazo oficial de desbloqueio do 429 e os pontos ainda não comprovados. O sucesso relatado não deve ser explicado apenas como cache, nem o 429 ser atribuído automaticamente a uma quota global da credencial.

O DEV autorizou retomar somente débitos em PRR com as credenciais atualizadas pelo preparador DPAPI, sem repetir abertura indeterminada. Depois autorizou retirar os bloqueios locais de ambiente, inclusive para futuros testes em produção. Nesta execução foi selecionada exclusivamente PRR; nenhum DARF ou outra família foi chamado.

## Preparação e provas offline

A configuração protegida passou: ambiente PRR, matriz correspondente ao pedido, testes habilitados e DARF desabilitado. Credenciais não foram transcritas para comandos, logs ou documentos.

O roteiro foi ajustado: removido o bloqueio legado de PRR; `Get-RoteiroEnvironment` mapeia `ProducaoRestrita` para `Homologacao` e `ProducaoBeta` para `Producao`, recusando valores desconhecidos. `Invoke-DllCall` usa esse ambiente em vez de fixar produção. O modo `OpeningOnly`, exposto por `-SomenteAbertura` em `Executar-AACBS003.ps1`, registra/recupera o resultado sem começar situação/link/download.

O cache, journal, proteção contra repetição ambígua e limites conservadores de autenticação/abertura permanecem. Esses limites não se confundem com o HTTP recebido nesta execução. Em HTTP 429 OAuth, o roteiro conserva sua espera local de uma hora; esse período não é um `Retry-After` recebido da Receita.

**Decisão posterior do DEV em 17/12:** removida a espera local de uma hora e os bloqueios locais de quota de autenticação e de aberturas diárias. A descrição anterior retrata a execução do HTTP 429, antes dessa decisão. `AuthBlockedUntil` legado é ignorado e zerado na próxima autenticação; as duas últimas tentativas são conservadas apenas como histórico, sem impedir novos pedidos explícitos. O campo legado `limiteAberturasPorApiPorDia` continua legível nos metadados, mas não impõe quota no executor. A Receita controla seus próprios limites; não foi criada repetição automática.

O cache de token válido e a proteção de abertura pendente/indeterminada continuam ativos. As novas regressões offline passaram com exit 0: um bloqueio legado futuro não impede a chamada, HTTP 429 não gera cooldown ou repetição automática, uma nova execução explícita pode autenticar sem espera, o token obtido volta a ser reutilizado e novas aberturas explícitas após encerramento não dependem de quota diária local. As regressões anteriores de abertura ambígua, reinício, retomada e contagem de requests também passaram. Nenhuma chamada real foi feita para essa remoção; o resultado real abaixo permanece o mesmo.

A prova offline `Invoke-AACBSOffline` passou com exit 0, incluindo mapeamento PRR/produção, abertura única sem acompanhamento e retomada sem segundo POST, além dos cenários anteriores de cache/journal e ciclos com transporte controlado. O primeiro teste novo compartilhou o contador com o cenário seguinte; o contador foi isolado e a execução final passou. Os testes não fizeram chamadas reais ou importação de credenciais reais.

## Resultado real

| Item | Observado |
|---|---|
| DLL | C# Debug, FileVersion `2026.12.14.1700`, ProductVersion `20261214.1700.25+d0d4b904275773b9b643e6d7d01b4e6079408794` |
| Momento da observação | 17/12/2026 15:33:38 em Brasília; 18:33:38 UTC |
| Ambiente | Produção Restrita, CNPJ-base de oito dígitos correspondente à matriz configurada |
| Etapa alcançada | Autenticação auxiliar: `POST https://api.receitafederal.gov.br/token` |
| HTTP OAuth | **429** |
| Leitura da DLL | Resposta incompatível com o contrato OAuth em `$`; nenhum token utilizável |
| Código OAuth | Não identificado em resposta compatível; não inferir `invalid_client` |
| POST de débitos | **Não executado**, pois a autenticação falhou antes da abertura |
| Tíquete | Nenhum novo; não houve abertura fiscal indeterminada nesta execução |
| Repetições | Nenhuma: uma tentativa OAuth real e zero chamadas fiscais |

Observação sanitizada: `operacao=Autenticar estado=ContratoIncompativel HTTP=429 campo=$`. O journal cifrado preserva a tentativa OAuth. Não foram expostos corpo remoto, cabeçalhos, token ou credenciais. O status isolado não identifica se a limitação é por credencial, IP ou outra política, nem informa o prazo remoto de liberação.

## Retomada

O teste de débitos está **interrompido na autenticação**. O bloqueio legado de ambiente foi corrigido, mas ainda não há prova de execução do endpoint PRR de débitos ou diagnóstico do erro do ERP. A rota prevista é `POST https://api.receitafederal.gov.br/prr-apuracao-cbs/v2/debitos/{cnpjBase}`, conforme a documentação pública conferida em 17/12.

Não repetir imediatamente a autenticação nem trocar para produção para contornar o 429. Retomar com token utilizável no contexto correto e dentro dos limites aplicáveis, sem expô-lo no chat ou em argumentos. O DEV decidirá a passagem aos demais serviços depois da conclusão de débitos. A autorização para produção não foi utilizada.

RAD-01, PCONT HTTP 403 e demais pendências continuam intactas. A alteração preexistente no `.csproj` principal foi preservada; não houve alteração da biblioteca principal ou dos consumidores, build, commit, publicação, emissão ou pagamento nesta retomada. Foram modificados somente o roteiro, seus testes e esta documentação.

## Segunda tentativa explícita após remover os limites locais

O DEV solicitou novamente o teste de débitos em PRR, com reutilização do cache válido e sem repetir abertura indeterminada. A execução ocorreu em **17/12/2026 às 15:42:49 em Brasília (18:42:49 UTC)**, em processo novo, com a mesma DLL e o mesmo mecanismo protegido.

O cache não forneceu token utilizável. A única chamada remota desta execução foi a autenticação auxiliar, que voltou a receber **HTTP 429**, com resposta incompatível com o contrato em `$`. Não foi emitido token utilizável nem identificado código OAuth válido. Não houve POST de débitos, novo tíquete ou repetição automática.

O resultado confirma que a remoção do cooldown local permitiu alcançar o endpoint remoto; o HTTP 429 continua vindo do transporte OAuth. Não se conhece sua causa específica ou o prazo de liberação, e o endpoint fiscal de débitos ainda não foi exercitado. São duas tentativas OAuth reais, ambas explicitamente solicitadas pelo DEV, e zero chamadas fiscais somadas neste dossiê. Os registros cifrados foram preservados; nenhuma nova tentativa foi programada.
