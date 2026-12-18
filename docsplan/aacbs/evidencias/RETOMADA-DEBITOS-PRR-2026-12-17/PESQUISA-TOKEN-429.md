# Pesquisa de limites OAuth e diferença entre clientes — 17/12/2026

Escopo: documentação pública e leitura de código. O DEV determinou não fazer novas chamadas autenticadas. Informou que obteve HTTP 200 em chamada nova tanto no ERP quanto no exemplo C#, portanto o sucesso desses clientes não deve ser explicado somente por cache.

## Fontes públicas consultadas

- [Manual Receita Integra 1.4, atualizado em 17/07/2026, página física 3](https://cgibs.gov.br/upload/arquivos/202609/05164748-08-manual-de-integracao-tecnica-receita-integra-v-1-4.pdf): validade de uma hora, limite de dois tokens por hora e exigência de cache. Na página física 5, HTTP 429 é associado às políticas de rate limit. Não detalha chave de contabilização, janela fixa/móvel, contagem de erros ou prazo de desbloqueio após 429.
- [Guia público de credenciais Receita Integra](https://docs-integrarfb.estaleiro.serpro.gov.br/gerando_credenciais/): POST no mesmo `/token`, formulário `client_credentials` e credenciais no corpo; token com uma hora e `expires_in`. Não publica ali um prazo para 429. A omissão do limite não comprova revogação da regra do manual.
- [Guia assíncrono AACBS](https://docs.receitafederal.gov.br/apuracao-cbs/guiaapiassincrona.html) e [FAQ](https://docs.receitafederal.gov.br/apuracao-cbs/faq.html): remetem ao Receita Integra para autenticação. As quatro chamadas diárias por credencial/API são das aberturas de consultas, não uma regra de `/token`.
- [RFC 6585, seção 4](https://www.rfc-editor.org/rfc/rfc6585#section-4): uma resposta 429 pode informar `Retry-After`; a especificação não fixa a identidade ou algoritmo de contabilização do servidor. Essa regra HTTP não prova que a Receita enviou o cabeçalho em nossas tentativas.

Não foi encontrado prazo oficial fixo de uma hora contado a partir de cada 429. A validade do token, a janela de emissão e um cooldown de erro são conceitos distintos. A espera local anteriormente aplicada era uma escolha conservadora do roteiro, já removida a pedido do DEV. Os registros sanitizados anteriores não conservaram `Retry-After`; não se sabe se o cabeçalho foi recebido.

## Comparação de código e execução

| Cliente | Caminho confirmado |
|---|---|
| Único ERP | `C:\projetos\unico\trunk\fontes\AACBSTransporteClass.prg`, linhas 293–305: configura a DLL e instancia `Unimake.Business.DFe.Servicos.AACBS.Autenticar` via COM. Não monta outro formulário OAuth nesse trecho |
| Exemplo C# | `ExemploAACBS.Autenticar` instancia a mesma classe. `FormTestes.AACBS.cs`, linhas 49–51, distingue HTTP zero de cache e HTTP remoto. Projeto .NET Framework 4.8 |
| Roteiro | `Invoke-DllCall` instancia a mesma classe em contexto de assembly isolado, usando a credencial DPAPI e a DLL .NET do exemplo. Processo PowerShell 7.6.9, .NET 10.0.14, 64 bits |
| DLL | `ServicoBase.ObterAutenticacao` usa Basic com componentes codificados e formulário `grant_type=client_credentials`; endpoint `/token` idêntico nos dois ambientes. A diferença entre o exemplo documental com credenciais no corpo e Basic não explica sozinha um sucesso no ERP/C# que usam essa mesma DLL |

Os caches são distintos: a DLL mantém cache estático no processo, isolado por emissor/identidade/ambiente/segredo; o roteiro acrescenta cache DPAPI entre execuções próprias. Um token no ERP ou no C# não fica automaticamente disponível no cache do roteiro. Esse fato explica a necessidade de nova autenticação no roteiro, mas não a diferença entre dois requests novos com HTTP 200/429.

Existe ainda no código da DLL `CacheAutenticacao.Obter` uma proteção local de duas tentativas em uma hora, compartilhada por emissor/ClientID dentro daquele processo. A remoção de limites desta retomada alterou somente o roteiro, não essa classe. Essa proteção lança uma exceção local e não fabrica HTTP 429. As duas execuções reais do roteiro foram em processos novos e registraram HTTP 429 no transporte, portanto esse limitador da DLL não explica os resultados observados. Nenhuma alteração adicional foi feita nesta pesquisa.

## Conclusão e confirmação pendente

O limite documental existe, mas não há prova de que a credencial esteja globalmente bloqueada: o DEV confirmou novas respostas 200 no ERP e no C#. Também não há prova suficiente para atribuir os 429 ao backend OAuth, ao gateway da Receita ou a outro intermediário da conexão. A documentação admite erros originados tanto no gateway quanto no backend.

As diferenças ainda a comparar são horário exato, identidade/ambiente sem expor valores, runtime, política HTTP/TLS, proxy e caminho de rede. Não há variáveis `HTTP_PROXY`, `HTTPS_PROXY` ou `ALL_PROXY` definidas no processo consultado; isso não exclui intermediários transparentes. O roteiro e o helper C# configuram conexão direta. Não foram lidos segredos do ERP nem inspecionado seu banco.

Antes de recomendar alteração de Basic, trocar chaves ou afirmar que basta aguardar um prazo fixo, obter diagnóstico da chamada 200 já realizada e, em uma futura chamada expressamente liberada, capturar somente HTTP, `Retry-After` validado, data/hora, tipo de conteúdo e identificadores técnicos adequadamente sanitizados. Não coletar corpo/token/Authorization nem fazer nova requisição apenas para investigar sem autorização. Sem `Retry-After` ou esclarecimento da Receita, uma hora sem novas emissões pode servir apenas de janela conservadora de investigação; não garante liberação e não foi reintroduzida como bloqueio no código.

Nenhuma chamada autenticada, consulta fiscal, execução do ERP/C#, teste ou build foi realizada nesta pesquisa. Nenhum arquivo do Único ou de outro consumidor foi alterado.
