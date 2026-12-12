# AACBS — Matriz de APIs e contratos XML

O catálogo contém oito endpoints de negócio e dois auxiliares. A qualificação inicial foi aprovada na AACBS-001 em 24/11/2026. Para RAD e PCONT, a matriz incorpora o aditivo assíncrono autorizado em 09/12/2026. A atualização de 12/12/2026 acrescenta as rotas PRR publicadas em 11/12, sem comprovar funcionamento real. [Especificação](contratos/ESPECIFICACAO.md) · [Adaptação de 09/12](evidencias/DARF-ASSINCRONO-2026-12-09/EXECUCAO.md) · [Qualificação PRR](evidencias/PRR-2026-12-12/ENTREGA.md)

As fontes e limites aplicáveis constam de [FONTES-E-REQUISITOS.md](FONTES-E-REQUISITOS.md). As referências às etapas da entrega original identificam a origem da implementação. A verificação do aditivo DARF usa transporte simulado.

## Unidades de serviço

As rotas API01–API08 da tabela são relativas à base do ambiente explicitamente selecionado:

| Ambiente AACBS | Configuração .NET / COM | Base de negócio | Autenticação AUX01 | Download AUX02 |
| --- | --- | --- | --- | --- |
| Produção | `TipoAmbiente.Producao` / `1` | `https://api.receitafederal.gov.br/apuracao-cbs/v2` | `POST https://api.receitafederal.gov.br/token` | `GET` direto na `urlAssinada` da própria solicitação, sem Bearer |
| Produção Restrita (PRR) | `TipoAmbiente.Homologacao` / `2` | `https://api.receitafederal.gov.br/prr-apuracao-cbs/v2` | `POST https://api.receitafederal.gov.br/token` | `GET` direto na `urlAssinada` da própria solicitação, sem Bearer |

O emissor é explícito para ambos os ambientes; não se acrescenta `/prr` ao endpoint de token. A nomenclatura genérica `Homologacao` representa PRR neste domínio. A publicação das oito rotas está preservada na [captura de 12/12](fontes/2026-12-12/README.md). Não há fallback entre ambientes.

| ID | Serviço | Método / rota | XML de entrada → XML de retorno | Entrega de referência |
| --- | --- | --- | --- | --- |
| API01 | `ConsultarDebitos` | `POST /debitos/{cnpj}` | `consultarDebitos` → `retConsultarDebitos` | 003; [contrato RFB](https://docs.receitafederal.gov.br/apuracao-cbs/debito.html) |
| API02 | `ConsultarCreditos` | `POST /creditos/{cnpj}` | `consultarCreditos` → `retConsultarCreditos` | 004; [contrato RFB](https://docs.receitafederal.gov.br/apuracao-cbs/credito.html) |
| API03 | `ConsultarPagamentos` | `POST /pagamentos/{cnpj}` | `consultarPagamentos` → `retConsultarPagamentos` | 004; [contrato RFB](https://docs.receitafederal.gov.br/apuracao-cbs/pagamentos.html) |
| API04 | `ConsultarRecolhimentos` | `POST /recolhimentos/{cnpj}` | `consultarRecolhimentos` → `retConsultarRecolhimentos` | 004; [contrato RFB](https://docs.receitafederal.gov.br/apuracao-cbs/recolhimentos.html) |
| API05 | `ConsultarSituacaoSolicitacao` | `GET /situacao/{tiqueteSolicitacao}` | `consultarSituacaoSolicitacao` → `retConsultarSituacaoSolicitacao` | 003. A adaptação de 09/12 aplica o serviço às seis famílias e amplia os erros de situação. [Fonte RFB](fontes/2026-12-09/situacao-solicitacao.html) |
| API06 | `ConsultarLinkDownload` | `GET /download/{tiqueteSolicitacao}` | `consultarLinkDownload` → `retConsultarLinkDownload` | 003. A adaptação de 09/12 inclui a continuidade dos DARFs. [Fonte RFB](fontes/2026-12-09/download.html) |
| API07 | `GerarDarfAdquirente` | `POST /rad/{cnpj}` | `gerarDarfAdquirente` → `retGerarDarfAdquirente` | 004 para o DARF anterior. O aditivo de 09/12 usa o recibo de abertura HTTP 201 da revisão 1.1 de 07/12. [Fonte RFB](fontes/2026-12-09/gerar-darf-ad.html) |
| API08 | `GerarDarfContribuinte` | `POST /pcont/{cnpj}` | `gerarDarfContribuinte` → `retGerarDarfContribuinte` | 004 para o DARF anterior. O aditivo de 09/12 usa o recibo de abertura HTTP 201 da revisão 1.1 de 07/12. [Fonte RFB](fontes/2026-12-09/gerar-darf-contrib.html) |
| AUX01 | `Autenticar` | `POST https://api.receitafederal.gov.br/token`, OAuth Client Credentials | `autenticar` → `retAutenticar`; Basic e formulário qualificados nas fontes do emissor | 003; [contrato de acesso](contratos/ACESSO-E-FLUXO.md) |
| AUX02 | `BaixarArquivoRetorno` | `GET` da `urlAssinada` devolvida por API06 | `baixarArquivoRetorno` → `retBaixarArquivoRetorno`, envelope tipado com exatamente uma família final | Débitos em 003, demais consultas em 004 e arquivos DARF no aditivo de 09/12. [Contrato comum](contratos/ESPECIFICACAO.md) |

O serviço auxiliar de autenticação também atende a execução automática dos serviços de negócio: o DEV fornece credenciais por configuração e não precisa obter/copiar token. O manual 1.4 exige cache, informa validade de uma hora e dois tokens/hora. O [contrato de acesso](contratos/ACESSO-E-FLUXO.md) qualifica Basic/formulário e define cache/renovação coordenada, proteção e resposta, sem gravação automática de XML com credenciais/token. O roteiro manterá cache operacional cifrado entre execuções.

Na revisão de 24/11, as páginas lidas publicavam somente produção; esse resultado permanece nas capturas e dossiês históricos. A publicação de 11/12 qualifica PRR para as oito operações de negócio. A DLL seleciona o ambiente antes da autenticação e do transporte; alteração de `Configuracao.TipoAmbiente` após a inicialização exige reinicializar o serviço e é recusada antes de qualquer request. Tíquete, link e arquivo conservam o ambiente da abertura. A compatibilidade de `ni` com oito ou 14 dígitos nos quatro arquivos de consulta e o XML Unimake `1.00` permanecem vigentes.

## Contratos de abertura, acompanhamento e download

| Grupo | Entrada pública e transformação | Resposta pública e validação |
| --- | --- | --- |
| Aberturas API01–04 | XML contém CNPJ base e opção de webhook; mapper leva CNPJ ao path e produz corpo JSON com `urlRetorno`, incluindo string vazia quando não usado. Autorização vem da configuração/autenticação da DLL. | Retorno imediato preserva `tiqueteSolicitacao`, `tEASegundos` (inclusive -1) ou `codigoErro`/`mensagemErro`. HTTP 201 significa solicitação aceita, não arquivo final recebido. |
| Situação API05 | XML fornece tíquete; mapper usa path, sem criar corpo GET. | Preservar estado publicado e erros, inclusive situação expirada em HTTP 200 e o objeto de dados inválidos estruturados quando recebido. |
| Link API06 | XML fornece tíquete; autenticação Bearer da API. | Preservar URL assinada, expiração opcional e erros. O XML deste retorno contém segredo temporário e não deve ir para evidência/log. |
| Arquivo AUX02 | XML fornece família, CNPJ base, tíquete e URL assinada. GET externo sem Bearer nem credenciais da API, respeitando expiração e política de proxy. | O parser usa a família do envio para validar o arquivo. Para DARF, exige HTTP 200 e tíquete idêntico ao pedido. |
| DARF RAD API07 | CNPJ base de oito dígitos no path. O JSON é um objeto com `urlRetorno`, lista de 1 a 99 chaves textuais distintas de 44 pontos de código, opção global e lista numérica paralela no parcial. | HTTP 201 com tíquete e TEA. Erro de abertura com código, mensagem e dados inválidos estruturados quando presentes. |
| DARF PCONT API08 | CNPJ base de oito dígitos no path. O JSON é um objeto com `urlRetorno`, `pa` em `MM/yyyy`, opção e valor decimal obrigatório no parcial. | HTTP 201 com tíquete e TEA. Erro de abertura com código, mensagem e dados inválidos estruturados quando presentes. |
| Autenticação AUX01 | `Configuracao.ClientID/ClientSecret`; Basic normativo, body form-urlencoded `grant_type=client_credentials`, sem inventar scope CBS. | Resposta/erro conforme contrato de acesso; cache por credencial/emissor/ambiente, renovação coordenada e cota própria de dois tokens/hora. |

O [catálogo](contratos/CATALOGO-XML.csv) define 26 raízes, classes e XSDs. O aditivo acrescenta os dois arquivos finais DARF. A [especificação](contratos/ESPECIFICACAO.md) fixa o namespace Unimake e a versão XML 1.00. Os seis JSON Schemas oficiais documentam os formatos dos arquivos JSON da Receita.

## Famílias do arquivo final

| Família / raiz XML | Conteúdo a preservar | Particularidades obrigatórias na especificação e testes |
| --- | --- | --- |
| `retArquivoDebitos` | Identificação, geração, períodos de apuração, débitos/documentos e valores CBS. | Valores 18,2, `excedente` singular, opcionais ausentes, saldo zero obrigatório, múltiplos períodos/documentos e apuração vazia. |
| `retArquivoCreditos` | Identificação, períodos, créditos/documentos e hierarquia de apropriação/utilização/saldo. | Baseline atual usa `excedente` singular e `chave` obrigatória; hierarquia intermediária mesmo com valores zero e ausência de opcionais. |
| `retArquivoPagamentos` | Identificação, arrecadações, pagamentos e composições RAD/PCONT. | `niContribuinte` substitui o antigo `ni_contribuinte`; identificação por tipo, datas e divergência residual do vencimento RAD devem seguir a resolução da 001. |
| `retArquivoRecolhimentos` | Identificação, arrecadações, pagamentos e composições com fornecedor. | Baseline atual restringe `tipo=1`; `niFornecedor`, datas sem horário e chave opcional distinguem este arquivo. |
| `retArquivoDarfAdquirente` | Tíquete, `cdRetorno` e dados da guia, ou mensagem e lista textual do erro. | `DarfAdquirente` (5 no COM). No sucesso, os grupos `darf` e `informacoesPagamento` são individualmente opcionais e validados se presentes. |
| `retArquivoDarfContribuinte` | Tíquete, `cdRetorno` e dados da guia, ou mensagem e lista textual do erro. | `DarfContribuinte` (6 no COM). No sucesso, ambos os grupos são obrigatórios. O pagamento inclui principal, multa, juros e total. |

As seis famílias usam raízes e tipos de resultado distintos. O parser valida números, datas, identificadores, campos opcionais e coleções conforme o contrato da família indicada. Os arquivos JSON publicados usam propriedades fechadas e tipos explícitos.

## Recibos de abertura e fontes dos arquivos

API07 e API08 têm raízes de recibo próprias. O download entrega os dados da guia e de pagamento nas respectivas raízes de arquivo. Abertura e situação preservam `dadosInvalidos` como itens de campo, valor e tipo. O erro no arquivo final usa lista textual.

Os schemas de arquivo usam **Draft 2020-12**. As quatro consultas seguem a captura de 24/11. Os schemas que incluem o tíquete no arquivo final DARF foram capturados em 09/12. [Captura de 24/11](fontes/2026-11-24/README.md) · [Captura de 09/12](fontes/2026-12-09/README.md)

| Operação | Schema JSON oficial de retorno |
| --- | --- |
| Débitos | [debito-retorno.schema.json](https://docs.receitafederal.gov.br/apuracao-cbs/schemas/debito-retorno.schema.json) |
| Créditos | [credito-retorno.schema.json](https://docs.receitafederal.gov.br/apuracao-cbs/schemas/credito-retorno.schema.json) |
| Pagamentos | [pagamento-retorno.schema.json](https://docs.receitafederal.gov.br/apuracao-cbs/schemas/pagamento-retorno.schema.json) |
| Recolhimentos | [recolhimento-retorno.schema.json](https://docs.receitafederal.gov.br/apuracao-cbs/schemas/recolhimento-retorno.schema.json) |
| DARF RAD | [gerar-darf-ad-retorno.schema.json](fontes/2026-12-09/gerar-darf-ad-retorno.schema.json) |
| DARF PCONT | [gerar-darf-contrib-retorno.schema.json](fontes/2026-12-09/gerar-darf-contrib-retorno.schema.json) |

O arquivo DARF preserva exatamente a variante de data recebida, `dataMaximaPagamento` do HTML ou `dataVencimento` do schema. O arquivo RAD é global para o lote, sem resultado individual por DF-e. O pagamento RAD da API03 mantém sua própria divergência de vencimento, data civil no HTML e `date-time` no schema. [Lacunas L09–L13](FONTES-E-REQUISITOS.md#lacunas-e-divergências-a-resolver)

## Responsabilidades e cobertura

A aplicação guarda tíquetes, agenda consultas e decide a retomada. Cada serviço da DLL executa sua operação e devolve XML/`Result`; não existe polling automático, espera de conclusão nem reabertura automática de POST com resposta incerta. A gravação dos XMLs usa a API de persistência existente, sob decisão do consumidor.

A etapa 002 entregou os modelos e XSDs da linha de base. A 003 demonstrou o ciclo de débitos, incluindo autenticação, situação, link e arquivo. A 004 entregou as demais consultas e os serviços de DARF com o contrato síncrono então publicado. O aditivo de 09/12 usa testes de serialização, validação e serviço com transporte controlado para percorrer XML público, requisição HTTP/JSON e retorno XML/`Result` de cada fase.

Incluir estados pendente/processando/concluído/erro/expirado, 400/401/403/404/429/500, corpo inválido, timeout, retorno vazio, token expirado, link expirado, download interrompido e troca indevida de família. Erros de transporte preservam o padrão de exceções da DLL; não fabricar sucesso ou resposta fiscal quando não houve resposta de negócio.

Para o DARF atual, cobrir valor parcial condicional, pagamento total, 1 a 99 chaves RAD, PA PCONT, HTTP 201 e TEA `-1`, erros estruturados, sequência explícita até o arquivo, tíquete, grupos válidos de cada família e datas preservadas. A cota das quatro consultas tem seu próprio escopo. [Casos offline DARF](contratos/DARF.md#verificação-offline-e-disponibilidade-real)

Validação real incremental: 003 autenticação/débitos; 004 demais consultas e geração DARF somente em cenário explicitamente habilitado; 005 consolida resultados e lacunas sem repetir casos válidos. A configuração privada usa credencial DPAPI e metadados locais, conforme [ACESSO-LOCAL.md](ACESSO-LOCAL.md); o modo local de verificação passou sem obter token. Isso não comprova habilitação remota ou libera outra etapa.

O webhook é uma entrada da aplicação consumidora. As aberturas transmitem `urlRetorno` com a URL HTTPS fornecida ou com a string vazia. O acompanhamento sem webhook usa chamadas explícitas à situação.
