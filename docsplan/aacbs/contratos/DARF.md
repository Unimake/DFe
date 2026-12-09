# Contrato dos DARFs assíncronos da AACBS

O RAD abre uma solicitação de DARF na condição de adquirente. O PCONT abre uma solicitação de DARF do contribuinte para um período de apuração. A aplicação guarda o tíquete retornado no POST e decide quando consultar a situação, obter o link e baixar o arquivo final. A [matriz de campos](DARF-CAMPOS.csv) identifica os campos HTTP, JSON e XML por fase. O [catálogo XML](CATALOGO-XML.csv) identifica as classes e XSDs. A especificação acompanha as fontes capturadas em 09/12/2026. [Captura e versões das fontes](../fontes/2026-12-09/README.md)

## Abertura

| Família | Rota de produção | XML de envio | Recibo da abertura |
| --- | --- | --- | --- |
| RAD | `POST https://api.receitafederal.gov.br/apuracao-cbs/v2/rad/{cnpj}` | `gerarDarfAdquirente` | `retGerarDarfAdquirente` |
| PCONT | `POST https://api.receitafederal.gov.br/apuracao-cbs/v2/pcont/{cnpj}` | `gerarDarfContribuinte` | `retGerarDarfContribuinte` |

Os XMLs usam o namespace `http://www.unimake.com.br/dfe/aacbs` e o atributo obrigatório `versao="1.00"`. As duas operações enviam um objeto JSON com `Content-Type: application/json` e autenticação Bearer. O valor de `cnpj` é a base do CNPJ com oito dígitos ASCII, usada no path com os zeros à esquerda. O campo XML opcional `urlRetorno` recebe uma URL HTTPS quando há webhook. Quando estiver ausente ou vazio, o JSON envia `"urlRetorno": ""`. Cada execução faz um único POST de abertura. Os serviços usam as rotas de ambiente qualificadas na DLL. [RAD](../fontes/2026-12-09/gerar-darf-ad.html) · [PCONT](../fontes/2026-12-09/gerar-darf-contrib.html) · [Acesso e ambientes](ACESSO-E-FLUXO.md)

- **RAD** envia `chaveDFE` como array de 1 a 99 textos de 44 caracteres, em ordem e sem duplicadas. No XML, cada chave fica em `chaveDFE/item`. Os textos são preservados, inclusive zeros iniciais e espaços em uma chave que satisfaça o contrato. `opcaoPagamento` se aplica ao lote inteiro. Em `PAGAMENTO_PARCIAL`, inclua `valorDarfParcial/item` para cada chave, na mesma ordem. O JSON transmite a lista paralela de valores numéricos. Para `PAGAMENTO_TOTAL`, omite `valorDarfParcial`.
- **PCONT** transmite `pa` como `MM/yyyy` com mês de 01 a 12, além de `opcaoPagamento`. Em `PAGAMENTO_PARCIAL`, `valorDarfParcial` é obrigatório e segue como um número JSON. Para `PAGAMENTO_TOTAL`, fica fora do JSON.
- Os campos monetários aceitam zero explícito e usam precisão de 18 dígitos, com até 16 inteiros e duas casas fracionárias significativas. Valores são mantidos em `decimal` e os campos XML decimais usam ponto. A representação respeita esses limites sem arredondar. A Receita avalia a elegibilidade fiscal. Para RAD, o principal agregado deve ser de pelo menos R$ 10,00 no total e no parcial. A consulta de situação pode retornar `DADOS_PAGAMENTO_RAD_INVALIDOS` quando o agregado não atingir o mínimo. A DLL preserva o erro recebido.

HTTP 201 com `tiqueteSolicitacao` e `tEASegundos` confirma a abertura. `tEASegundos` é inteiro maior ou igual a `-1`, que indica estimativa indisponível. Persista o tíquete com a família, o CNPJ base, o ambiente e o contexto de acesso antes de acompanhar o processamento. Um erro de abertura reconhecido em HTTP 4xx ou 5xx tem `codigoErro` e `mensagemErro` e pode trazer `dadosInvalidos`. [RAD, §§ 4.3–4.5](../fontes/2026-12-09/gerar-darf-ad.html) · [PCONT, §§ 4.3–4.5](../fontes/2026-12-09/gerar-darf-contrib.html)

## Situação, link e arquivo

1. Use `ConsultarSituacaoSolicitacao` com o tíquete persistido. A aplicação controla o intervalo de acompanhamento ou usa o webhook para receber o aviso de conclusão. `PENDENTE` e `EM_PROCESSAMENTO` mantêm a solicitação em andamento. `ERRO` e `EXPIRADA` trazem `codigoErro` e `mensagemErro`, com `dadosInvalidos` quando presentes no corpo. Os códigos específicos de RAD e PCONT são preservados.
2. Em `CONCLUIDA`, use `ConsultarLinkDownload` no mesmo contexto e mantenha o texto integral de `urlAssinada` e, se entregue, `urlAssinadaExpiraEm`. O guia informa até 240 minutos de processamento e até 48 horas de disponibilidade do arquivo após o aviso de pronto. Respeite a expiração individual da URL.
3. Chame `BaixarArquivoRetorno` com o CNPJ base, o tíquete, a URL assinada, a expiração quando conhecida e a família persistida. O GET usa a URL assinada com redirecionamentos e cookies desabilitados e sem Bearer. O parser exige HTTP 200 e tíquete obrigatório idêntico ao do pedido. O tipo informado no envio seleciona o parser e o ramo do envelope `retBaixarArquivoRetorno`. [Guia assíncrono](../fontes/2026-12-09/guiaapiassincrona.html) · [Situação](../fontes/2026-12-09/situacao-solicitacao.html) · [Link](../fontes/2026-12-09/download.html) · [FAQ](../fontes/2026-12-09/faq.html)

| Família | `tipoConsulta` XML | `TipoConsultaAACBS` (.NET e COM) | Ramo de `Result` | Raiz do arquivo |
| --- | --- | --- | --- | --- |
| RAD | `DARF_ADQUIRENTE` | `DarfAdquirente` (5) | `ArquivoDarfAdquirente` | `retArquivoDarfAdquirente` |
| PCONT | `DARF_CONTRIBUINTE` | `DarfContribuinte` (6) | `ArquivoDarfContribuinte` | `retArquivoDarfContribuinte` |

Na abertura e na situação, `dadosInvalidos` é um **objeto JSON**, projetado em XML como `dadosInvalidos/item`. Cada membro gera um item com `campo` e `valor` textuais, e com atributo obrigatório `tipo` igual a `texto` ou `numero`. A DLL preserva a ordem dos membros, o nome original da chave e, no caso de números, a grafia JSON exata, incluindo sinal, zeros fracionários e expoente quando presentes. Um objeto vazio gera um grupo XML vazio. Propriedades duplicadas e valores booleanos, nulos, objetos ou arrays são incompatíveis com esse contrato. O modelo .NET expõe a coleção em `DadosInvalidos` e o enum `TipoValorDadoInvalidoAACBS` como `Texto = 1` ou `Numero = 2`. [RAD](../fontes/2026-12-09/gerar-darf-ad.html) · [Situação](../fontes/2026-12-09/situacao-solicitacao.html)

## Resultado final

O arquivo JSON tem `tiqueteSolicitacao` e `cdRetorno`. Um HTTP 200 do armazenamento indica que o download respondeu e pode conter um erro de aplicação. Para `DARF_GERADO`, `darf` contém `chavePIX`, `codigoBarras` e `linkDarfPDF`, uma URI absoluta preservada integralmente. `informacoesPagamento` contém data, principal e total. No PCONT, contém também multa e juros. Os valores vêm da Receita e são preservados sem recompor o total. O código de barras é textual. [Schema RAD](../fontes/2026-12-09/gerar-darf-ad-retorno.schema.json) · [Schema PCONT](../fontes/2026-12-09/gerar-darf-contrib-retorno.schema.json)

| Tema | Contrato aplicado |
| --- | --- |
| Grupos de sucesso | O PCONT exige `darf` e `informacoesPagamento`. No RAD, cada grupo é opcional segundo o JSON Schema, embora a tabela HTML descreva ambos no sucesso. A DLL valida por inteiro cada grupo presente. Em RAD, confirme a presença dos campos usados pelo seu processo antes de tratar o resultado como uma guia completa. O retorno representa o lote e não individualiza o desfecho de cada DF-e. |
| Data civil | O HTML publica `dataMaximaPagamento` e os schemas publicam `dataVencimento`. O grupo aceita exatamente uma delas, contendo uma data de calendário `yyyy-MM-dd`, e preserva a grafia recebida. Em .NET, leia `DataMaximaPagamento` ou `DataVencimento` conforme a variante presente. |
| Ramo de erro | Os schemas das duas famílias publicam `DFE_NAO_ENCONTRADO`, `VALOR_PARCIAL_SUPERIOR_DFE`, `CNPJ_NAO_ADQUIRENTE` e `DADOS_DE_ENTRADA_INVALIDOS`. O parser mantém o código e a mensagem no contexto do tipo selecionado pelo envio, inclusive os códigos com alusões ao DF-e no PCONT. A `mensagem` deve ser não vazia. |
| Dados inválidos no arquivo | `dadosInvalidos` é um array de textos não vazios, obrigatório em `DADOS_DE_ENTRADA_INVALIDOS` e opcional nos demais erros. Quando presente, tem ao menos um item e mantém a ordem do JSON. O XML expõe `dadosInvalidos/item` textual e o modelo usa `List<string>`. |

Campos de negócio devem pertencer à fase da chamada. Um POST HTTP 201 comprova a abertura. `cdRetorno` do arquivo qualifica o desfecho de negócio após o download. Um erro de contrato ou transporte pode gerar exceção com o status HTTP disponível e deixar `Result.ErroLocal.Codigo = "SEM_RETORNO"` pela ausência de resultado validado. Em perda da resposta após o envio, preserve a tentativa e o resultado indeterminado para conciliação. O consumidor controla cada execução e o tratamento da ambiguidade. PIX, código de barras e link do PDF são dados do arquivo. O ciclo descrito termina na leitura do JSON final.

## Verificação offline e disponibilidade real

| ID | Caso | Critério |
| --- | --- | --- |
| D01 | Formato XML | Validar namespace, versão e as seis raízes DARF, incluindo serialização, desserialização e envelope. |
| D02 | Envio RAD | Verificar CNPJ base no path, corpo JSON com opção global, chaves textuais ordenadas, 1 e 99 itens, webhook e lista parcial paralela. |
| D03 | Envio PCONT | Verificar CNPJ base no path, PA, webhook, opção e presença condicional do valor. |
| D04 | Validação de envio | Recusar CNPJ inválido, chave fora do tamanho, duplicadas, lotes fora do intervalo, parcial sem valor ou com cardinalidade divergente, período, URL ou opção inválida. |
| D05 | Abertura | Confirmar um POST de negócio, HTTP 201 com tíquete e TEA, inclusive `-1`, e separar erros de API e erros locais. |
| D06 | Valores monetários | Preservar zero, decimais e limite de precisão, com valores de total omitidos no JSON de abertura. |
| D07 | Erros estruturados | Preservar chave, tipo, ordem e grafia dos números na abertura e na situação. Rejeitar tipos incompatíveis e chaves duplicadas. |
| D08 | Continuidade | Simular situação, link e GET do arquivo em chamadas explícitas, com família, tíquete, expiração e URL íntegros. Verificar a ausência de credenciais no download. |
| D09 | Arquivo RAD | Validar os grupos presentes e a ausência admitida de um ou dos dois grupos, as variantes da data e a igualdade exata do tíquete. |
| D10 | Arquivo PCONT | Exigir os dois grupos e multa e juros, aceitar zero explícito, conferir a data e distinguir o resultado do RAD. |
| D11 | Erros finais e transporte | Preservar códigos, mensagens e lista textual no arquivo HTTP 200. Recusar corpo inválido e preservar status ou falha sem nova requisição após timeout ou resposta incompatível. |

A cota oficial de até quatro aberturas por API, por dia e por credencial se refere às quatro consultas. A geração de DARF exige orçamento e cenário próprios para qualquer verificação futura. Este incremento usa somente transporte controlado e exemplos sintéticos. A RAD-01 permanece indeterminada. Uma nova execução real depende de autorização específica para o cenário habilitado e o efeito fiscal esperado. [Limites e evidência da adaptação](../evidencias/DARF-ASSINCRONO-2026-12-09/EXECUCAO.md)
