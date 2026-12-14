# AACBS-001 — Contrato público e regras comuns

A especificação da AACBS-001 foi aprovada pelo DEV em 24/11/2026 e serviu de base à AACBS-002. O aditivo de 09/12/2026 prevalece para RAD e PCONT e define o contrato assíncrono vigente para as duas operações. O incremento PRR de 12/12 qualifica o ambiente e sua seleção explícita. O incremento AACBS-DOMINIOS de 14/12 aplica os domínios atuais de débitos/créditos, com rejeição dos códigos removidos e sem compatibilidade legada, conforme autorização do DEV. A versão do XML Unimake continua `1.00`, as propriedades públicas de origem/documento continuam `int` em .NET/COM e o `ni` dos quatro arquivos de consulta mantém oito/14 dígitos. Os dossiês anteriores preservam o contrato aplicado na época. [Adaptação de 09/12](../evidencias/DARF-ASSINCRONO-2026-12-09/EXECUCAO.md) · [Incremento PRR](../evidencias/PRR-2026-12-12/ENTREGA.md) · [Domínios atuais](CONSULTAS.md#débitos-e-créditos) · [Incremento de 14/12](../evidencias/DOMINIOS-2026-12-14/ENTREGA.md)

## Artefatos e precedência

- [CONSULTAS.md](CONSULTAS.md) e [CONSULTAS-CAMPOS.csv](CONSULTAS-CAMPOS.csv): quatro arquivos finais e suas variantes.
- [DARF.md](DARF.md) e [DARF-CAMPOS.csv](DARF-CAMPOS.csv): duas aberturas assíncronas, recibos com tíquete, acompanhamento, erros e dois arquivos finais.
- [ACESSO-E-FLUXO.md](ACESSO-E-FLUXO.md) e [ACESSO-CAMPOS.csv](ACESSO-CAMPOS.csv): autenticação, aberturas, acompanhamento e download.
- [CATALOGO-XML.csv](CATALOGO-XML.csv): raízes, classes, schemas e resolução dos 26 documentos XML.
- [Fontes de 24/11](../fontes/2026-11-24/README.md) e [captura de 09/12](../fontes/2026-12-09/README.md): documentação e manifestos SHA-256 das versões qualificadas.

As matrizes usam `;`, UTF-8 e as colunas `id`, `contrato`, `origemApi`, `caminhoApi`, `caminhoXml`, `propriedadeCSharp`, `tipoCSharp`, `tipoXsd`, `cardinalidade`, `regra`, `teste`, `fonte`. Uma linha representa campo, grupo, item de coleção, raiz ou metadado, com seu critério de teste proposto. Caminhos com `[*]` são notação de cada item; predicados RAD/PCONT indicam condições, não tags novas. Não são testes já executados.

Esta especificação consolida as decisões comuns. As matrizes detalham as regras dos campos. A compatibilidade de NI nos arquivos finais das consultas e a migração dos DARFs têm escopo e evidência próprios.

O `ni` da raiz dos arquivos finais de débitos, créditos, pagamentos e recolhimentos aceita texto com oito ou 14 dígitos ASCII no XML 1.00 da Unimake. O download preserva o valor integral e compara por igualdade ordinal os oito primeiros dígitos com o `cnpj` do pedido. A autorização inicial para débitos é de 24/11/2026, seguida pela de créditos em 25/11/2026 e pela de pagamentos e recolhimentos em 11/12/2026. [Contrato e histórico das consultas](CONSULTAS.md)

## Identidade e compatibilidade

| Item | Definição para a implementação |
| --- | --- |
| Domínio | `AACBS`, somente CBS; sem seleção de provedores. |
| Namespace C# XML | `Unimake.Business.DFe.Xml.AACBS`. |
| Namespace C# serviços | `Unimake.Business.DFe.Servicos.AACBS`. |
| Namespace XML Unimake | `http://www.unimake.com.br/dfe/aacbs`; identificador próprio, não apresentado como publicação ou endpoint da Receita. |
| Versão XML/XSD | `1.00`, independente do `/v2` HTTP, versão de JSON Schema ou NuGet. |
| Raiz/atributo | Nome do catálogo; `versao="1.00"` obrigatório, não qualificado e fixo. Elementos qualificados no namespace AACBS. |
| Ordem | Sequência do objeto conforme a matriz. A ordem de propriedades JSON não controla a ordem XML. |
| Linguagem/target | C# 7.3, netstandard2.0, namespaces em bloco, documentação pública e INTEROP preservados. |

Identidade numérica do domínio e dos serviços. `TipoDFe.AACBS = 24`. Os serviços são `AACBSAutenticar=140`, `AACBSConsultarDebitos=141`, `AACBSConsultarCreditos=142`, `AACBSConsultarPagamentos=143`, `AACBSConsultarRecolhimentos=144`, `AACBSConsultarSituacaoSolicitacao=145`, `AACBSConsultarLinkDownload=146`, `AACBSBaixarArquivoRetorno=147`, `AACBSGerarDarfAdquirente=148` e `AACBSGerarDarfContribuinte=149`.

## Forma pública dos serviços e modelos

Os dez serviços seguem o padrão CIOT: construtor vazio; construtores com modelo XML ou string XML e `Configuracao`; `Envio` tipado; `Executar()`; `Result` tipado; `RetornoWSXML`, `RetornoWSString` e `HttpStatusCode` herdados; gravação pelo padrão `GravarXmlDistribuicao`. INTEROP recebe a entrada pública equivalente. Para uma coleção pública `Nome`, fornecer `AddNome(T item)`, `GetNome(int index)` e `GetNomeCount()`; ocultar de COM os membros genéricos inadequados e manter os métodos tipados. Não criar um transporte ou um coordenador de negócio paralelo.

Cada raiz do catálogo tem classe pública própria, herdando de `XMLBase`, diretamente ou por base do domínio. Grupos internos são tipos públicos documentados. Os atributos `XmlRoot`, `XmlType`, `XmlElement`, `XmlArray`, `XmlArrayItem`, `XmlAttribute` e `XmlIgnore` definem explicitamente o contrato. Atributos COM seguem o padrão do repositório; membros que não podem ser expostos em COM recebem alternativa compatível ou `ComVisible(false)`.

O catálogo lista 26 XSDs de raiz em `Xml/Schemas/AACBS`. O arquivo `tiposComuns_v1.00.xsd` reúne versão, identificações, decimal, datas, erro local e tipos equivalentes, incluídos no mesmo `targetNamespace`. Tipos complexos específicos de cada família ficam vinculados ao seu contrato. A resolução dos recursos embutidos usa namespace, raiz e versão, inclusive para nomes genéricos como `autenticar`.

`Configuracao.ClientID` e `Configuracao.ClientSecret` já existem. A grafia do campo de preparação “ClientId” é apenas orientação ao usuário; a integração preenche o membro real `ClientID`. Não criar outro par de credenciais com grafia quase igual. Credenciais não entram no XML/JSON fiscal; a DLL prepara o OAuth internamente. `SchemaVersao="1.00"`, `TipoDFe.AACBS`, `Servico` específico e `(int)UFBrasil.AN` identificam a configuração nacional.

### Resultado do download e resultado sem resposta

O `Result` de `BaixarArquivoRetorno` tem tipo concreto `RetBaixarArquivoRetorno`. Seu XML é um envelope Unimake:

```xml
<retBaixarArquivoRetorno xmlns="http://www.unimake.com.br/dfe/aacbs" versao="1.00">
  <retArquivoDebitos versao="1.00">
    <tiqueteSolicitacao>TIQUETE-SINTETICO</tiqueteSolicitacao>
    <ni>00000001</ni>
    <niConsumidor>00000000000001</niConsumidor>
    <geradoEm>2026-11-24T12:00:00Z</geradoEm>
    <apuracao />
  </retArquivoDebitos>
</retBaixarArquivoRetorno>
```

O download materializa um único ramo da tabela conforme `TipoConsulta` informado no XML de envio. Cada filho do envelope também pode ser serializado isoladamente com sua própria raiz.

| `TipoConsultaAACBS` e valor COM | Raiz do arquivo | Propriedade do envelope |
| --- | --- | --- |
| `Debitos` (1) | `retArquivoDebitos` | `ArquivoDebitos` |
| `Creditos` (2) | `retArquivoCreditos` | `ArquivoCreditos` |
| `Pagamentos` (3) | `retArquivoPagamentos` | `ArquivoPagamentos` |
| `Recolhimentos` (4) | `retArquivoRecolhimentos` | `ArquivoRecolhimentos` |
| `DarfAdquirente` (5) | `retArquivoDarfAdquirente` | `ArquivoDarfAdquirente` |
| `DarfContribuinte` (6) | `retArquivoDarfContribuinte` | `ArquivoDarfContribuinte` |

Para cumprir o comportamento amigável de `Result` sem fabricar erro remoto, somente as dez raízes de resultado dos serviços herdam de `RetornoAACBSBase` e admitem uma alternativa local exclusiva:

```xml
<erroLocal><codigo>SEM_RETORNO</codigo><mensagem>Não há retorno disponível para este serviço.</mensagem></erroLocal>
```

Esse grupo tem dois textos obrigatórios não vazios e pertence ao XML Unimake. O tipo de retorno escolhe payload remoto ou `erroLocal`. Falhas de `Executar()` chegam pela exceção e o status recebido permanece em `HttpStatusCode`. Os seis `RetArquivo*` derivam de `XMLBase`, diretamente nas quatro consultas e via `AACBSBase` nos DARFs. Cada tipo tem os campos exigidos para sua família. `erroLocal` pertence ao envelope e às demais raízes de resultado direto dos serviços. A leitura de `Result` consulta o retorno já disponível.

## Regras de campos e tipos

1. Tags derivadas de propriedades remotas preservam nome e caixa, incluindo `niContribuinte`, `chaveDFE`, `numeroDARF`, `tEASegundos` e os nomes OAuth com `_`. C# usa PascalCase com atributos explícitos. Parâmetros de path e metadados locais têm projeção indicada nas matrizes e não vazam ao body.
2. Arrays JSON usam grupos XML com o mesmo nome e filhos `item`. A ordem dos itens e os grupos vazios válidos são preservados. O RAD envia um objeto com opção global, `chaveDFE` e, no parcial, a lista paralela `valorDarfParcial`. São aceitas de 1 a 99 chaves textuais distintas de 44 pontos de código Unicode. O XSD aceita de 44 a 88 unidades UTF-16 e o validador confere a contagem exata de pontos de código. Os itens do XML público rejeitam `xsi:nil`.
3. Aberturas de consultas e DARFs, assim como o contexto de download, usam o CNPJ base no elemento `cnpj`, com oito dígitos ASCII e zeros iniciais preservados. As aberturas enviam esse valor no path e usam `urlRetorno` HTTPS para webhook ou a string vazia no JSON.
4. Montantes são `decimal`, sem passagem por `double`, arredondamento ou recálculo de totais. Opcionais usam `decimal?` em .NET; ausência e zero explícito são distintos. Em COM, usar valor e indicador explícito de presença ou a propriedade Field conforme padrão existente, sem sentinela numérica que colida com valor fiscal. Usar `ValorMonetario18_2`, conforme a matriz; não inventar restrição de sinal.
5. Datas civis são texto `yyyy-MM-dd`, validado como data real, sem hora/fuso. Instantes preservam o texto original e fuso em membro Field; a projeção .NET `DateTimeOffset` e alternativa COM não podem modificar o texto no round-trip. Definir e testar a projeção de fração sub-tick como documentado em CONSULTAS.md. A propriedade Field continua sendo o valor integral do contrato.
6. Objetos fiscais seguem os campos das fontes qualificadas e as variantes explicitamente aceitas. O erro de contrato para `null` sem previsão, nomes duplicados, tipos incompatíveis e campos desconhecidos é sanitizado. Códigos com domínio fechado no schema, como `origem`, `documento`, `tipo`, situação e `cdRetorno` do arquivo DARF, obedecem ao catálogo. Abertura, situação e link preservam `codigoErro` textual no contexto da operação. OAuth segue a regra de ignorar nomes de resposta não reconhecidos. Na abertura e situação, `dadosInvalidos` é objeto de strings ou números representados no XML por itens com campo, valor e tipo. No arquivo DARF, é lista textual.
7. XSD 1.0 valida estrutura, ordem, tipos, cardinalidades e escolhas. Regras condicionais que dependem de `tipo`, `cdRetorno` ou `opcaoPagamento` ficam também no validator do domínio e no parser. Não enfraquecer XSD global para contornar uma condição local.

## Tratamento das divergências e restrições propostas

| Questão | Decisão para revisão do DEV | Limite explícito |
| --- | --- | --- |
| OAuth body/Basic — L01 | POST do mesmo endpoint Receita Integra conforme manual oficial DeRE 1.0.2: Basic, formulário e grant fixo. Não transferir payload/assinatura DeRE para CBS. | Escopo CBS literal não publicado: não inventar `scope`. Autenticação real ainda não executada. |
| Produção restrita — L02 | Rotas das oito operações qualificadas na captura de 12/12, publicadas em 11/12. `TipoAmbiente.Producao=1` seleciona produção; `TipoAmbiente.Homologacao=2` seleciona PRR. Os dois ambientes usam explicitamente o emissor `/token`. | A falta de URI era uma limitação histórica da 003. Publicação documental não comprova habilitação ou funcionamento e não retoma testes reais pausados. Sem fallback. |
| Datas DARF — L09 | Aceitar exatamente uma entre `dataMaximaPagamento` do HTML e `dataVencimento` do schema, preservando a propriedade recebida em XML. | A primeira variante diverge do schema JSON literal. Não alegar conformidade simultânea, nem aceitar ambas/nenhuma. |
| Vencimento RAD — L10 | União restrita de data civil e instante com fuso apenas na composição RAD de pagamentos. PCONT/recolhimentos continuam data. | Preservar a variante e registrar a divergência por caminho/regra, sem dados fiscais. |
| RAD lote/objeto — L11 | Um POST com objeto e opção global abre o lote em HTTP 201. O arquivo final é global e o JSON Schema permite a ausência de cada grupo `darf` e `informacoesPagamento`. | Confira os grupos presentes antes de usar a guia. O arquivo tampouco individualiza o desfecho de cada DF-e. O PCONT exige ambos os grupos no sucesso. |
| CNPJ DARF — L12 | Oito dígitos conforme as revisões de 07/12 capturadas em 09/12. | Códigos PCONT permanecem no contexto da operação, inclusive os que fazem alusão a DF-e ou adquirente. |
| Limites/PDF — L13 | Lote RAD de 1 a 99 chaves. O arquivo final conserva a URI do PDF para o consumidor. | As fontes qualificam a cota das quatro consultas. A geração de DARFs tem orçamento próprio por cenário e idempotência sem contrato publicado. |
| Formato monetário | Aplicar 18,2 das tabelas, mais a granularidade em centavos dos schemas; zero opcional explícito é preservado. | Não inferir proibição de valores negativos; resposta além da magnitude suportada é incompatibilidade, sem arredondar. |

As propostas de L09/L10 são compatibilidade deliberada com duas formas publicadas, não afirmação de correção da documentação. A validação dos fixtures contra JSON Schema oficial deve identificar esses desvios esperados, em vez de alterar silenciosamente os arquivos oficiais ou marcar falsamente conformidade.

## Transporte, erros e retomada

Endpoint/método vêm da configuração embutida da operação e ambiente. GET situação/link não tem body. O GET externo usa somente a URL assinada e a política explícita de proxy, sem Bearer, credenciais do servidor ou certificado de cliente da API. HTTPS e validação TLS permanecem ativos. Parâmetros de path opacos são codificados, sem mudar seu conteúdo.

O ambiente fica fixado na inicialização. Alteração de `Configuracao.TipoAmbiente` depois do construtor/`Inicializar` é recusada antes de autenticação ou tráfego; o consumidor deve reinicializar explicitamente. O contexto persistido do tíquete inclui ambiente, contribuinte, família e credencial. Situação, link e URL assinada pertencem à abertura original; não migrar tíquetes ou links entre produção e PRR.

Preservar status HTTP e corpo de negócio reconhecido até XML/`Result`, inclusive erro documentado em status não 2xx. Se o corpo não for reconhecível, registrar status conhecido e lançar falha sanitizada, sem produzir sucesso vazio ou XML fiscal inventado. A implementação adapta o caminho comum apenas onde necessário: seus traces e exceções de parsing devem passar em testes sentinela antes de dados reais.

No começo de cada `Executar()`, antes de preparação/autenticação, limpar resultado tipado em cache, `RetornoWSXML`, `RetornoWSString`, `RetornoWSRawString`, `RetornoWSStream` e status anterior. `HttpStatusCode=(HttpStatusCode)0` representa ausência de resposta HTTP da operação atual, sem inventar status de sucesso. Disponibilizar o status efetivamente recebido mesmo quando o parsing falhar depois; isso exige ajuste delimitado no ponto de propagação do transporte, com regressão. Não herdar o status da chamada anterior. Token servido do cache não tem HTTP atual; HTTP de uma autenticação auxiliar não se torna HTTP de negócio que não ocorreu.

Cada execução faz no máximo um request de negócio, além da autenticação estritamente necessária. Não repetir POST após 401/429/500, timeout ou resposta perdida. Uma próxima chamada explícita pode ocorrer depois de o consumidor resolver o contexto; não existe retry implícito de negócio. Nenhum status de solicitação é sonda oficial de disponibilidade.

O consumidor associa o tíquete à família persistida. Os quatro arquivos de consulta validam o CNPJ base e o tíquete. A forma `apuracao:[]` é comum às quatro consultas. Nos DARFs, o arquivo HTTP 200 traz tíquete obrigatório, comparado exatamente ao pedido. A família escolhida no envio determina qual contrato é aplicado ao arquivo da guia.

Cache de token usa identidade derivada irreversível da credencial, ambiente e endpoint de autenticação; mudança de segredo não reutiliza cache antigo. O limite conservador de duas emissões/hora é coordenado por emissor e ClientID e não se reinicia por ambiente, rotação de segredo, instância, contribuinte ou teste. A identidade de execução inclui ainda operação, empresa e entrada. Cache persistente cifrado e journal pertencem ao suporte de testes; a DLL não procura arquivos particulares ou cria polling/persistência de negócio.

## Verificações comuns exigidas na implementação

| ID | Critério a demonstrar |
| --- | --- |
| COM-01 | As 26 raízes e includes do catálogo resolvem domínio, serviço, versão e namespace, inclusive a distinção de XML de outra raiz. |
| COM-02 | Cada linha das três matrizes tem asserção adequada de serialização/mapper/validação; campos opcionais têm ausência e presença, inclusive zero. Casos referenciados existem. |
| COM-03 | Arquivos finais independentes e envelope de download validam; escolha de exatamente uma família, erro local somente no envelope e leitura .NET/COM concreta. Rejeitar `erroLocal` aninhado no filho de arquivo. |
| COM-04 | `Result` antes de executar gera objeto com `erroLocal` amigável, sem request e sem código remoto falso. Reuso após sucesso seguido de timeout não expõe XML/arquivo/HTTP anterior; HTTP recebido antes de erro de parser é preservado. Token do cache não repete o HTTP da emissão. Leitura repetida de Result não altera XML nem gera tráfego. |
| COM-05 | XML inválido, ambiente inválido/sem endpoint ou mudança de ambiente após inicialização impede autenticação e request; reinicialização explícita é exigida. Produção e PRR não trocam fonte, credencial, tíquete ou link para obter sucesso. |
| COM-06 | Status, códigos/mensagens/listas reconhecidos e falhas de transporte permanecem distintos. Nenhum dado sensível em trace, exceção, asserção ou evidência. |
| COM-07 | Contar requests; GETs sem corpo, storage sem credenciais/certificado e proxy explícito em todos os caminhos; nenhum retry ou sonda oculta. |
| COM-08 | INTEROP_Release e build principal; coleções com métodos COM, opcionais sem perda de presença e datas sem perda da representação XML. |
| COM-09 | Roteiro real lê acesso DPAPI sem valores em comandos/logs, usa cache/cotas e retoma tíquete sem reabrir; PRR e DARF obedecem às restrições aprovadas. |

A AACBS-001 verificou completude e consistência documental, hashes e matrizes. Os dossiês das etapas registram quais casos foram exercitados na linha de base anterior. O aditivo de 09/12 define a revalidação offline dos contratos DARF assíncronos. [Dossiê da AACBS-001](../evidencias/AACBS-001/tentativa-0001/ENTREGA.md) · [Adaptação de 09/12](../evidencias/DARF-ASSINCRONO-2026-12-09/EXECUCAO.md)
