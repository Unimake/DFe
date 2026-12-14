# Uso da Apuração Assistida da CBS por XML

A Unimake.DFe recebe XML de envio e entrega XML de retorno para a Apuração Assistida da CBS (AACBS). As consultas e os pedidos de DARF RAD e PCONT são assíncronos. A aplicação abre a solicitação, guarda o tíquete e decide quando consultar a situação, obter o link e baixar o arquivo final. A DLL cuida da autenticação das chamadas à Receita e da conversão entre os XMLs públicos e os formatos da API.

## Configuração

- Use a credencial **Receita Integra** habilitada para a empresa consultada e o ambiente autorizado. Preencha `Configuracao.ClientID` e `Configuracao.ClientSecret` pelos meios protegidos que a aplicação já usa. Esses valores ficam fora dos XMLs. A AACBS usa OAuth Client Credentials sem certificado digital de cliente.
- Selecione explicitamente o ambiente antes de inicializar o serviço: **Produção**, `Configuracao.TipoAmbiente = TipoAmbiente.Producao` (`1` no COM); **Produção Restrita (PRR)**, `TipoAmbiente.Homologacao` (`2` no COM). A DLL usa, respectivamente, as bases `https://api.receitafederal.gov.br/apuracao-cbs/v2` e `https://api.receitafederal.gov.br/prr-apuracao-cbs/v2`. As oito rotas PRR foram publicadas em 11/12/2026 e qualificadas documentalmente em 12/12. Não há fallback entre ambientes. [Ambientes e acesso](../contratos/ACESSO-E-FLUXO.md)
- Os dois ambientes autenticam explicitamente por `POST https://api.receitafederal.gov.br/token`, sem `/prr/token`. O cache isola os tokens por ambiente e credencial; a cota conservadora de duas emissões/hora continua compartilhada pelo mesmo emissor e ClientID. Trocar ambiente não libera outra cota.
- Se alterar `Configuracao.TipoAmbiente` depois de construir/inicializar o serviço, reinicialize-o explicitamente. A execução recusa a alteração antes de autenticação ou transporte. Guarde tíquete, família, CNPJ base, credencial e ambiente juntos; situação, link e download retomam esse ambiente original. Um tíquete opaco não informa seu ambiente à DLL.
- Os serviços fiscais obtêm o token Bearer automaticamente e o reutilizam no cache do processo por contexto de autenticação. `Autenticar` é auxiliar para quem precisa obter ou verificar o token explicitamente. Valide `Result.ErroLocal`, `Result.Error` e a presença de `Result.AccessToken`. Um token reutilizado pode vir com `HttpStatusCode = 0`, pois a consulta ao cache não emite HTTP. `ExpiresIn` mantém o prazo da emissão original, sem reiniciar a validade a cada leitura.
- Na API .NET, `Configuracao.AACBSToken` aceita um token válido já obtido e gerenciado pelo consumidor, sem o prefixo `Bearer`, e substitui a autenticação auxiliar das chamadas fiscais. O consumidor controla validade e identidade nesse modo. Em COM, use `ClientID` e `ClientSecret` com a autenticação integrada. O download externo usa somente a URL assinada como destino, sem enviar o token ou as credenciais da Receita.

A publicação documental de PRR não comprova habilitação nem funcionamento real. Os testes reais permanecem pausados por decisão do DEV em 11/12; o PCONT HTTP 403, a RAD-01 e as demais pendências não foram reconciliados por este incremento. O relato de encerramento de Beta em 14/12 não altera as URLs de produção. [Evidência PRR e limites](../evidencias/PRR-2026-12-12/ENTREGA.md) · [Pausa operacional](../evidencias/PAUSA-TESTES-REAIS-2026-12-11/REGISTRO.md)

## Serviços e arquivos de exemplo

As classes de serviço estão em `Unimake.Business.DFe.Servicos.AACBS` e os modelos em `Unimake.Business.DFe.Xml.AACBS`. Cada arquivo da tabela tem a raiz correspondente ao nome sem `.xml`, o namespace `http://www.unimake.com.br/dfe/aacbs` e o atributo `versao="1.00"`. A versão identifica o XML Unimake e é independente da versão HTTP.

| Serviço | XML de envio | XML de retorno |
| --- | --- | --- |
| `Autenticar` | [autenticar.xml](exemplos/autenticar.xml) | [retAutenticar.xml](exemplos/retAutenticar.xml) |
| `ConsultarDebitos` | [consultarDebitos.xml](exemplos/consultarDebitos.xml) | [retConsultarDebitos.xml](exemplos/retConsultarDebitos.xml) |
| `ConsultarCreditos` | [consultarCreditos.xml](exemplos/consultarCreditos.xml) | [retConsultarCreditos.xml](exemplos/retConsultarCreditos.xml) |
| `ConsultarPagamentos` | [consultarPagamentos.xml](exemplos/consultarPagamentos.xml) | [retConsultarPagamentos.xml](exemplos/retConsultarPagamentos.xml) |
| `ConsultarRecolhimentos` | [consultarRecolhimentos.xml](exemplos/consultarRecolhimentos.xml) | [retConsultarRecolhimentos.xml](exemplos/retConsultarRecolhimentos.xml) |
| `ConsultarSituacaoSolicitacao` | [consultarSituacaoSolicitacao.xml](exemplos/consultarSituacaoSolicitacao.xml) | [retConsultarSituacaoSolicitacao.xml](exemplos/retConsultarSituacaoSolicitacao.xml) |
| `ConsultarLinkDownload` | [consultarLinkDownload.xml](exemplos/consultarLinkDownload.xml) | [retConsultarLinkDownload.xml](exemplos/retConsultarLinkDownload.xml) |
| `BaixarArquivoRetorno` | [baixarArquivoRetorno.xml](exemplos/baixarArquivoRetorno.xml) | [retBaixarArquivoRetorno.xml](exemplos/retBaixarArquivoRetorno.xml) |
| `GerarDarfAdquirente` (RAD) | [gerarDarfAdquirente.xml](exemplos/gerarDarfAdquirente.xml) | [retGerarDarfAdquirente.xml](exemplos/retGerarDarfAdquirente.xml) |
| `GerarDarfContribuinte` (PCONT) | [gerarDarfContribuinte.xml](exemplos/gerarDarfContribuinte.xml) | [retGerarDarfContribuinte.xml](exemplos/retGerarDarfContribuinte.xml) |

O envelope `RetBaixarArquivoRetorno` contém a propriedade da família selecionada. O exemplo do envelope contém débitos. Os seis tipos de arquivo da tabela também podem ser usados como documentos XML independentes.

| `tipoConsulta` no XML | `TipoConsultaAACBS` em .NET (valor COM) | Propriedade de `Result` | XML independente |
| --- | --- | --- | --- |
| `DEBITOS` | `Debitos` (1) | `ArquivoDebitos` | [retArquivoDebitos.xml](exemplos/retArquivoDebitos.xml) |
| `CREDITOS` | `Creditos` (2) | `ArquivoCreditos` | [retArquivoCreditos.xml](exemplos/retArquivoCreditos.xml) |
| `PAGAMENTOS` | `Pagamentos` (3) | `ArquivoPagamentos` | [retArquivoPagamentos.xml](exemplos/retArquivoPagamentos.xml) |
| `RECOLHIMENTOS` | `Recolhimentos` (4) | `ArquivoRecolhimentos` | [retArquivoRecolhimentos.xml](exemplos/retArquivoRecolhimentos.xml) |
| `DARF_ADQUIRENTE` | `DarfAdquirente` (5) | `ArquivoDarfAdquirente` | [retArquivoDarfAdquirente.xml](exemplos/retArquivoDarfAdquirente.xml) |
| `DARF_CONTRIBUINTE` | `DarfContribuinte` (6) | `ArquivoDarfContribuinte` | [retArquivoDarfContribuinte.xml](exemplos/retArquivoDarfContribuinte.xml) |

Os 26 XMLs são massas sintéticas para leitura, validação e serialização offline. Use-os para conhecer a estrutura. Em operação, forneça os dados autorizados e use o tíquete e a URL devolvidos pelo serviço para a própria solicitação. Nunca envie os exemplos à Receita nem use seus tokens ou links fictícios em chamadas. Os arquivos de retorno servem como referência do resultado de cada etapa. [Catálogo XML e XSDs](../contratos/CATALOGO-XML.csv)

## Consultas da abertura ao arquivo final

Os aplicativos de demonstração em C#, Object Pascal/Lazarus, Visual FoxPro, VB6 e xHarbour incluem aberturas de débitos, créditos, pagamentos e recolhimentos, além de RAD e PCONT. Os novos botões de pagamentos/recolhimentos consultam registros e não efetuam pagamentos. As etapas de situação, link e download são acionadas manualmente para o mesmo tíquete. [Exemplos e verificações offline](../evidencias/EXEMPLOS-PAGAMENTOS-RECOLHIMENTOS-2026-12-11/ENTREGA.md)

1. **Abra a consulta** com o serviço da família desejada. O envio usa os oito dígitos da base do CNPJ da matriz, sem máscara e com zeros iniciais. Para acompanhar por situação, omita `urlRetorno` ou deixe-a vazia. Se a aplicação hospedar um webhook, informe uma URL HTTPS. Guarde a tentativa antes do POST. HTTP 201 com `tiqueteSolicitacao` e `tEASegundos` confirma a abertura. Persista o tíquete imediatamente com a família, a base do CNPJ e o contexto de credencial e ambiente. A estimativa pode ser `-1` quando indisponível.
2. **Retome pelo tíquete** com `ConsultarSituacaoSolicitacao` no mesmo contexto. Guarde `PENDENTE` e `EM_PROCESSAMENTO` para acompanhamento posterior. Em `CONCLUIDA`, passe à consulta de link. Em `ERRO` ou `EXPIRADA`, registre o desfecho e trate os campos de erro presentes. `EXPIRADA` pode vir com HTTP 200.
3. **Obtenha o link** com `ConsultarLinkDownload`, usando o mesmo tíquete. Guarde `urlAssinada` e, se fornecida, `urlAssinadaExpiraEm` sob acesso protegido. Preserve a URL inteira, incluindo a query e seus escapes. A FAQ indica disponibilidade de até 48 horas a partir do aviso de pronto. Respeite também a expiração individual quando conhecida. Se o instante do aviso for desconhecido, use apenas a informação efetivamente disponível e a política operacional da aplicação.
4. **Baixe e leia o XML final** chamando `BaixarArquivoRetorno` com a família, a base do CNPJ e o tíquete da abertura, além da URL e da expiração fornecidas. A DLL valida o contexto e entrega o ramo indicado da tabela. Uma apuração vazia pode ser válida, por isso mantenha a família associada ao tíquete mesmo quando nenhum item vier no arquivo. Descarte a URL após o uso ou a expiração. Um download incompleto exige tratar a falha e preservar o tíquete. A possibilidade de renovar ou reutilizar o link depende da Receita.

No XML de retorno de débitos, créditos, pagamentos e recolhimentos, o `ni` da raiz aceita oito ou 14 dígitos ASCII. No download, a DLL exige que os oito primeiros dígitos sejam exatamente os do `cnpj` do pedido e preserva o texto inteiro, inclusive zeros à esquerda. Os XMLs sintéticos desta página usam `ni` com oito dígitos. As quatro aberturas de consulta e o pedido de download exigem `cnpj` com oito dígitos. [Contrato das consultas](../contratos/CONSULTAS.md)

Os arquivos finais de débitos e créditos usam os domínios públicos atuais qualificados em 14/12/2026. `Origem` e `Documento` continuam `int` em .NET/COM: débitos aceitam 23 origens, créditos aceitam somente `0, 20, 23, 32, 52`, e ambas as famílias aceitam os documentos `55, 57, 62, 63, 65, 66, 67, 83, 91, 92, 93, 97, 98`. Os documentos antigos `64/94` e as origens removidas de crédito são rejeitados. O DEV dispensou compatibilidade com esses códigos antigos; não há remapeamento numérico. A origem `55` continua válida em débito com a descrição atual de devolução por perecimento, e é inválida em crédito. A mesma regra vale para o XML independente e o envelope de download, preservando a versão `1.00`. [Conjuntos exatos e fontes](../contratos/CONSULTAS.md#débitos-e-créditos) · [Evidência offline do incremento](../evidencias/DOMINIOS-2026-12-14/ENTREGA.md)

## Exemplo .NET com um XML de envio

Inclua as diretivas `using` no arquivo e os métodos na classe da aplicação que já referencia a DLL. Passe o caminho de um XML autorizado com a estrutura de `consultarDebitos.xml` e as credenciais carregadas pelo consumidor. A aplicação chama cada operação no momento devido e fornece a família, a base e o tíquete do seu próprio registro persistido.

```csharp
using System.IO;
using Unimake.Business.DFe.Servicos;
using Modelo = Unimake.Business.DFe.Xml.AACBS;
using Servico = Unimake.Business.DFe.Servicos.AACBS;

// Métodos da aplicação consumidora
static Configuracao CriarConfiguracaoBeta(string clientId, string clientSecret)
{
    return new Configuracao
    {
        TipoAmbiente = TipoAmbiente.Producao,
        ClientID = clientId,
        ClientSecret = clientSecret
    };
}

static Servico.ConsultarDebitos AbrirDebitos(string caminhoXml, Configuracao configuracao)
{
    var servico = new Servico.ConsultarDebitos(File.ReadAllText(caminhoXml), configuracao);
    servico.Executar();
    return servico;
}

static Servico.ConsultarSituacaoSolicitacao ConsultarSituacao(
    string tiquetePersistido, Configuracao configuracao)
{
    var envio = new Modelo.ConsultarSituacaoSolicitacao { TiqueteSolicitacao = tiquetePersistido };
    var servico = new Servico.ConsultarSituacaoSolicitacao(envio, configuracao);
    servico.Executar();
    return servico;
}

static Servico.ConsultarLinkDownload ObterLink(string tiquetePersistido, Configuracao configuracao)
{
    var envio = new Modelo.ConsultarLinkDownload { TiqueteSolicitacao = tiquetePersistido };
    var servico = new Servico.ConsultarLinkDownload(envio, configuracao);
    servico.Executar();
    return servico;
}

static Servico.BaixarArquivoRetorno Baixar(
    TipoConsultaAACBS familia, string cnpjBase, string tiquetePersistido,
    Modelo.RetConsultarLinkDownload link, Configuracao configuracao)
{
    var envio = new Modelo.BaixarArquivoRetorno
    {
        TipoConsulta = familia,
        Cnpj = cnpjBase,
        TiqueteSolicitacao = tiquetePersistido,
        UrlAssinada = link.UrlAssinada,
        UrlAssinadaExpiraEmField = link.UrlAssinadaExpiraEmField
    };
    var servico = new Servico.BaixarArquivoRetorno(envio, configuracao);
    servico.Executar();
    return servico;
}
```

- Após a abertura, leia `abertura.HttpStatusCode` e `abertura.Result`. Se HTTP for 201, `ErroLocal` e `CodigoErro` estiverem ausentes e houver `TiqueteSolicitacao`, persista esse valor. Para outras famílias, troque a classe e o XML da abertura. As quatro classes expõem os mesmos campos de abertura.
- No acompanhamento, compare `situacao.Result.Situacao` com `SituacaoSolicitacaoAACBS.Concluida` depois de verificar HTTP, `ErroLocal` e `CodigoErro`. Chame `ObterLink` somente após a conclusão. Antes de `Baixar`, confira HTTP 200, ausência de erro e presença de `link.Result.UrlAssinada`. `UrlAssinadaExpiraEmField` mantém a forma textual devolvida.
- Em um download de débitos, leia `download.Result.ArquivoDebitos` depois de verificar HTTP 200 e `ErroLocal`. Para as outras famílias use a propriedade indicada na tabela. Para guardar o envelope validado, use `download.RetornoWSString`. Para gravar só o filho em .NET, use `GerarXML()` no modelo e grave o documento com `XmlWriterSettings.NewLineHandling = NewLineHandling.Entitize` para preservar as quebras de linha nos valores. Em COM, obtenha o texto do modelo com `GerarXMLString()`. A DLL também expõe `GravarXmlDistribuicao(pasta, nomeArquivo, conteudoXML)`, que grava em UTF-8 e depende da aplicação para proteção do destino.
- Para ler o arquivo de exemplo sem rede, use `XMLUtility.Deserializar<Modelo.RetArquivoDebitos>(File.ReadAllText(caminhoXml))` com `Unimake.Business.DFe.Utility.XMLUtility`. A leitura de um XML de demonstração não executa o serviço.

## INTEROP/COM

Com a versão INTEROP da DLL registrada, crie o modelo pelo ProgId `Unimake.Business.DFe.Xml.AACBS.<Classe>` e o serviço pelo ProgId `Unimake.Business.DFe.Servicos.AACBS.<Classe>`. Preencha o modelo com os dados da sua aplicação e chame `servico.Executar(modelo, configuracao)`. A sobrecarga COM recebe o modelo XML tipado. Para montar esse modelo a partir de um arquivo XML em VBScript, leia as tags do namespace AACBS com o parser do consumidor e atribua as propriedades correspondentes.

```vbscript
Function AbrirDebitos(cnpjBase, clientId, clientSecret)
    Dim cfg, envio, servico, resultado
    Set cfg = CreateObject("Unimake.Business.DFe.Servicos.Configuracao")
    cfg.TipoAmbiente = 1
    cfg.ClientID = clientId
    cfg.ClientSecret = clientSecret

    Set envio = CreateObject("Unimake.Business.DFe.Xml.AACBS.ConsultarDebitos")
    envio.Cnpj = cnpjBase
    envio.UrlRetorno = ""
    Set servico = CreateObject("Unimake.Business.DFe.Servicos.AACBS.ConsultarDebitos")
    servico.Executar envio, cfg

    Set resultado = servico.Result
    If servico.HttpStatusCode <> 201 Or Not (resultado.ErroLocal Is Nothing) Then
        Err.Raise vbObjectError + 201, "AACBS", "Abertura sem confirmação"
    End If
    If Len(resultado.CodigoErro & "") > 0 Or Len(resultado.TiqueteSolicitacao & "") = 0 Then
        Err.Raise vbObjectError + 202, "AACBS", "Abertura sem tíquete"
    End If
    AbrirDebitos = resultado.TiqueteSolicitacao
End Function
```

Trate erros COM na aplicação chamadora e persista o tíquete retornado pela função. Para retomar, crie os modelos `ConsultarSituacaoSolicitacao` e `ConsultarLinkDownload` com `TiqueteSolicitacao` e chame os serviços correspondentes separadamente. A situação COM vale 1 para pendente, 2 para em processamento, 3 para concluída, 4 para erro e 5 para expirada. No modelo `BaixarArquivoRetorno`, preencha `TipoConsulta` com o valor COM da família da tabela, `Cnpj`, `TiqueteSolicitacao`, `UrlAssinada` e `UrlAssinadaExpiraEmField` quando houver expiração. Leia o ramo tipado em `servico.Result` ou todo o envelope em `servico.RetornoWSString`.

Para abrir um DARF RAD em COM, crie o modelo `Unimake.Business.DFe.Xml.AACBS.GerarDarfAdquirente` e o serviço correspondente. Preencha `Cnpj` com oito dígitos, `UrlRetorno` e a opção global `OpcaoPagamento`. Adicione as chaves com `AddChaveDFE(chave)` e, no parcial, os valores correspondentes com `AddValorDarfParcial(valorTexto)`, usando ponto como separador decimal. As coleções expõem `GetChaveDFE(indice)`, `GetChaveDFECount()`, `GetValorDarfParcial(indice)` e `GetValorDarfParcialCount()`. Para PCONT, use a classe `GerarDarfContribuinte` e informe `Pa` e, no parcial, `ValorDarfParcialField`.

Após `servico.Executar(modelo, configuracao)`, leia `TiqueteSolicitacao` e `TEASegundosField` no recibo HTTP 201. Em erro de abertura ou de situação, leia a coleção estruturada com `GetDadosInvalidosCount()` e `GetDadosInvalidos(indice)`. Cada item expõe `Campo`, `Valor` e `Tipo` (1 para texto e 2 para número). No arquivo final, os mesmos métodos de acesso retornam strings para os itens da lista de erro. Os índices sempre começam em zero. [Contrato DARF](../contratos/DARF.md)

## DARF RAD e PCONT da abertura ao arquivo final

Para uma futura verificação real, obtenha confirmação específica do DEV para a família, o CNPJ base de oito dígitos, o período ou as chaves habilitadas, a opção de pagamento e o orçamento. Use os XMLs de exemplo em leitura e em testes com transporte simulado.

1. **Abra a solicitação.** Para RAD, preencha `chaveDFE/item` com 1 a 99 chaves textuais de 44 caracteres, em ordem e sem duplicadas. `opcaoPagamento` vale para o lote inteiro. Em `PAGAMENTO_PARCIAL`, envie `valorDarfParcial/item` para cada chave, na mesma ordem. Para PCONT, use `pa` em `MM/yyyy` e, no parcial, um `valorDarfParcial` na raiz. O JSON da opção `PAGAMENTO_TOTAL` omite o campo parcial. Sem webhook, a DLL envia `urlRetorno` como string vazia. Crie `new Servico.GerarDarfAdquirente(File.ReadAllText(caminhoXml), configuracao)` ou `new Servico.GerarDarfContribuinte(File.ReadAllText(caminhoXml), configuracao)` e chame `Executar()` uma vez.
2. **Guarde o recibo.** Confirme HTTP 201, tíquete e ausência de erros em `Result`. Persista `TiqueteSolicitacao` com o CNPJ base, o ambiente, o contexto de credencial e a família. `TEASegundos = -1` representa estimativa indisponível. O recibo confirma o início do processamento.
3. **Acompanhe o tíquete.** Use `ConsultarSituacaoSolicitacao` e chame `ConsultarLinkDownload` em `CONCLUIDA`. Em `ERRO` ou `EXPIRADA`, trate `CodigoErro`, `MensagemErro` e `DadosInvalidos` quando presentes. Por exemplo, o mínimo agregado de R$ 10,00 do RAD é avaliado pela Receita e pode resultar em `DADOS_PAGAMENTO_RAD_INVALIDOS` na situação.
4. **Baixe e confira o resultado final.** No método `Baixar` do exemplo .NET, use `TipoConsultaAACBS.DarfAdquirente` ou `TipoConsultaAACBS.DarfContribuinte`. A DLL confere o tíquete do arquivo com o pedido. Após HTTP 200 e ausência de erro local, leia `Result.ArquivoDarfAdquirente` ou `Result.ArquivoDarfContribuinte`. Confira `CdRetorno`. O erro de aplicação traz `Mensagem` e pode trazer a lista textual `DadosInvalidos`.

Em `DARF_GERADO`, o PCONT exige `Darf` e `InformacoesPagamento`, com principal, multa, juros e total no segundo grupo. No RAD, o JSON Schema permite a ausência de um ou dos dois grupos. Antes de usar os dados de uma guia RAD, confira a presença dos grupos necessários. O resultado RAD é global para o lote. Ambos preservam a variante recebida da data, `dataMaximaPagamento` ou `dataVencimento`. PIX, código de barras e `linkDarfPDF` são dados retornados para o consumidor. [Contratos RAD e PCONT](../contratos/DARF.md)

## Erros, retomada e cotas

| Observação | Tratamento |
| --- | --- |
| `Result.ErroLocal.Codigo = "SEM_RETORNO"` | Indica falta de retorno validado da operação. Verifique a exceção da execução e o HTTP conhecido. O código é local. |
| Retorno reconhecido com erro de aplicação | Leia `Error` na autenticação. Na abertura e na situação, leia `CodigoErro` e `MensagemErro`, além de `DadosInvalidos` estruturados quando disponíveis nos resultados DARF e de situação. No arquivo final de DARF, leia `CdRetorno`, `Mensagem` e a lista textual `DadosInvalidos` quando presente, inclusive em um download HTTP 200. Preserve esses dados onde tiverem proteção adequada. |
| Exceção de validação, transporte ou contrato | Capture a exceção que chega do construtor ou de `Executar()`. Se o serviço recebeu resposta mas o corpo era incompatível, a execução pode falhar com `HttpStatusCode` ainda preenchido. HTTP zero indica ausência de status da operação atual, inclusive em falha OAuth anterior ao negócio. |
| HTTP 401, 403 ou 429 | A DLL invalida o token automático usado em um 401 fiscal, sem repetir a chamada. Verifique o contexto de autenticação ou autorização antes de nova tentativa. Em 429, interrompa o envio e respeite a cota aplicável. |
| POST enviado sem confirmação | Mantenha o resultado como ambíguo. Retome pelo tíquete se ele já for conhecido ou encaminhe para conciliação. Uma nova abertura ou emissão automática pode duplicar efeitos e consumir cota. |

A aplicação coordena pausa, limite de acompanhamento, agendamento, persistência de tíquetes e contagem de chamadas. A DLL executa uma operação explícita por vez, sem polling, reabertura ou reenvio automático. A FAQ informa até quatro aberturas por API, dia e credencial, com virada à meia-noite sem fuso definido. O guia informa até 240 minutos de processamento. A contagem local é conservadora e não comprova saldo oficial. Não aplique a cota de abertura aos GETs nem a presuma para DARFs. [Acompanhamento e cotas](../contratos/ACESSO-E-FLUXO.md)

Receita Integra documenta uma hora de validade do token e até duas emissões por hora. O cache automático atende ao processo atual. Quando houver vários processos, cabe ao consumidor coordenar reuso e orçamento por credencial e emissor, inclusive após reinícios. O harness de testes usa cache cifrado DPAPI, sincronização entre processos e registro local das tentativas. Seus limites de execução pertencem ao roteiro de teste. [Roteiro local e limites](../ACESSO-LOCAL.md)

Trate tokens, credenciais, tíquetes, URLs assinadas, campos de DARF e XMLs fiscais como dados protegidos. Restrinja o acesso a arquivos operacionais e mantenha-os fora do controle de versão. Para diagnóstico, registre a operação, a fase, o status HTTP disponível e uma categoria de erro sanitizada. Evite incluir corpo bruto, query, valores de credenciais ou arquivos fiscais em logs e evidências.

## Estado da verificação real em Produção Beta

| Operação | Evidência e condição de retomada |
| --- | --- |
| Autenticação, débitos, situação, link e download | O ciclo real de débitos terminou com XML validado e apuração vazia. A materialização dos grupos com itens foi coberta offline. [Evidência AACBS-003](../evidencias/AACBS-003/tentativa-0001/ENTREGA.md) |
| Créditos | Abertura, situação, link e download responderam no Beta. Após aprovação do NI 8/14, o original cifrado foi processado integralmente pela DLL final na 005, sem nova chamada remota: dois períodos e 27 créditos, NI14 preservado, XSDs e conteúdo válidos. XML cifrado e journal finalizado; todos os demais campos do journal preservados. [Verificação AACBS-005](../evidencias/AACBS-005/tentativa-0001/VERIFICACAO-REAL-CREDITOS.json) |
| Pagamentos e recolhimentos | Nas tentativas de novembro, os POSTs retornaram HTTP 404 com corpo incompatível e nenhum tíquete confirmado. A causa daqueles 404 permanece indeterminada. Em 11/12, o DEV relatou arquivos com `ni` de 14 dígitos na versão `20261209.1911.36`. A verificação do ajuste de compatibilidade na DLL é offline. [Pesquisa dos 404](../evidencias/AACBS-004/tentativa-0001/PESQUISA-404.md) · [Dossiê de 11/12](../evidencias/NI-PAGAMENTOS-RECOLHIMENTOS-2026-12-11/ENTREGA.md) |
| DARF RAD e PCONT | O fluxo assíncrono tem cobertura offline. A RAD-01 do fluxo anterior continua indeterminada. A verificação real do fluxo atual requer cenário habilitado e confirmação específica do DEV. [Adaptação de 09/12](../evidencias/DARF-ASSINCRONO-2026-12-09/EXECUCAO.md) |

[PDCA e registro das aprovações](../PDCA.md) · [Evidências da AACBS-005](../evidencias/AACBS-005/tentativa-0001/ENTREGA.md)
