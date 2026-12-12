# AACBS no Visual Basic 6

Abra `prjUnimake.DFe_InteropTest.vbp` no VB6. A tela principal oferece uma aba
**AACBS**, com os campos e botões do fluxo abaixo. Os exemplos anteriores
continuam disponíveis na mesma aplicação.

O exemplo usa a instalação **INTEROP/COM de 32 bits da Unimake.DFe**, por
`CreateObject`. O VB6 produz executáveis x86: os ProgIDs e as dependências da DLL
precisam estar registrados para essa arquitetura, mesmo no Windows de 64 bits.
Instale uma versão da DLL que exponha os modelos e serviços AACBS em INTEROP
e aceite NI de oito ou 14 dígitos nos arquivos de pagamentos e recolhimentos.
Um pacote NuGet isolado não registra os componentes COM. O exemplo não instala
nem registra DLLs.

## Serviços e arquivos

| Botão / função pública | Serviço da DLL | Finalidade |
| --- | --- | --- |
| Testar autenticação / `AACBSAutenticar` | `Autenticar` | Verificar a autenticação e apresentar HTTP, código OAuth permitido e indicação de token utilizável. É opcional. |
| Solicitar débitos / `AACBSConsultarDebitos` | `ConsultarDebitos` | Abrir uma solicitação de débitos da CBS e obter seu tíquete. |
| Solicitar créditos / `AACBSConsultarCreditos` | `ConsultarCreditos` | Abrir uma solicitação de créditos da CBS e obter seu tíquete. |
| Solicitar pagamentos / `AACBSConsultarPagamentos` | `ConsultarPagamentos` | Abrir uma consulta de pagamentos da CBS e obter seu tíquete. |
| Solicitar recolhimentos / `AACBSConsultarRecolhimentos` | `ConsultarRecolhimentos` | Abrir uma consulta de recolhimentos da CBS e obter seu tíquete. |
| Gerar DARF adquirente / `AACBSGerarDarfAdquirente` | `GerarDarfAdquirente` | Abrir uma solicitação RAD, com uma ou mais chaves DF-e, e obter seu tíquete. |
| Gerar DARF contribuinte / `AACBSGerarDarfContribuinte` | `GerarDarfContribuinte` | Abrir uma solicitação PCONT para um período de apuração e obter seu tíquete. |
| Consultar situação / `AACBSConsultarSituacao` | `ConsultarSituacaoSolicitacao` | Consultar uma vez o estado de processamento do tíquete existente. |
| Consultar link / `AACBSConsultarLink` | `ConsultarLinkDownload` | Obter a URL assinada do resultado e, quando informada, sua expiração. |
| Baixar arquivo / `AACBSBaixarArquivo` | `BaixarArquivoRetorno` | Baixar o arquivo pela URL assinada e receber seu conteúdo convertido pela DLL em XML. |

Os dez módulos estão em `Module\AACBS*.bas`.
As classes em `Classes` são:

- `CAACBSContexto`: credenciais e contexto do pedido em memória.
- `CAACBSResultado`: XML fiscal e campos de resultado, sem token ou XML de autenticação.
- `CAACBSDiagnostico`: fase e números seguros da falha atual.
- `CAACBSExemplo`: configuração, validação e criação/execução dos objetos COM.

`Controls\ctlAACBS.ctl` contém os campos, botões, apresentação e gravação explícita
do XML. Trata-se de um UserControl privado do projeto, sem um novo OCX para distribuir.

Cada função instancia o modelo `Unimake.Business.DFe.Xml.AACBS.<modelo>` e o
serviço `Unimake.Business.DFe.Servicos.AACBS.<serviço>`, preenche as propriedades
e chama `Executar modelo, configuracao`. A DLL transforma XML/JSON, valida,
autentica e transporta. Não há implementação própria de HTTP, Basic ou Bearer.

A aba oferece nove operações de negócio e um diagnóstico opcional de autenticação.

Os DARFs usam o contrato assíncrono atual: a abertura retorna um recibo, e o
resultado é obtido em outra etapa pelo download. O exemplo substitui a antiga
geração direta; não monta o antigo array de solicitações nem espera uma guia
no retorno do POST.

## Como executar o fluxo

Selecione explicitamente **Produção (1)** ou **Produção Restrita (Piloto) (2)**
antes de abrir ou retomar uma solicitação. Produção substitui o antigo rótulo
Produção Beta e continua com o valor 1; a seleção inicial permanece Produção.
O valor 2 usa as rotas prr-apuracao-cbs/v2 publicadas para o piloto.
A API enumera o valor 2 como Homologacao, mas neste exemplo AACBS ele significa
Produção Restrita (Piloto), sem presumir regras de homologação da NF-e.

O ambiente acompanha abertura, situação, link e download. Trocar o ambiente
limpa tíquete, URL, expiração e último retorno. Para retomar manualmente,
selecione primeiro o ambiente original e só depois informe base, família,
tíquete e URL assinada. Não reutilize tíquetes entre as rotas. O endpoint OAuth
/token é comum aos dois ambientes; a DLL escolhe as rotas fiscais, sem fallback.

O uso das rotas do piloto requer uma nova DLL com esse suporte publicada e,
nos exemplos COM, a instalação INTEROP correspondente. O pacote já referenciado
pelo C# (20261211.1140.10) não comprova suporte às rotas PRR; sua referência
foi preservada. As mudanças e os testes deste ajuste são offline, sem chamadas
à Receita, atualização de pacote, publicação ou comprovação de habilitação.

O contexto VB6 mantém TipoAmbiente junto de TipoDFe = 24 na configuração.

1. Informe Client ID e Client Secret habilitados para as operações pretendidas.
   O segredo fica mascarado. Os valores são entregues à DLL sem aparar,
   codificar ou transformar as credenciais.
2. Informe o CNPJ base da matriz com **exatamente oito dígitos**, como texto.
   Preserve zeros iniciais. O exemplo rejeita CNPJ de 14 dígitos, sem truncá-lo.
3. Escolha **Solicitar débitos**, **Solicitar créditos**, **Solicitar pagamentos**,
   **Solicitar recolhimentos**, **Solicitar DARF RAD** ou **Solicitar DARF PCONT**.
   Para DARF, preencha os parâmetros descritos abaixo e confirme a abertura. Ao
   iniciar um pedido, a aba limpa tíquete, URL, expiração e XML anteriores.
   Cancelar a confirmação do DARF preserva o contexto.
4. Confira o recibo: HTTP 201, ausência de erro e `tiqueteSolicitacao` preenchido
   confirmam a abertura. `tEASegundos` é uma estimativa em segundos; `-1` significa
   estimativa indisponível. A estimativa permanece no XML retornado. O recibo não
   contém o resultado final e não comprova que um DARF foi gerado. Guarde a base,
   a família, o tíquete, o ambiente e o contexto de acesso da solicitação.
5. Consulte a situação do mesmo tíquete. `PENDENTE` ou `EM_PROCESSAMENTO` requer
   aguardar antes de outra consulta. Quando a situação for `CONCLUIDA`, consulte
   o link. Estados de erro ou expiração devem ser tratados pelo XML retornado.
6. Baixe o arquivo com a mesma base, família e tíquete, usando o serviço
   `BaixarArquivoRetorno` já existente. Confira os campos de erro e o conteúdo
   antes de usar os dados. A gravação do XML fiscal depende de uma ação explícita
   na tela. O envelope e seus ramos estão descritos abaixo.

Cada clique executa apenas a operação escolhida. As chamadas são síncronas e os
controles de operação ficam bloqueados durante o processamento. Não há polling,
espera automática, retentativa nem encadeamento das etapas.

A [documentação registrada no plano](../../../docsplan/aacbs/contratos/ACESSO-E-FLUXO.md)
limita as aberturas das quatro consultas a **quatro por API, por
dia e por credencial**. Débitos e créditos têm seus próprios limites. Essa cota
não deve ser extrapolada para a geração de DARF, que exige cenário e orçamento
específicos para cada teste real. Este exemplo não mantém um contador
distribuído: coordene o consumo de
todos os aplicativos que usam a mesma credencial. HTTP 429 exige interromper e
respeitar o limite; repetir para tentar obter sucesso pode consumir a cota.

As consultas de débitos e créditos são incrementais. Abrir outra solicitação
pode mudar o recorte dos dados. Uma lista `apuracao` vazia pode ser válida e não comprova ausência de todo
o histórico fiscal. Guarde o tíquete para acompanhar a solicitação existente.

## Parâmetros de DARF total e parcial

`CAACBSContexto` acrescenta `ChavesDFE` e `ValoresParciais`, duas `Collection`
VB6 inicializadas com o contexto, além de `OpcaoPagamento`, `Pa` e
`ValorParcial`, todos `String`. Os itens das coleções também devem ser `String`.
Não entregue valores numéricos para convertê-los depois em texto.

| Operação | Preenchimento |
| --- | --- |
| RAD — adquirente | De 1 a 99 chaves DF-e textuais de 44 caracteres, sem duplicadas e na ordem desejada. Na tela, uma chave por linha. A DLL valida o contrato das chaves; o exemplo não as transforma em números. |
| RAD parcial | `OpcaoPagamento = "PAGAMENTO_PARCIAL"` e um texto em `ValoresParciais` para cada item de `ChavesDFE`, na mesma ordem. Na tela, um valor por linha, alinhado à chave correspondente. |
| PCONT — contribuinte | `Pa` no formato `MM/AAAA`, como `11/2026`, com mês de `01` a `12`. |
| PCONT parcial | `OpcaoPagamento = "PAGAMENTO_PARCIAL"` e `ValorParcial` textual. |
| Total, nas duas famílias | `OpcaoPagamento = "PAGAMENTO_TOTAL"`, sem valores parciais no pedido. Os campos parciais ficam desabilitados na tela e seu conteúdo anterior é ignorado. |

O RAD usa `Modelo.AddChaveDFE` e, somente no parcial,
`Modelo.AddValorDarfParcial`. O PCONT atribui o parcial a
`Modelo.ValorDarfParcialField`. Esses membros COM recebem texto: use ponto
como separador decimal, sem agrupamento, por exemplo `"10.25"` ou `"0.00"`.
Não use `Double`, `Currency`, `Val`, `CDbl` ou formatação regional para montar
os valores. Assim, o limite `"9999999999999999.99"` permanece exato e não sofre
arredondamento antes de chegar ao `decimal` da DLL.

O exemplo admite até 16 dígitos inteiros significativos e no máximo duas casas
fracionárias textuais, sem sinal ou expoente. `1.00` é válido; `1.000` é rejeitado
antes do COM, mesmo quando o valor numérico seria equivalente. Zero explícito é
válido e distinto de valor ausente. No total, a DLL omite `valorDarfParcial` do
JSON. A Receita avalia a elegibilidade fiscal; o mínimo agregado do RAD pode
produzir `DADOS_PAGAMENTO_RAD_INVALIDOS` na consulta de situação.

Os dois modelos usam `Versao = "1.00"`, CNPJ base de oito dígitos e
`UrlRetorno` vazio. A retomada usa as chamadas explícitas de situação e link;
o exemplo não hospeda webhook. A confirmação visual não substitui autorização
fiscal. Os testes deste exemplo são offline; uma abertura real de DARF exige
autorização específica para o cenário e seu efeito esperado. Uma resposta
perdida ou ambígua deve ser reconciliada, sem reenvio automático.

## Autenticação e diagnóstico

As consultas autenticam automaticamente na DLL e reutilizam seu cache quando
possível. **Testar autenticação** é um diagnóstico opcional, não um passo
obrigatório antes de cada chamada. Se houver token em cache, o HTTP pode ser zero,
significando que não houve resposta HTTP nova nessa execução.

O resultado da autenticação contém somente HTTP, indicação de token utilizável e
um dos códigos OAuth permitidos: `invalid_request`, `invalid_client`,
`invalid_grant`, `unauthorized_client`, `unsupported_grant_type` ou `invalid_scope`.
Um código desconhecido não é exibido. Token, XML de autenticação,
`error_description` e `error_uri` não são apresentados nem salvos.

Uma falha técnica não confirma credencial inválida. Nas falhas COM, a tela
apresenta fase, número VB6 e HTTP conhecido da mesma operação. O código VB6 pode
ser negativo, pois também pode representar um HRESULT. Os textos brutos de
`Err.Description`, da exceção .NET e do corpo remoto não são exibidos.
O HTTP fiscal não é preenchido com o HTTP de uma autenticação auxiliar.

O tipo .NET `AACBSAutenticacaoException` não é uma interface de exceção COM. O
exemplo não promete acessar suas propriedades pelo objeto `Err` do VB6. O
diagnóstico de autenticação explícita usa o `Result` tipado da DLL e sanitiza o
código OAuth.

Se uma abertura falhar de forma ambígua, reconcilie a tentativa antes de enviar
outro pedido. Um tíquete de uma solicitação anterior não identifica a chamada que
falhou. A fase local ajuda no diagnóstico e não comprova se houve processamento
remoto.

O fluxo OAuth não usa certificado digital de cliente. A configuração fixa
`HasProxy = False`, para conexão direta. Quando necessário, adapte as propriedades
de proxy de `Configuracao` da DLL à infraestrutura da aplicação.

## Dados, retomada e URL assinada

Credenciais, contexto e último resultado permanecem somente na memória do
exemplo. Não há arquivo de configuração com as chaves. Ao fechar a aplicação,
esses campos não são restaurados. A sua aplicação deve guardar o contexto em
armazenamento privado para retomar sem abrir outra solicitação.

O link depende da base, família e tíquete originais. Ao retomar diretamente um
download, preencha primeiro esse contexto e depois cole a **URL assinada
completa**, incluindo a query. Strings VB6 são BSTR/Unicode; o código não limita
o endereço a 255 caracteres, não apara espaços nem recodifica a assinatura.

`urlAssinadaExpiraEm` é opcional no pedido de download. Se veio no retorno de
`ConsultarLinkDownload`, recomenda-se copiá-la integralmente para o pedido de
baixa, com as frações de segundo e o fuso. Não invente uma data. A DLL usa esse
instante para rejeitar localmente um link expirado. A disponibilidade e a obtenção
de outro link para o mesmo tíquete dependem da Receita; não abra uma solicitação
fiscal apenas para tentar renovar um endereço.

O download recebe somente a URL assinada no transporte. A configuração dessa
etapa não contém Client ID, Client Secret ou certificado; é possível baixar sem
preencher as credenciais. A URL e os XMLs fiscais são sensíveis. Salve os arquivos
em local privado e não os inclua em logs públicos ou no Git. O XML é gravado em
UTF-8, sem usar a página de código ANSI para converter seu conteúdo.

## Reutilizar as funções

O código abaixo ilustra a API das funções; seus valores devem vir dos campos ou
do armazenamento privado da aplicação, nunca de literais com credenciais reais:

```vb
Dim contexto As CAACBSContexto
Dim resultado As CAACBSResultado
Set contexto = New CAACBSContexto
contexto.TipoAmbiente = ambienteSelecionado ' 1=Producao; 2=Producao Restrita (Piloto).
contexto.ClientID = clientIDInformado
contexto.ClientSecret = clientSecretInformado
contexto.Cnpj = cnpjBaseInformado
Set resultado = AACBSConsultarPagamentos(contexto)
contexto.TipoConsulta = 3
contexto.Tiquete = resultado.Tiquete
' Guardar o recibo XML com a base, a familia e o tiquete do pedido.
```

Para recolhimentos, chame `AACBSConsultarRecolhimentos(contexto)` e guarde a
família `4` com o tíquete retornado. Prossiga por situação, link e download em
chamadas distintas.

Para abrir um RAD parcial, preencha coleções de textos na mesma ordem. A função
nunca pede confirmação interativa: no seu programa, autorize e confira os
parâmetros antes de chamá-la, como faz a tela deste exemplo.

```vb
contexto.OpcaoPagamento = "PAGAMENTO_PARCIAL"
contexto.ChavesDFE.Add chaveDFEInformada
contexto.ValoresParciais.Add valorParcialInformadoComoTexto
Set resultado = AACBSGerarDarfAdquirente(contexto)
' Guardar recibo, base, familia 5, tiquete, ambiente e contexto de acesso.
```

No PCONT parcial, use outro contexto para o novo pedido, informe `Pa` e
`ValorParcial` e chame `AACBSGerarDarfContribuinte(contexto)`. Para pagamento total,
use `OpcaoPagamento = "PAGAMENTO_TOTAL"`, sem adicionar valores parciais. A função
retorna o recibo; prossiga por situação, link e download com a família `6`.

O download exige a família persistida no pedido, inclusive quando o arquivo
estiver vazio. Use os valores COM da tabela.

| Família | `Contexto.TipoConsulta` | Ramo de `Servico.Result` | Raiz dentro de `retBaixarArquivoRetorno` |
| --- | --- | --- | --- |
| Débitos | `1` | `ArquivoDebitos` | `retArquivoDebitos` |
| Créditos | `2` | `ArquivoCreditos` | `retArquivoCreditos` |
| Pagamentos | `3` | `ArquivoPagamentos` | `retArquivoPagamentos` |
| Recolhimentos | `4` | `ArquivoRecolhimentos` | `retArquivoRecolhimentos` |
| DARF adquirente (RAD) | `5` | `ArquivoDarfAdquirente` | `retArquivoDarfAdquirente` |
| DARF contribuinte (PCONT) | `6` | `ArquivoDarfContribuinte` | `retArquivoDarfContribuinte` |

Não troque a família de um tíquete para interpretar o resultado. Situação e link
recebem o tíquete; a família e a base do contexto são necessárias no download.
`UrlAssinadaExpiraEm` é texto para preservar a precisão e o fuso do retorno.
O `ni` no XML de pagamentos e recolhimentos vem integralmente da DLL e pode ter
oito ou 14 dígitos, incluindo zeros iniciais. Preserve o texto ao consumir o
XML. O `Cnpj` do pedido e do contexto de download continua sendo a base de
oito dígitos.
As funções aceitam uma fábrica opcional de objetos apenas para os testes offline;
na integração normal, omita esse parâmetro para usar os objetos COM registrados.

## Interpretar o arquivo final DARF

HTTP 200 do armazenamento comprova que o download respondeu. Verifique também
`ArquivoDarfAdquirente.CdRetorno` ou `ArquivoDarfContribuinte.CdRetorno`:
`DARF_GERADO` é o código de sucesso. `DFE_NAO_ENCONTRADO`,
`VALOR_PARCIAL_SUPERIOR_DFE`, `CNPJ_NAO_ADQUIRENTE` e
`DADOS_DE_ENTRADA_INVALIDOS` preservam o erro de negócio com `Mensagem`,
inclusive no PCONT. Não trate o HTTP 201 da abertura como geração concluída.
O exemplo preserva esse conteúdo no XML, sem converter erros de negócio em sucesso.

No sucesso RAD, `Darf` e `InformacoesPagamento` são grupos opcionais; confira
`If Not grupo Is Nothing Then` antes de acessar cada referência COM. No sucesso
PCONT, os dois grupos são obrigatórios. `Darf` fornece `ChavePIX`, `CodigoBarras`
textual e `LinkDarfPDF`. `InformacoesPagamento` contém os valores enviados pela
Receita e uma das datas, `DataVencimento` ou `DataMaximaPagamento`; PCONT inclui
multa e juros. Preserve os valores recebidos sem recompor o total. A presença
desses dados não efetua pagamento nem abre navegador ou PDF.

Na abertura e na situação, `GetDadosInvalidos(indice)` devolve um objeto com
`Campo`, `Valor` textual e `Tipo` (`1 = Texto`, `2 = Numero`), preservando ordem
e grafia do número recebido. No arquivo final, devolve um texto; a lista é
obrigatória em `DADOS_DE_ENTRADA_INVALIDOS` e opcional nos demais erros.
Em ambas as fases, percorra de zero até `GetDadosInvalidosCount() - 1`.
Não trate o texto final como um objeto estruturado. O XML conserva as formas
correspondentes de `dadosInvalidos/item`.

## Compilação e testes offline

Para compilar a aplicação inteira, abra o VBP e use **File > Make**. Além do
VB6 e da instalação COM fiscal x86 para executar as operações, o projeto legado
referencia OLE Automation, Microsoft XML 6.0 e Common Dialog (`COMDLG32.OCX`).
Instale esses componentes pelo procedimento suportado pelo seu ambiente.

Os testes AACBS usam um projeto próprio, `Testes\AACBSOffline.vbp`, que compila os
mesmos módulos, classes e controle do exemplo com uma fábrica simulada. Não
exigem DLL fiscal registrada, certificado ou credenciais reais, não leem as
configurações locais de acesso e não fazem chamadas à Receita. O runner compila
uma cópia dos fontes em `.local\aacbs-exemplos-vb6-tests`, ignorada pelo Git, e
executa o teste nativo com dados sintéticos. Não altera o VBP principal.

Execute de qualquer pasta:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "C:\projetos\github\Unimake.DFe\Exemplos\VB6\Aplicativo de exemplo 1\Testes\Testar-AACBSOffline.ps1"
```

O compilador padrão é
`C:\Program Files (x86)\Microsoft Visual Studio\VB98\VB6.EXE`. Para usar outra
instalação, acrescente `-CaminhoCompilador "C:\caminho\VB6.EXE"`. A opção
`-SomenteCompilar` valida a compilação do projeto offline sem executar os testes.
O script informa os caminhos locais dos logs e do resultado. Os casos de
regressão abrangem o preenchimento dos modelos RAD/PCONT total e parcial,
valores textuais exatos e inválidos, coleções ordenadas, abertura única com
tíquete, as seis famílias de download, URL longa e expiração, falhas e
diagnóstico seguro, além das ações e confirmação da interface simulada. Para
pagamentos e recolhimentos, os botões percorrem abertura, situação, link e
download com fakes e conferem o XML integral com NI de oito e 14 dígitos.
Um teste offline aprovado comprova o comportamento dos exemplos com o transporte simulado; não
comprova habilitação de credenciais nem disponibilidade remota.

### Evidências desta adaptação — 09/12/2026

- Projeto completo `prjUnimake.DFe_InteropTest.vbp`: compilação nativa aprovada
  com VB6 `6.00.8176`, em cópia isolada; a aplicação fiscal não foi executada.
- Runner executado pelo Windows PowerShell 5.1: **1.424 verificações, zero falhas**,
  incluindo entrada interativa, botões RAD/PCONT, confirmação, cancelamento,
  valores parciais e geometria em três tamanhos. O menor painel testado mede
  `10380 × 8700` twips, correspondente ao mínimo do formulário principal.
- Os 20 fontes usados pelo executável de teste foram comparados por SHA-256
  com os arquivos finais do exemplo, sem divergências.
- Logs locais dos testes: `.local/aacbs-exemplos-vb6-tests/e5945e04e394473b92cfd0e9de8ad5d5`.
- Log local da compilação completa:
  `.local/aacbs-exemplos-vb6-tests/adaptacao-2026-12-09/completo-ab905d44f04c4f0ba68e15736e88c8b7/compilacao.log`.

Essas pastas são ignoradas pelo Git. A validação usou somente dados sintéticos
e fábrica simulada, sem criar objetos fiscais COM reais, ler credenciais,
modificar o registro do Windows ou fazer chamadas à Receita.
