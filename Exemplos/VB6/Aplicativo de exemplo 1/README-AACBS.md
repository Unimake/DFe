# AACBS no Visual Basic 6

Abra `prjUnimake.DFe_InteropTest.vbp` no VB6. A tela principal oferece uma aba
**AACBS**, com os campos e botões do fluxo abaixo. Os exemplos anteriores
continuam disponíveis na mesma aplicação.

O exemplo usa a instalação **INTEROP/COM de 32 bits da Unimake.DFe**, por
`CreateObject`. O VB6 produz executáveis x86: os ProgIDs e as dependências da DLL
precisam estar registrados para essa arquitetura, mesmo no Windows de 64 bits.
Instale uma versão da DLL que contenha AACBS. Um pacote NuGet isolado não registra
os componentes COM. O exemplo não instala nem registra DLLs.

## Serviços e arquivos

| Botão / função pública | Serviço da DLL | Finalidade |
| --- | --- | --- |
| Testar autenticação / `AACBSAutenticar` | `Autenticar` | Verificar a autenticação e apresentar HTTP, código OAuth permitido e indicação de token utilizável. É opcional. |
| Solicitar débitos / `AACBSConsultarDebitos` | `ConsultarDebitos` | Abrir uma solicitação de débitos da CBS e obter seu tíquete. |
| Solicitar créditos / `AACBSConsultarCreditos` | `ConsultarCreditos` | Abrir uma solicitação de créditos da CBS e obter seu tíquete. |
| Consultar situação / `AACBSConsultarSituacao` | `ConsultarSituacaoSolicitacao` | Consultar uma vez o estado de processamento do tíquete existente. |
| Consultar link / `AACBSConsultarLink` | `ConsultarLinkDownload` | Obter a URL assinada do resultado e, quando informada, sua expiração. |
| Baixar arquivo / `AACBSBaixarArquivo` | `BaixarArquivoRetorno` | Baixar o arquivo pela URL assinada e receber seu conteúdo convertido pela DLL em XML. |

Os seis módulos estão em `Module\AACBS*.bas`. As classes em `Classes` são:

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

Estes exemplos contemplam somente autenticação, débitos, créditos, situação,
link e download. DARF RAD, DARF PCONT, pagamentos e recolhimentos permanecem fora
desta tela e destes módulos.

## Como executar o fluxo

O ambiente está fixado em **Produção Beta**, com `TipoAmbiente = 1` e
`TipoDFe = 24`. Este exemplo não qualifica rotas de Produção Restrita; mudar o
número do ambiente não torna essas rotas disponíveis.

1. Informe Client ID e Client Secret habilitados para as operações pretendidas.
   O segredo fica mascarado. Os valores são entregues à DLL sem aparar,
   codificar ou transformar as credenciais.
2. Informe o CNPJ base da matriz com **exatamente oito dígitos**, como texto.
   Preserve zeros iniciais. O exemplo rejeita CNPJ de 14 dígitos, sem truncá-lo.
3. Clique em **Solicitar débitos** ou **Solicitar créditos**. O retorno da abertura
   contém o tíquete; os lançamentos serão obtidos depois, no download. Guarde
   também a base, a família e o ambiente da solicitação original.
4. Consulte a situação do mesmo tíquete. `PENDENTE` ou `EM_PROCESSAMENTO` requer
   aguardar antes de outra consulta. Quando a situação for `CONCLUIDA`, consulte
   o link. Estados de erro ou expiração devem ser tratados pelo XML retornado.
5. Baixe o arquivo com a mesma base, família e tíquete. O XML é
   `retBaixarArquivoRetorno`, contendo `retArquivoDebitos` ou `retArquivoCreditos`.
   Confira os campos de erro e o conteúdo antes de usar os dados. A gravação do
   XML fiscal depende de uma ação explícita na tela.

Cada clique executa apenas a operação escolhida. As chamadas são síncronas e os
controles de operação ficam bloqueados durante o processamento. Não há polling,
espera automática, retentativa nem encadeamento das etapas.

A [documentação registrada no plano](../../../docsplan/aacbs/contratos/ACESSO-E-FLUXO.md)
limita as aberturas a **quatro por API, por
dia e por credencial**. A abertura de débitos e a de créditos têm seus próprios
limites. Este exemplo não mantém um contador distribuído: coordene o consumo de
todos os aplicativos que usam a mesma credencial. HTTP 429 exige interromper e
respeitar o limite; repetir para tentar obter sucesso pode consumir a cota.

As consultas são incrementais. Abrir outra solicitação pode mudar o recorte dos
dados. Uma lista `apuracao` vazia pode ser válida e não comprova ausência de todo
o histórico fiscal. Guarde o tíquete para acompanhar a solicitação existente.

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
contexto.ClientID = clientIDInformado
contexto.ClientSecret = clientSecretInformado
contexto.Cnpj = cnpjBaseInformado
Set resultado = AACBSConsultarCreditos(contexto)
' Guardar resultado.Xml e resultado.Tiquete com o contexto original.
```

`TipoConsulta = 1` representa débitos; `TipoConsulta = 2` representa créditos.
O download precisa desse campo mesmo quando o arquivo retornado contém uma lista
vazia. `UrlAssinadaExpiraEm` é texto para preservar a precisão e o fuso do retorno.
As funções aceitam uma fábrica opcional de objetos apenas para os testes offline;
na integração normal, omita esse parâmetro para usar os objetos COM registrados.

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
O script informa os caminhos locais dos logs e do resultado. Um teste offline
aprovado comprova o comportamento dos exemplos com o transporte simulado; não
comprova habilitação de credenciais nem disponibilidade remota.
