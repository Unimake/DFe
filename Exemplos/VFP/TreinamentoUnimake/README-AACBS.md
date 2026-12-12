# AACBS no Visual FoxPro

Abra `prjUnimakeDFe_InteropTest.pjx` no Visual FoxPro 9 e execute o projeto a
partir desta pasta, `TreinamentoUnimake`. Este é o projeto que contém os exemplos
mais recentes de CIOT e dos demais documentos. As pastas `APP` e `APP2` mantêm
outros exemplos e não são os pontos de entrada desta implementação.

O formulário principal contém as abas **Demais documentos**, com os 61 botões
anteriores, e **AACBS**, com consultas de débitos, créditos, pagamentos e
recolhimentos, além da geração assíncrona de DARF RAD/PCONT. Os exemplos usam
chamadas COM da DLL, como os demais programas do projeto.

## Instalação necessária

Visual FoxPro 9 é um aplicativo de **32 bits**. Instale e registre a versão
INTEROP/COM da Unimake.DFe para **x86**, com suas dependências, em versão que
contenha as classes AACBS das consultas e de RAD/PCONT e os respectivos
auxiliares COM. Ter somente o pacote NuGet ou o registro COM de 64 bits não
disponibiliza os ProgIDs
ao FoxPro. O exemplo não registra DLLs nem modifica a
instalação de outros aplicativos.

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

Nas funções sem tela, contextos antigos sem a propriedade `TipoAmbiente`
continuam usando Produção (1). Um valor explícito diferente de 1/2 é rejeitado;
o piloto exige sempre a seleção explícita do valor 2.

O uso das rotas do piloto requer uma nova DLL com esse suporte publicada e,
nos exemplos COM, a instalação INTEROP correspondente. O pacote já referenciado
pelo C# (20261211.1140.10) não comprova suporte às rotas PRR; sua referência
foi preservada. As mudanças e os testes deste ajuste são offline, sem chamadas
à Receita, atualização de pacote, publicação ou comprovação de habilitação.

O acesso continua direto, HasProxy = .F. Para proxy, adapte as propriedades da DLL. OAuth usa Client ID e Client Secret habilitados para as operações escolhidas, sem certificado digital.

## Serviços demonstrados

| Programa em `Progs` | Função e finalidade |
| --- | --- |
| `aacbsautenticar.prg` | `AACBSAutenticar`: diagnóstico opcional da autenticação, com HTTP, código OAuth sanitizado e indicação de token utilizável. |
| `aacbsconsultardebitos.prg` | `AACBSConsultarDebitos`: abre uma solicitação de débitos e recebe seu tíquete. |
| `aacbsconsultarcreditos.prg` | `AACBSConsultarCreditos`: abre uma solicitação de créditos e recebe seu tíquete. |
| `aacbsconsultarpagamentos.prg` | `AACBSConsultarPagamentos` (API03) abre uma solicitação de pagamentos e recebe seu tíquete. |
| `aacbsconsultarrecolhimentos.prg` | `AACBSConsultarRecolhimentos` (API04) abre uma solicitação de recolhimentos e recebe seu tíquete. |
| `aacbsgerardarfadquirente.prg` | `AACBSGerarDarfAdquirente`: abre uma solicitação RAD para um lote de chaves DF-e. |
| `aacbsgerardarfcontribuinte.prg` | `AACBSGerarDarfContribuinte`: abre uma solicitação PCONT para um período de apuração. |
| `aacbsconsultarsituacao.prg` | `AACBSConsultarSituacao`: consulta o processamento do tíquete original. |
| `aacbsconsultarlink.prg` | `AACBSConsultarLink`: obtém a URL assinada e sua expiração. |
| `aacbsbaixararquivo.prg` | `AACBSBaixarArquivo`: baixa o arquivo e recebe o XML convertido e validado pela DLL. |

São nove operações de negócio e um diagnóstico opcional de autenticação.
**Salvar XML de retorno** é uma gravação local solicitada pelo usuário.
`aacbscomum.prg` contém contexto, resultado, configuração e funções auxiliares.
`aacbsinterface.prg` contém o painel e seus controles. Cada programa cria os
objetos de XML e serviço e chama `Executar(modelo, configuracao)` uma única vez.
A DLL cuida da validação, autenticação, transformação XML/JSON e transporte.
Não há implementação própria de HTTP, Basic ou Bearer no exemplo.

## Usar a aba AACBS

1. Preencha Client ID e Client Secret. O segredo fica mascarado e as credenciais
   permanecem na memória, sem arquivo de configuração.
   Os campos usam controles `EditBox` nativos, inclusive para o segredo
   mascarado. Assim, a entrada interativa não recebe espaços de preenchimento
   nem sofre o limite de comprimento dos `TextBox` do VFP. Os valores são
   transportados integralmente, sem aplicar `TRIM` às credenciais.
2. Informe o **CNPJ base da matriz com oito dígitos**, preservando zeros iniciais.
   Um CNPJ completo de 14 dígitos é rejeitado, sem truncamento.
3. Clique no botão da consulta desejada entre **Solicitar débitos**,
   **Solicitar créditos**, **Solicitar pagamentos** e **Solicitar recolhimentos**.
   Para DARF, preencha o bloco RAD ou PCONT conforme a próxima seção e confirme
   a abertura. A tela limpa o tíquete, a URL e a expiração anteriores e mantém
   o CNPJ base informado. Quando recebe o recibo, preenche o tíquete e a família
   da nova solicitação.
4. Consulte a situação do mesmo tíquete. Se ainda estiver pendente ou em
   processamento, aguarde antes de consultar novamente. Quando estiver
   `CONCLUIDA`, consulte o link.
5. Baixe o arquivo com a **mesma base, família e tíquete**. Confira os erros no
   XML de retorno, além do HTTP. O ramo dentro de `retBaixarArquivoRetorno`
   depende da família original da solicitação, conforme a tabela abaixo.
6. Use **Salvar XML de retorno** para gravá-lo explicitamente em uma pasta
   privada. O arquivo é gravado em UTF-8 sem BOM.

| Família na tela e no contexto VFP | `TipoConsulta` | Ramo XML do arquivo |
| --- | --- | --- |
| Débitos | `1` | `retArquivoDebitos` |
| Créditos | `2` | `retArquivoCreditos` |
| Pagamentos | `3` | `retArquivoPagamentos` |
| Recolhimentos | `4` | `retArquivoRecolhimentos` |
| DARF adquirente / RAD | `5` | `retArquivoDarfAdquirente` |
| DARF contribuinte / PCONT | `6` | `retArquivoDarfContribuinte` |

As etapas de situação e link usam o tíquete original. A família acompanha o
contexto para selecionar o ramo correto no download.

Cada clique executa apenas a etapa escolhida. As chamadas são síncronas e os
controles ficam bloqueados durante a execução. Não há polling, retentativas ou
abertura automática de outra solicitação. Abrir novamente pode consumir limites
e avançar o fluxo incremental: guarde o tíquete antes de fazer isso.

## Interpretar os arquivos de pagamentos e recolhimentos

O campo `cnpj` do pedido é sempre o CNPJ base com oito dígitos em texto.
O campo `ni` no arquivo de pagamentos ou recolhimentos pode vir com oito ou
quatorze dígitos. A DLL preserva a identificação completa e verifica se a
raiz corresponde à base do pedido. A tela mantém o XML retornado pela DLL
com os zeros iniciais, as composições e os valores zero explícitos. Para
retomar o download, use a base original do pedido no campo CNPJ.

A lista `apuracao` agrupa os registros pela data de arrecadação. Em pagamentos,
os itens podem ser RAD ou PCONT. Em recolhimentos, a identificação do fornecedor
vem em cada item de `composicao`. Confira o XML recebido antes de percorrer os
respectivos grupos tipados. [Contratos das consultas](../../../docsplan/aacbs/contratos/CONSULTAS.md)

## Abrir um DARF RAD ou PCONT

Os blocos RAD e PCONT ficam lado a lado na aba AACBS. Cada um tem sua própria
opção **Total** ou **Parcial**. A geração exige confirmação antes de criar o
serviço ou limpar o contexto anterior; a resposta padrão é **Não**. Cancelar
preserva o último XML, tíquete, família, URL e expiração. Ao confirmar, a tela
limpa o tíquete e o link anteriores antes da tentativa, para que eles não sejam
confundidos com o resultado da nova abertura. Confirmar a geração autoriza um
único POST; não inicia situação, link ou download automaticamente.

| Preenchimento | RAD — adquirente | PCONT — contribuinte |
| --- | --- | --- |
| Identificação | De 1 a 99 chaves DF-e, uma por linha, cada uma com 44 caracteres, sem duplicadas e na ordem desejada. | Período de apuração no formato `MM/AAAA`, com mês de `01` a `12`. |
| Total | Selecione **Total**. A lista de valores parciais fica fora do pedido. | Selecione **Total**. O valor parcial fica fora do pedido. |
| Parcial | Selecione **Parcial** e informe um valor por linha, na mesma ordem e quantidade das chaves. | Selecione **Parcial** e informe o valor no campo de valor parcial. |

Chaves e valores são textos. Preserve os zeros iniciais das chaves. Informe os
valores com dígitos ASCII, ponto decimal quando necessário, até duas casas e
até 16 dígitos inteiros significativos, sem separadores de milhar. Zero explícito,
como `0.00`, é um valor informado; campo vazio não o substitui. No pagamento
total, qualquer valor parcial residual é ignorado. O exemplo mantém o texto,
sem conversão com `VAL` nem uso de `Currency` ou `Double` para transportar esses
valores. A DLL aplica o contrato decimal sem arredondamento; a Receita decide
a elegibilidade fiscal. No RAD, a situação pode informar
`DADOS_PAGAMENTO_RAD_INVALIDOS`, inclusive quando o principal agregado não
atingir o mínimo fiscal de R$ 10,00.

HTTP **201** com `tiqueteSolicitacao` e `tEASegundos` confirma a abertura. A
estimativa está no XML do recibo; `-1` significa estimativa indisponível. Esse
recibo não contém o DARF final. Guarde o tíquete com família, CNPJ base,
ambiente e contexto de acesso para retomar as etapas seguintes. O campo de
URL de retorno para webhook é mantido vazio pelas funções deste exemplo; a tela não
configura um webhook.

Uma falha ou perda de resposta após a tentativa pode deixar o resultado
indeterminado. Preserve os registros para conciliação antes de repetir o POST;
não conclua que o DARF deixou de ser solicitado apenas porque o VFP apresentou
uma exceção. O exemplo não faz retentativas nem usa um tíquete anterior como
resultado da tentativa atual.

## Autenticação e diagnóstico local

**Testar autenticação é opcional.** Os serviços obtêm e reutilizam o token na
DLL. O botão exibe somente HTTP, código OAuth permitido e indicação de token
utilizável. Quando há cache, HTTP zero significa que não houve nova chamada.
Token, XML de autenticação, descrição OAuth e URI de erro não são exibidos nem
salvos. Uma falha técnica usa mensagem fixa; não se deve imprimir `Message`,
`Details` ou `ThrowHelper` em logs, pois podem conter dados sensíveis. A exceção
.NET `AACBSAutenticacaoException` não é uma interface COM; este exemplo não
promete acessar suas propriedades pelo objeto de erro do VFP.

Quando uma exceção interrompe a chamada, a tela mostra somente a etapa local
permitida, o número do erro VFP e o HTTP conhecido daquela mesma operação.
Exemplos de etapa são `CRIAR_SERVICO`, `EXECUTAR_SERVICO`,
`LER_XML_RETORNO`, `LER_RESULTADO_TIPADO` e `APRESENTAR_RESULTADO`.
`EXECUTAR_SERVICO` abrange preparo, validação, autenticação e transporte: essa
etapa, isoladamente, não confirma que o POST foi enviado ou processado.

HTTP zero não é apresentado como resposta recebida. Nas chamadas fiscais, o
HTTP da autenticação auxiliar não é atribuído à operação fiscal. O diagnóstico
é reiniciado em cada chamada e não mantém objetos de serviço, XML, credenciais
ou URLs; falhas ao obter os metadados não substituem a exceção original.
Esse diagnóstico é opcional nas funções sem tela: atribua ao contexto um
`NEWOBJECT("AACBSDiagnostico", "aacbscomum.prg")` em `Diagnostico` para receber
`Etapa`, `HttpStatusCode` e `CodigoVFP`. Contextos anteriores sem essa propriedade
continuam aceitos.

Se uma abertura de consulta ou DARF falhar, preserve os registros e reconcilie
a tentativa antes de repetir o POST. A falha pode ocorrer após o processamento
remoto. Ao retomar uma solicitação identificada, informe a família do tíquete.
O exemplo não consulta `ThrowHelper` para diagnosticar a falha e não exibe
`Message`, `Details`, corpo remoto ou cabeçalhos.

## Retomar e preservar a URL assinada

Guarde de forma privada o XML fiscal e o contexto original da solicitação. O
exemplo mantém somente o último XML em memória. Depois de fechar o programa,
preencha novamente base, família e tíquete para continuar sem nova abertura.

O download pode ser feito sem preencher credenciais OAuth, pois usa a URL
assinada. Preencha primeiro o contexto e depois cole o endereço completo,
incluindo a query. A URL usa um **EditBox sem limite e sem campo Character
vinculado**, preservando endereços acima de 255 caracteres. Não apare, quebre,
recodifique ou monte novamente esse endereço. Alterar base, família ou tíquete
limpa o link e a expiração anteriores.

`urlAssinadaExpiraEm` é opcional no pedido de download. Se veio no retorno do
link, copie o texto completo, com frações de segundo e fuso. Não invente uma
data. Para renovar um link vencido, consulte outro link para o mesmo tíquete,
sem abrir uma nova solicitação fiscal apenas para isso.

O XML do link contém um endereço sensível e os arquivos contêm dados fiscais.
Não os inclua em logs públicos ou no Git. Uma lista `apuracao` vazia pode ser
um retorno válido de consulta incremental; não comprova a ausência de todo o
histórico fiscal do contribuinte.

## Interpretar o arquivo final de DARF

O download HTTP **200** confirma a resposta do armazenamento. Confira também
`cdRetorno` no ramo de RAD ou PCONT: um arquivo válido pode trazer erro de
negócio, como `DFE_NAO_ENCONTRADO`, `VALOR_PARCIAL_SUPERIOR_DFE`,
`CNPJ_NAO_ADQUIRENTE` ou `DADOS_DE_ENTRADA_INVALIDOS`. A DLL preserva o código
e a mensagem da família selecionada, inclusive códigos com referência a DF-e
no PCONT. O tíquete do arquivo deve ser idêntico ao do pedido de download.

Para `DARF_GERADO`, leia os grupos com cuidado:

- No RAD, `darf` e `informacoesPagamento` são opcionais, independentemente.
  Confira a presença de cada grupo antes de acessar seus membros ou tratar o
  resultado como uma guia completa. O resultado é do lote, sem individualizar
  o desfecho de cada chave.
- No PCONT, ambos os grupos são obrigatórios no sucesso. As informações de
  pagamento incluem principal, multa, juros e total, inclusive zeros explícitos.
- A data vem como `dataMaximaPagamento` ou `dataVencimento`, exatamente uma
  delas, no formato civil `yyyy-MM-dd`. Preserve a variante recebida.
- PIX, código de barras e link do PDF são textos do retorno. Preserve o link
  inteiro e leia valores monetários pelas propriedades `...Field` textuais,
  sem recalcular o total recebido.

`dadosInvalidos` muda de formato conforme a fase. Na abertura e na situação,
os itens são objetos com `Campo`, `Valor` e `Tipo` (`Texto = 1`, `Numero = 2`),
projetados em XML como `dadosInvalidos/item` com `campo`, `valor` e atributo
`tipo`. O valor numérico permanece texto para preservar sua grafia original.
No arquivo final de DARF, os itens são textos; a lista é obrigatória em
`DADOS_DE_ENTRADA_INVALIDOS` e pode aparecer nos demais erros. Ao usar COM,
consulte `GetDadosInvalidosCount()` antes de chamar `GetDadosInvalidos(indice)`,
cujos índices começam em zero. Interprete o tipo do item conforme a fase.

O fluxo termina na leitura do arquivo final convertido e validado pela DLL.
O exemplo não efetua pagamento, não acessa o link do PDF e não gera ou imprime
uma guia a partir dos dados retornados. O contrato completo está em
[DARF assíncrono](../../../docsplan/aacbs/contratos/DARF.md).

## Usar as funções sem a tela

Execute a partir de `TreinamentoUnimake`, com a pasta `Progs` no caminho do VFP:

```foxpro
SET PATH TO Progs ADDITIVE
loContexto = NEWOBJECT("AACBSContexto", "aacbscomum.prg")
loContexto.TipoAmbiente = lnAmbienteSelecionado && 1=Producao; 2=Producao Restrita (Piloto).
* Preencher com os dados da sua aplicacao; nao gravar credenciais no fonte.
loContexto.ClientID = lcClientID
loContexto.ClientSecret = lcClientSecret
loContexto.Cnpj = lcCnpjBase
loRetorno = AACBSConsultarCreditos(loContexto)
* Conferir loRetorno.HttpStatusCode e os erros de negocio em loRetorno.Xml.
* Guardar loRetorno.Tiquete antes de passar a consulta de situacao.
```

Para pagamentos e recolhimentos, chame `AACBSConsultarPagamentos(loContexto)`
ou `AACBSConsultarRecolhimentos(loContexto)`, respectivamente. Guarde
`loRetorno.Tiquete` com a base original e `TipoConsulta = 3` ou `4`. Para
continuar, informe `Tiquete` no contexto e chame `AACBSConsultarSituacao`.
Quando `Situacao = 3` (`CONCLUIDA`), chame `AACBSConsultarLink` e copie
`UrlAssinada` e `UrlAssinadaExpiraEm` do resultado para o contexto antes de
chamar `AACBSBaixarArquivo`.

Para RAD parcial, as listas do contexto são `Collection` nativas do VFP, com
índices de **1 a `Count`**. Preencha uma chave e um valor textual em cada posição:

```foxpro
loContexto = NEWOBJECT("AACBSContexto", "aacbscomum.prg")
loContexto.TipoAmbiente = lnAmbienteSelecionado && 1=Producao; 2=Producao Restrita (Piloto).
loContexto.ClientID = lcClientID
loContexto.ClientSecret = lcClientSecret
loContexto.Cnpj = lcCnpjBase
loContexto.OpcaoPagamento = "PAGAMENTO_PARCIAL"
loContexto.ChavesDFE.Add(lcChaveDFE1)
loContexto.ValoresParciais.Add("10.00")
* Confirmar o efeito fiscal na aplicacao antes desta abertura.
loRetorno = AACBSGerarDarfAdquirente(loContexto)
* Persistir o tiquete com a familia 5 e o contexto original.
```

Para PCONT parcial, use `Pa` e `ValorParcial` textuais:

```foxpro
loContexto = NEWOBJECT("AACBSContexto", "aacbscomum.prg")
loContexto.TipoAmbiente = lnAmbienteSelecionado && 1=Producao; 2=Producao Restrita (Piloto).
loContexto.ClientID = lcClientID
loContexto.ClientSecret = lcClientSecret
loContexto.Cnpj = lcCnpjBase
loContexto.Pa = "12/2026"
loContexto.OpcaoPagamento = "PAGAMENTO_PARCIAL"
loContexto.ValorParcial = "10.00"
* Confirmar o efeito fiscal na aplicacao antes desta abertura.
loRetorno = AACBSGerarDarfContribuinte(loContexto)
* Persistir o tiquete com a familia 6 e o contexto original.
```

Para total, atribua `"PAGAMENTO_TOTAL"` a `OpcaoPagamento`. Os valores parciais
não são enviados. As duas funções mantêm `UrlRetorno` vazio e abrem a
solicitação sem webhook. As funções sem tela não
exibem confirmação: a aplicação chamadora controla a autorização de cada
abertura e a persistência do recibo antes de continuar.

As listas VFP não são as coleções do objeto COM. A função RAD percorre as
`Collection` do contexto e chama `AddChaveDFE(string)` e, no parcial,
`AddValorDarfParcial(string)` do modelo da DLL. PCONT atribui o texto a
`ValorDarfParcialField`. Os auxiliares COM de leitura, como `GetChaveDFE(indice)`
e `GetValorDarfParcial(indice)`, usam índice inicial **zero**. Preserve essa
diferença ao adaptar os exemplos.

As funções aceitam uma fábrica opcional no segundo parâmetro, somente para
testes. Na utilização normal, omita esse argumento: os objetos são criados por
`CREATEOBJECT` com os ProgIDs da DLL. O resultado tem `HttpStatusCode`, `Xml`,
`Tiquete`, `Situacao`, `UrlAssinada`, `UrlAssinadaExpiraEm`, `CodigoOAuth` e
`TokenDisponivel`, conforme a operação executada. Para a autenticação, `Xml`
fica vazio; `CodigoOAuth` aceita somente os seis códigos OAuth padronizados.
As aberturas RAD/PCONT retornam o recibo em `Xml` e o tíquete em `Tiquete`;
`tEASegundos` permanece no XML. Para continuar sem nova abertura, atribua ao
contexto `Tiquete` e `TipoConsulta = 5` ou `6`, consulte situação e link
explicitamente e então chame `AACBSBaixarArquivo` com a URL integral.

Ao percorrer os objetos tipados da DLL, confira primeiro os erros e a família
retornada. Verifique a referência com `VARTYPE(objeto) == "O"` antes de chamar
`GetApuracaoCount()` e `GetApuracao(indice)`, cujos índices começam em zero.
Não desreferencie grupos ausentes. Strings do VFP usam a página de código local;
o salvamento converte o texto para UTF-8 com `STRCONV(texto, 9)`.

## Validação offline

O runner em `Testes` usa o Visual FoxPro instalado e objetos simulados. Copia os
fontes para `.local/aacbs-exemplos-vfp-tests`, compila e executa os testes lá.
Os artefatos ficam ignorados pelo Git; nenhum FXP ou EXE gerado é acrescentado
ao projeto versionado. Não exige credenciais, certificado ou COM fiscal
registrado, não registra DLLs e não faz chamadas à Receita.

Execute no PowerShell a partir desta pasta:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Testes\Testar-AACBSOffline.ps1
```

O runner usa cenários sintéticos para os serviços, uma execução por etapa,
autenticação e cache, whitelist OAuth com comparação exata, URL acima de 255 caracteres,
expiração integral/opcional, CNPJ base, retorno vazio, gravação UTF-8 e mensagens
sanitizadas. Também abre o formulário SCX real, ativa a aba AACBS e confere os
limites do painel e a preservação dos 61 botões anteriores, sem acioná-los.
O ciclo de pagamentos e recolhimentos usa os quatro botões em sequência e
confere uma execução por clique. Os retornos simulados cobrem `ni` de oito e
quatorze dígitos com zeros iniciais, zeros monetários explícitos, XML integral
na exibição e na gravação e rejeições que limpam o tíquete anterior.
As regressões de entrada interativa inserem texto com `SelText` e trocam o foco
antes de verificar os valores recebidos pela configuração e pelos modelos.
Cobrem credenciais curtas e acima de 1.024 caracteres, símbolos e espaços
intencionais, além de CNPJ, tíquete, URL e expiração. Atribuir apenas `.Value`
por código não reproduz o preenchimento/truncamento dos antigos `TextBox`.
O diagnóstico também é exercitado com falhas antes da execução, HTTP conhecido
seguido de exceção, erro na leitura de XML/resultado e autenticação auxiliar sem
HTTP fiscal. As verificações confirmam que o código original é preservado, que
um HTTP anterior não migra para outra chamada e que os metadados não causam
requisições extras nem expõem texto remoto.

Depois de atualizar estes fontes, encerre a instância do VFP que executa este
exemplo. Abra novamente e reconstrua o projeto com a opção de recompilar todos
os arquivos antes de abrir a aba novamente.
Isso evita reutilizar classes ou programas compilados da versão anterior.

Resultados de execuções anteriores e contagens do runner não comprovam esta
versão após alterações. Registre o resultado efetivamente produzido pelo runner
atual. A compilação do projeto completo pode depender de bibliotecas externas
do ambiente VFP; preserve as referências existentes no PJX e mantenha os
artefatos de validação na cópia isolada.

A validação offline cobre as consultas e o fluxo assíncrono de RAD/PCONT. O fluxo
demonstrado termina com o XML retornado pela DLL.
