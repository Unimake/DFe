# AACBS no exemplo C#

Abra Exemplos/CSharp/TreinamentoDLL.sln no Visual Studio com o workload de desenvolvimento desktop .NET e o targeting pack do .NET Framework 4.8. Compile e selecione a aba **AACBS** na tela principal. O projeto consome Unimake.DFe pelo NuGet, sem referência ao checkout da DLL. Preserve os HintPaths de Unimake.Business.DFe.dll e GeradorCIOTShared.dll do mesmo pacote; não versione a pasta packages.

Os exemplos reutilizáveis estão em AACBS/ExemploAACBS.cs, sem dependência de WinForms. Os eventos ficam em FormTestes.AACBS.cs e o layout em FormTestes.Designer.cs. Os DARFs usam o contrato assíncrono: o POST retorna um recibo e o resultado é obtido pelo download posterior.

## Configuração e operações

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

Digite Client ID e Client Secret habilitados para as operações escolhidas. As credenciais ficam apenas na memória do processo; não são gravadas em configuração. A autenticação usa OAuth, sem certificado digital. O acesso é direto (HasProxy = false); aplicações com proxy devem configurar as propriedades da DLL conforme sua infraestrutura.

| Botão | Serviço da DLL | Resultado da chamada |
| --- | --- | --- |
| Autenticar | Autenticar | Diagnóstico opcional: HTTP OAuth, código sanitizado e indicação de token utilizável. O token não é exibido nem salvo. |
| 1. Solicitar débitos | ConsultarDebitos | Recibo com tíquete e estimativa; os débitos vêm no arquivo final. |
| 1. Solicitar créditos | ConsultarCreditos | Recibo com tíquete e estimativa; os créditos vêm no arquivo final. |
| 1. Solicitar pagamentos | ConsultarPagamentos | Recibo da consulta de pagamentos registrados; os dados vêm no arquivo final. Não efetua pagamento. |
| 1. Solicitar recolhimentos | ConsultarRecolhimentos | Recibo da consulta de recolhimentos; os dados vêm no arquivo final. |
| 1. Solicitar DARF RAD | GerarDarfAdquirente | Recibo de abertura do DARF como adquirente, com tíquete e estimativa. |
| 1. Solicitar DARF PCONT | GerarDarfContribuinte | Recibo de abertura do DARF do contribuinte por período de apuração. |
| 2. Consultar situação | ConsultarSituacaoSolicitacao | Andamento do mesmo tíquete, inclusive erros de processamento. |
| 3. Consultar link e expiração | ConsultarLinkDownload | URL assinada e sua expiração, quando informada. |
| 4. Baixar arquivo de retorno | BaixarArquivoRetorno | Envelope retBaixarArquivoRetorno com o ramo selecionado da tabela abaixo. |

São nove operações de negócio e um diagnóstico opcional de autenticação. Não é necessário clicar em Autenticar antes de abrir ou acompanhar uma solicitação: a DLL obtém e reutiliza o token. Cada clique faz somente a operação escolhida, sem repetição, polling ou encadeamento automático. No download, a URL assinada é suficiente; o exemplo não exige credenciais OAuth nem as envia ao armazenamento.

| Família na tela | TipoConsultaAACBS | Propriedade do resultado do download |
| --- | --- | --- |
| Débitos | Debitos | Result.ArquivoDebitos |
| Créditos | Creditos | Result.ArquivoCreditos |
| Pagamentos | Pagamentos | Result.ArquivoPagamentos |
| Recolhimentos | Recolhimentos | Result.ArquivoRecolhimentos |
| DARF adquirente (RAD) | DarfAdquirente | Result.ArquivoDarfAdquirente |
| DARF contribuinte (PCONT) | DarfContribuinte | Result.ArquivoDarfContribuinte |

Consultar pagamentos e recolhimentos apenas recupera os registros da Receita; não efetua pagamento. Não há TXT, FTP, UniDANFE, impressão, download automático de PDF ou pagamento no fluxo AACBS.

## Como percorrer o fluxo

1. Informe as credenciais e o CNPJ **base da matriz com exatamente oito dígitos**, como string, incluindo zeros iniciais. Não informe o CNPJ completo de 14 dígitos.
2. Escolha a abertura de débitos, créditos, pagamentos, recolhimentos, RAD ou PCONT. Antes de iniciar outra solicitação, guarde o recibo e o contexto anterior. Uma nova abertura limpa o tíquete e o link anteriores para não atribuí-los à nova tentativa. Em sucesso, a tela preenche o novo tíquete e seleciona a família correspondente.
3. Confirme HTTP 201, ausência de erro e presença de tiqueteSolicitacao no recibo. tEASegundos é a estimativa em segundos; -1 significa estimativa desconhecida. HTTP 201 confirma somente a abertura, sem comprovar geração de DARF.
4. Consulte a situação com o mesmo tíquete. PENDENTE e EM_PROCESSAMENTO exigem acompanhamento posterior decidido pela aplicação. ERRO e EXPIRADA são resultados do processamento e mantêm seus dados no XML.
5. Em CONCLUIDA, consulte o link. A tela copia a URL assinada integral e a expiração para os campos de download.
6. Baixe o arquivo mantendo base, família, tíquete e URL da mesma solicitação. Para retomar após fechar o aplicativo, recupere manualmente esse contexto dos seus registros. A tela não possui journal persistente de tentativas nem garante idempotência fiscal remota.

Alterar base, tíquete ou família limpa o link e sua expiração. Preencha o contexto antes de inserir uma URL. Preserve também ambiente e contexto de acesso da abertura.

urlAssinadaExpiraEm é opcional no pedido de download. Quando vier no retorno do link, copie o texto integral, incluindo frações e fuso. Não invente data, não trunque a URL nem modifique sua query. Uma expiração conhecida já vencida impede o download na DLL. Para obter outro link do mesmo tíquete, siga a disponibilidade permitida pela Receita; não abra outra solicitação apenas para renovar a URL.

Para consultar pagamentos por código, abra com `ExemploAACBS.ConsultarPagamentos(cnpjBase, configuracao)`, guarde `Result.TiqueteSolicitacao` e acompanhe pelas mesmas chamadas `ConsultarSituacao` e `ConsultarLink`. No download, use `ExemploAACBS.BaixarArquivo(TipoConsultaAACBS.Pagamentos, cnpjBase, tiquete, url, expiracao, ambiente)` e leia `Result.ArquivoPagamentos`. Para recolhimentos, use `ConsultarRecolhimentos`, `TipoConsultaAACBS.Recolhimentos` e `Result.ArquivoRecolhimentos`. Cada método executa somente sua própria etapa. A tela não transforma um CNPJ completo em base: a entrada integral chega à validação da DLL, que recusa tamanhos diferentes de oito antes do transporte.

## Parâmetros dos DARFs

Na seção de DARF da aba, escolha **Pagamento total** ou **Pagamento parcial**. No total, os campos parciais ficam desabilitados e não são incluídos no pedido, mesmo que contenham texto de uma edição anterior. A tela pede confirmação antes de abrir uma solicitação DARF; só a confirmação afirmativa executa o serviço. Nenhum parâmetro real é preenchido automaticamente.

### RAD — adquirente

Informe uma chave DF-e por linha, de 1 a 99 chaves distintas de 44 caracteres. A opção de pagamento vale para o lote inteiro. No parcial, informe um valor por linha, na mesma ordem das chaves. Não deixe linhas vazias no meio das listas. O exemplo preserva a ordem; a DLL valida tamanho, duplicidade, cardinalidade e contrato fiscal.

O helper cria o modelo GerarDarfAdquirente com ChaveDFE como List<string> e ValorDarfParcial como List<decimal> somente no parcial. Não usa o antigo grupo Solicitacoes nem opção por chave. O resultado RAD é global para o lote.

### PCONT — contribuinte

Informe o período de apuração em MM/yyyy. No parcial, preencha um único valor no campo PCONT; ele vai na raiz do pedido, e não na lista RAD. No total, o campo é omitido.

Na tela, escreva valores monetários com **ponto decimal e até duas casas**, por exemplo 10.50 ou 0. Não use vírgula, separador de milhar ou expoente. Os valores são decimal, sem conversão para double ou arredondamento de casas extras. Zero é preservado; saldo, elegibilidade e mínimo do RAD são avaliados pela Receita, sem fabricar principal ou somas locais.

Os métodos de uso da DLL são:

~~~csharp
// ambiente foi escolhido explicitamente na aplicação: Producao (1) ou Homologacao (2), piloto AACBS.
var configuracao = ExemploAACBS.CriarConfiguracao(clientID, clientSecret, ambiente);
// cnpjBase, chaves e valores vêm da aplicação autorizada.
var radTotal = ExemploAACBS.GerarDarfAdquirente(
    cnpjBase, chaves, "PAGAMENTO_TOTAL", null, configuracao);

var radParcial = ExemploAACBS.GerarDarfAdquirente(
    cnpjBase, chaves, "PAGAMENTO_PARCIAL", valoresNaOrdemDasChaves, configuracao);

var pcontTotal = ExemploAACBS.GerarDarfContribuinte(
    cnpjBase, periodo, "PAGAMENTO_TOTAL", null, configuracao);

var pcontParcial = ExemploAACBS.GerarDarfContribuinte(
    cnpjBase, periodo, "PAGAMENTO_PARCIAL", valorParcial, configuracao);
~~~

São alternativas de abertura, não quatro chamadas a executar em sequência. Guarde o tíquete devolvido pela chamada escolhida e use ConsultarSituacao, ConsultarLink e BaixarArquivo separadamente, conforme os métodos do mesmo arquivo. Cada método retorna Result tipado, Xml e HttpStatusCode.

## Resultado final e XML

No download RAD/PCONT, leia CdRetorno no ramo correspondente. HTTP 200 do armazenamento também pode conter erro de aplicação. Em DARF_GERADO, PCONT exige Darf e InformacoesPagamento. No RAD, um ou ambos os grupos podem estar ausentes conforme o schema; confira os dados necessários antes de usar uma guia. O exemplo exibe o XML da DLL sem inventar campos ou declarar que o DARF está completo.

PIX, código de barras e linkDarfPDF são dados do resultado. A tela não abre o link, não baixa o PDF e não efetua pagamento. A variante recebida dataMaximaPagamento ou dataVencimento e os valores monetários são preservados pela DLL.

Na abertura e na situação, DadosInvalidos contém itens estruturados com campo, valor e tipo texto/número. No arquivo final DARF, a lista é textual. Código, mensagem e dados inválidos permanecem no XML, inclusive quando a aplicação retorna erro.

Débitos, créditos, pagamentos e recolhimentos usam ni/apuracao; uma apuração vazia pode ser válida em consulta incremental. O ni retornado é texto de oito ou 14 dígitos da mesma raiz do pedido, preservado integralmente com seus zeros iniciais. A tolerância a 14 dígitos é uma compatibilidade da DLL com o comportamento observado da API. O CNPJ-base dos pedidos continua exigindo exatamente oito dígitos; não copie automaticamente o ni completo para um novo pedido. O arquivo DARF tem outro contrato, sem esses campos.

O botão Salvar grava somente o XML retornado, sem o cabeçalho informativo da visualização. Credenciais, tíquetes, URLs assinadas e dados fiscais devem ser protegidos no aplicativo consumidor. O XML de autenticação e o token não são exibidos nem salvos.

## Falhas e retomada

A autenticação auxiliar expõe AACBSAutenticacaoException no namespace Unimake.Business.DFe.Servicos.AACBS. Suas propriedades HttpStatusCode e CodigoOAuth permitem diagnosticar a rejeição sem interpretar mensagem ou exibir corpo bruto. Esse HTTP pertence ao OAuth, anterior à operação fiscal. Código desconhecido é null. Autenticação explícita atendida pelo cache é informada como tal, sem apresentar zero como status remoto.

Falhas técnicas exibem a etapa local alcançada e separam **HTTP fiscal/download** de **HTTP OAuth**. Um status conhecido permanece disponível mesmo quando a leitura ou conversão do retorno falha. Na ausência de evidência, o status aparece como **não disponível**; zero não é apresentado como resposta HTTP remota. A etapa local ajuda a localizar a falha, mas não comprova que houve envio nem processamento remoto. Esse registro não classifica a disponibilidade global da API.

A mensagem usa textos controlados, sem ler ou exibir Message, ToString() ou InnerException da exceção, corpo remoto, credenciais, token ou URL assinada. Cada clique recebe um contexto novo, sem herdar status da tentativa anterior. A tela não repete chamadas. Quando a abertura falha sem recibo, pode haver processamento remoto: não conclua que outro tíquete identificado antes na tela pertence a essa tentativa e não abra outro DARF para contornar a falha. Preserve a tentativa na aplicação consumidora e reconcilie o resultado antes de eventual nova abertura.

Os helpers aceitam um contexto opcional para consultar a mesma informação fora da tela. Por exemplo, dentro do projeto do exemplo:

~~~csharp
var diagnostico = new DiagnosticoAACBS();
try
{
    var retorno = ExemploAACBS.ConsultarPagamentos(cnpjBase, configuracao, diagnostico);
    // Guarde o recibo e o contexto somente conforme a política da aplicação.
}
catch (Exception ex)
{
    Console.WriteLine(diagnostico.FormatarFalha(ex, abertura: true));
    throw; // Preserve a exceção original para o tratamento do chamador.
}
~~~

O contexto mantém somente etapa, status HTTP e indicação de falha auxiliar; não retém a exceção nem o corpo da resposta. O parâmetro é opcional, portanto as chamadas sem contexto continuam válidas. No Visual Studio, uma interrupção no ponto em que a exceção é lançada pode ser de primeira chance: ao continuar a execução, o catch da tela apresenta o diagnóstico controlado. Essa parada isolada não comprova uma exceção sem tratamento.

A confirmação de abertura do exemplo não substitui essa reconciliação. A RAD-01 histórica permanece indeterminada; a adaptação e seus testes não autorizam sua repetição nem comprovam resolução dos HTTP 404 ou disponibilidade operacional.

## Validação offline

O projeto usa o pacote oficial Unimake.DFe 20261211.1140.10, publicado no nuget.org, com a compatibilidade NI 8/14 de pagamentos/recolhimentos. Ao atualizar o pacote, mantenha sincronizados packages.config e os dois HintPaths da DLL principal e de GeradorCIOTShared.dll, ambos em lib/netstandard2.0 do mesmo pacote. Este é um projeto clássico com packages.config: a restauração pela solução deve incluir RestorePackagesConfig=true. Não versione a pasta packages.

ExemploCSharpAACBSTest compila por link o mesmo AACBS/ExemploAACBS.cs e executa os métodos reais com AACBSTransporteControlado e ApiTransportExecutorFactory.Override. Cobre os ciclos explícitos de consulta e DARF, total/parcial, recibos, erros, contexto do arquivo, URL e expiração, sem autenticar o storage nem realizar requests extras.

Os dados são sintéticos e o transporte é simulado. Compilar, inspecionar a interface e executar esses testes não exige credenciais reais nem chamadas à Receita. O aplicativo faz chamadas reais somente quando o usuário solicita uma operação; não use massas sintéticas da suíte em operações reais.

Após compilar o exemplo Debug, execute a verificação dos controles no Windows PowerShell:

~~~powershell
powershell.exe -NoProfile -STA -ExecutionPolicy Bypass -File "Exemplos\CSharp\AACBS\Testes\Testar-InterfaceOffline.ps1"
~~~

O comando parte da raiz do repositório. Ele instancia a tela sem exibi-la nem clicar em operações remotas e verifica os seis tipos de arquivo, o novo tíquete, a limpeza do link anterior e a habilitação dos novos botões. Também invoca o tratamento da UI com um delegate que apenas lança uma falha local sintética: confere HTTP 502 fiscal/download, status ausente/zero, HTTP OAuth separado, contexto novo por tentativa, controles reabilitados, ausência de repetição e de conteúdo da exceção ou de sua exceção interna. Esse teste não cria serviços nem usa transporte fiscal. Os ciclos HTTP simulados e a validação do NI ficam em `ExemploCSharpAACBSTest`, usando o mesmo helper de produção do exemplo.
