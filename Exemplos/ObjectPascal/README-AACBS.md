# AACBS no Lazarus / Object Pascal

Abra `Treinamento.lpi` no Lazarus e execute o projeto. A tela principal contém a
aba **Demais documentos**, com os exemplos anteriores, e a aba **AACBS**, com os campos
e botões deste fluxo. Os grupos anteriores permanecem disponíveis por rolagem.
A aba e o formulário principal usam a mesma base de desenho, 144 PPI, para
preservar o layout na escala aplicada pelo Lazarus.

Dentro da área de etapas, a aba **Consultas** reúne débitos, créditos, pagamentos
e recolhimentos. RAD, PCONT e continuação têm abas próprias. Os seletores de
pagamento de RAD e PCONT habilitam os campos parciais quando a opção é parcial.
No pagamento total, os campos parciais ficam desabilitados e a solicitação ignora
seu conteúdo.

O consumo usa a instalação **INTEROP/COM da Unimake.DFe**, por `CreateOleObject`.
Instale uma versão da DLL com AACBS e suas dependências, registrada para a
arquitetura do executável: um programa Win64 requer COM de 64 bits; um programa
Win32 requer COM de 32 bits. O compilador disponível nesta entrega é o Free
Pascal 3.2.2 para Win64. O pacote NuGet .NET sozinho não registra os ProgIDs.
O exemplo não registra DLLs nem altera a instalação de outros aplicativos.
Para RAD/PCONT, essa instalação precisa conter os modelos, serviços e métodos
INTEROP de DARF descritos no [contrato DARF](../../docsplan/aacbs/contratos/DARF.md).

## Arquivos para usar como referência

| Unidade | Finalidade |
| --- | --- |
| `AACBSComum.pas` | Contexto da solicitação, resultado seguro, configuração e funções compartilhadas. |
| `AACBSAutenticar.pas` | Autenticação opcional, com HTTP, código OAuth sanitizado e indicação de token disponível. |
| `AACBSConsultarDebitos.pas` | Abertura de uma solicitação de débitos e obtenção do tíquete. |
| `AACBSConsultarCreditos.pas` | Abertura de uma solicitação de créditos e obtenção do tíquete. |
| `AACBSConsultarPagamentos.pas` | Abertura de uma solicitação de pagamentos e obtenção do tíquete. |
| `AACBSConsultarRecolhimentos.pas` | Abertura de uma solicitação de recolhimentos e obtenção do tíquete. |
| `AACBSGerarDarfAdquirente.pas` | Abertura RAD com uma ou mais chaves DF-e e opção total ou parcial. |
| `AACBSGerarDarfContribuinte.pas` | Abertura PCONT para um período de apuração, com opção total ou parcial. |
| `AACBSConsultarSituacao.pas` | Consulta da situação de processamento de um tíquete. |
| `AACBSConsultarLink.pas` | Obtenção da URL assinada e de sua expiração. |
| `AACBSBaixarArquivo.pas` | Download e recebimento do arquivo convertido pela DLL em XML. |
| `AACBSFrame.pas` / `.lfm` | Campos, botões, apresentação dos resultados e gravação explícita do XML. |

As unidades dos serviços seguem o padrão dos outros exemplos: instanciar o
modelo XML e o serviço COM, preencher suas propriedades e chamar
`Executar(IUnknown(modelo), IUnknown(configuracao))`. A DLL transforma XML/JSON,
valida e transporta. Não há montagem própria de HTTP, Basic ou Bearer.

O construtor dos exemplos aceita uma fábrica opcional somente para permitir
testes com objetos simulados. Na integração normal, instancie a classe da
operação, por exemplo `TAACBSConsultarPagamentos.Create` ou
`TAACBSConsultarRecolhimentos.Create`, e chame `Executar(Contexto)`.
**Testar autenticação** é uma ação auxiliar opcional.

## Como executar as etapas

Selecione explicitamente **Produção (1)** ou **Produção Restrita (Piloto) (2)**
antes de abrir ou retomar uma solicitação. Produção substitui o antigo rótulo
Produção Beta e continua com o valor 1; a seleção inicial permanece Produção.
O valor 2 usa as rotas prr-apuracao-cbs/v2 publicadas para o piloto.
A API enumera o valor 2 como Homologacao, mas neste exemplo AACBS ele significa
Produção Restrita (Piloto), sem presumir regras de homologação da NF-e.

Ao usar as unidades sem a tela, preencha `Contexto.TipoAmbiente` explicitamente
com 1 ou 2; um record inicializado com `Default(TContextoAACBS)` possui zero,
que é rejeitado.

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


1. Digite Client ID e Client Secret na aba. O segredo fica mascarado e as
   credenciais permanecem somente na memória, sem arquivo de configuração.
   Elas precisam estar habilitadas para as operações escolhidas no ambiente selecionado.
2. Informe o CNPJ base da matriz com **exatamente oito dígitos**, como texto,
   preservando zeros iniciais. Um CNPJ de 14 dígitos é rejeitado, sem truncamento.
3. Escolha **Solicitar débitos**, **Solicitar créditos**, **Solicitar pagamentos**,
   **Solicitar recolhimentos**, **Solicitar DARF adquirente** ou
   **Solicitar DARF contribuinte**. Para DARF, preencha os parâmetros descritos
   abaixo e confirme a abertura na tela. HTTP 201 com `tiqueteSolicitacao` e
   `tEASegundos` confirma a abertura. O valor `-1` indica estimativa indisponível.
   Em caso de sucesso, a tela preenche o tíquete e a família e mantém a base informada. Uma nova
   abertura limpa o tíquete, o link e a expiração anteriores, inclusive se falhar.
4. Consulte a situação do mesmo tíquete. Quando ainda estiver pendente ou em
   processamento, aguarde antes de consultar novamente. Com `CONCLUIDA`, consulte
   o link e a expiração.
5. Baixe o arquivo com a mesma base, família e tíquete da solicitação original.
   O retorno é `retBaixarArquivoRetorno`, com o ramo correspondente à família
   persistida, conforme a tabela abaixo. A tela permite visualizar e salvar o XML
   em UTF-8.

Cada clique executa somente a operação escolhida. As chamadas são síncronas na
interface, seguindo o padrão dos outros exemplos; os controles ficam bloqueados
durante a chamada. Não há polling, espera automática, retentativa ou encadeamento.
A aplicação decide quando consultar situação e link. Abrir outra solicitação
pode consumir limites e, nas consultas de débitos/créditos, avançar o fluxo
incremental: guarde o tíquete antes disso. A confirmação da tela de DARF não
substitui a autorização e a habilitação fiscal da aplicação. Os testes deste
exemplo são offline; uma abertura real de DARF exige autorização específica
para o cenário e seu efeito fiscal esperado. Se perder a resposta do POST,
preserve a tentativa para conciliação e não repita automaticamente.

Não é preciso clicar em **Testar autenticação** antes das consultas: a DLL obtém
e reutiliza o token quando necessário. A autenticação explícita exibe somente
HTTP, código OAuth permitido e indicação de token utilizável. Quando usa cache,
a tela informa que não houve chamada HTTP; zero não é um status recebido.
Token, XML de autenticação, descrição OAuth e URI de erro não são exibidos ou salvos.

Este fluxo OAuth não carrega certificado digital. O acesso está configurado como
direto (`HasProxy = False`); se necessário, adapte as propriedades de proxy de
`Configuracao` da DLL à infraestrutura da aplicação.

## Parâmetros de DARF total e parcial

O `TContextoAACBS` mantém os campos comuns de acesso e correlação e acrescenta
`ChavesDFE` e `ValoresParciais`, ambos `TVetorTextoAACBS` (`array of WideString`),
além de `OpcaoPagamento`, `Pa` e `ValorParcial`, todos `WideString`.

| Operação | Parâmetros de abertura |
| --- | --- |
| RAD — adquirente | Informe de 1 a 99 chaves DF-e, cada uma como texto de 44 caracteres, sem duplicadas e na ordem desejada. A opção de pagamento vale para o lote inteiro. Na tela, informe uma chave por linha. |
| RAD parcial | Use `OpcaoPagamento = 'PAGAMENTO_PARCIAL'` e um item de `ValoresParciais` para cada item de `ChavesDFE`, na mesma ordem. Na tela, informe um valor por linha, alinhado à chave correspondente. |
| PCONT — contribuinte | Informe `Pa` como `MM/AAAA`, por exemplo `11/2026`, com mês de `01` a `12`. O período é texto, preservado no formato esperado pela DLL. |
| PCONT parcial | Use `OpcaoPagamento = 'PAGAMENTO_PARCIAL'` e preencha o texto `ValorParcial`. |
| Total, nas duas famílias | Use `OpcaoPagamento = 'PAGAMENTO_TOTAL'` e deixe os valores parciais ausentes. A DLL omite `valorDarfParcial` do JSON. |

O exemplo RAD passa cada chave por `oXml.AddChaveDFE(...)` e cada valor parcial
por `oXml.AddValorDarfParcial(...)`. O PCONT atribui o parcial a
`oXml.ValorDarfParcialField`. Esses membros COM recebem texto: use ponto decimal,
como `'10.25'` ou `'0.00'`, sem separador de milhar. Não converta por `Double`,
`StrToFloat`, `FloatToStr` ou formato dependente da configuração regional.
Os valores ficam em `decimal` dentro da DLL, com até 16 dígitos inteiros e duas
casas fracionárias significativas, sem arredondamento. Na entrada deste exemplo,
use no máximo duas casas textuais: `1.00` é válido; `1.000` é rejeitado antes do COM,
mesmo que o valor numérico seja equivalente. Zero explícito é distinto de valor
ausente. A Receita avalia a elegibilidade fiscal; o mínimo agregado do
RAD pode produzir `DADOS_PAGAMENTO_RAD_INVALIDOS` na consulta de situação.

As duas unidades usam `Versao = '1.00'`, o CNPJ base textual de oito dígitos e
`UrlRetorno` vazio, acompanhando a solicitação pelas chamadas explícitas de
situação e link já existentes. Elas não hospedam webhook.

## Retomar, baixar e interpretar o XML

Guarde em armazenamento privado da sua aplicação o XML fiscal, a base, a família
e o tíquete, junto do ambiente e do contexto de acesso. O exemplo mantém somente
o último XML em memória. Após reabrir o programa, preencha o contexto original
para retomar, sem outra abertura fiscal. Situação e link são os mesmos serviços
para as seis famílias contempladas pelo exemplo.

| Família | `Contexto.TipoConsulta` / valor COM | Ramo de `oServico.Result` no download | Raiz dentro de `retBaixarArquivoRetorno` |
| --- | --- | --- | --- |
| Débitos | `1` | `ArquivoDebitos` | `retArquivoDebitos` |
| Créditos | `2` | `ArquivoCreditos` | `retArquivoCreditos` |
| Pagamentos | `3` | `ArquivoPagamentos` | `retArquivoPagamentos` |
| Recolhimentos | `4` | `ArquivoRecolhimentos` | `retArquivoRecolhimentos` |
| DARF adquirente (RAD) | `5` | `ArquivoDarfAdquirente` | `retArquivoDarfAdquirente` |
| DARF contribuinte (PCONT) | `6` | `ArquivoDarfContribuinte` | `retArquivoDarfContribuinte` |

Não troque a família de um tíquete para interpretar seu arquivo. A família do
pedido seleciona o parser da DLL e o ramo do resultado; o download exige o
mesmo tíquete da solicitação.

O campo `ni` dos arquivos de pagamentos e recolhimentos, disponível como
`Ni` no resultado tipado, pode trazer 8 ou 14 dígitos. Preserve-o como texto,
com todos os zeros iniciais. Use no download o CNPJ base de oito dígitos
informado na abertura. A tela visualiza e salva o XML devolvido pela DLL,
incluindo o NI recebido.

O link retornado e a expiração são copiados para os campos de download. Alterar
base, família ou tíquete limpa o link anterior. Para retomar diretamente o
download, preencha primeiro esse contexto e depois cole a URL assinada completa,
incluindo toda a query. O campo permite endereços longos. Preservar os valores
sem aparar ou recodificar é parte do contrato de uma assinatura.

`urlAssinadaExpiraEm` é opcional no pedido de download. Se o retorno do link a
informou, copie o texto completo, incluindo frações de segundo e fuso. Não
invente uma data. Se o link expirou, consulte outro link para o mesmo tíquete,
sem abrir uma nova solicitação fiscal apenas para renovar o endereço.

O download usa a URL assinada sem credenciais OAuth ou certificado na
configuração. Por isso, funciona sem preencher Client ID e Client Secret na aba.
O XML do link contém um endereço sensível, e os arquivos podem conter dados
fiscais: salve-os em local privado e não os inclua em logs públicos ou no Git.

Confira os campos de erro no XML, além do HTTP. Uma exceção COM resulta em
mensagem fixa na tela, sem imprimir `E.Message`, `ThrowHelper` ou corpo remoto.
A exceção .NET `AACBSAutenticacaoException` não é uma interface COM: este exemplo
não promete ler suas propriedades no objeto de exceção do Lazarus. Para o
diagnóstico explícito, use o resumo sanitizado de `TAACBSAutenticar`.

Para DARF, o HTTP 200 do armazenamento comprova o download e exige conferir
`ArquivoDarfAdquirente.CdRetorno` ou `ArquivoDarfContribuinte.CdRetorno`. Somente
`DARF_GERADO` representa o ramo de sucesso. Os códigos
`DFE_NAO_ENCONTRADO`, `VALOR_PARCIAL_SUPERIOR_DFE`, `CNPJ_NAO_ADQUIRENTE` e
`DADOS_DE_ENTRADA_INVALIDOS` preservam o erro de negócio com `Mensagem`,
inclusive no PCONT. Não interprete o recibo HTTP 201 como DARF gerado.

No sucesso RAD, `Darf` e `InformacoesPagamento` são grupos opcionais:
confira a referência COM antes de acessar cada um. No PCONT, ambos são
obrigatórios no contrato de sucesso. `Darf` fornece `ChavePIX`, `CodigoBarras`
textual e `LinkDarfPDF`; `InformacoesPagamento` fornece os valores da Receita e
uma das datas `DataVencimento` ou `DataMaximaPagamento`. PCONT inclui multa e
juros. Preserve os valores recebidos sem recompor o total. A presença desses
dados não dispara pagamento, abertura de navegador ou download de PDF.

`dadosInvalidos` tem formas diferentes conforme a fase. Na abertura e na
situação, `GetDadosInvalidos(I)` devolve um objeto com `Campo`, `Valor` textual e
`Tipo` (`1 = Texto`, `2 = Numero`), preservando a ordem e a grafia do número
recebido. No arquivo final DARF, `GetDadosInvalidos(I)` devolve diretamente um
texto; a lista é obrigatória para `DADOS_DE_ENTRADA_INVALIDOS` e opcional nos
demais erros. Em ambas as formas, percorra de zero até
`GetDadosInvalidosCount() - 1`, sem tratar o texto final como objeto estruturado.

Uma lista `apuracao` vazia pode ser um retorno válido de consulta incremental;
ela não comprova a ausência de todo o histórico fiscal do contribuinte.
Para percorrer resultados tipados via COM, use os métodos `Get...Count()` e
`Get...(indice)`, com índice inicial zero, após conferir os erros e a família
efetivamente retornada. Verifique também se o grupo de créditos contém uma
referência COM válida:

```pascal
oArquivo := oServico.Result.ArquivoCreditos;
if not VarIsClear(oArquivo) and not VarIsNull(oArquivo) then
  for I := 0 to Integer(oArquivo.GetApuracaoCount) - 1 do
  begin
    oPeriodo := oArquivo.GetApuracao(I);
    // Usar oPeriodo.Pa e os grupos retornados, conforme o modelo da DLL.
  end;
```

`VarIsClear` também reconhece uma variante `varDispatch` com ponteiro nulo,
que pode representar um grupo ausente no retorno. Apenas `VarIsNull` e
`VarIsEmpty` não impedem o acesso a esse objeto inexistente.

As strings dos modelos/resultados são `WideString`, preservando BSTR/Unicode
nas chamadas COM. A interface faz conversão explícita entre UTF-8 da LCL e
Unicode; a gravação do XML usa UTF-8 sem BOM.

## Compilação e testes offline

No diretório do exemplo, compile pelo Lazarus ou pela linha de comando:

```powershell
& 'C:\lazarus\lazbuild.exe' Treinamento.lpi
```

Os testes em `Testes` compilam as mesmas unidades dos exemplos e injetam uma
fábrica de objetos `IDispatch` simulados. Não exigem COM fiscal registrado,
certificado ou credenciais reais e não fazem chamadas à Receita. Os artefatos
ficam em `.local`, ignorado pelo Git. O runner de serviços não abre a interface nem executa
operações de outros documentos.

Execute os testes a partir do diretório do exemplo:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Testes\Testar-AACBSOffline.ps1
```

O runner exercita as operações com objetos simulados: parâmetros COM, CNPJ base,
autenticação segura e cache, erros fiscais, arquivo vazio, URL longa integral,
expiração opcional e referências COM nulas. Os cenários DARF verificam total e
parcial, ordem das chaves e dos valores, período de apuração, precisão textual e
continuidade pelas famílias `5` e `6`. Pagamentos e recolhimentos percorrem
abertura, situação, link e download para ambas as larguras de NI, com
comparação do XML integral e da quantidade de chamadas.
Os casos nulos preservam o tipo `varDispatch`/`varUnknown` com ponteiro nulo,
além de `Null` e `Unassigned`, sem tentar acessar o objeto inexistente.

A regressão da interface usa o startup e o manifesto reais do projeto, sem
redimensionar a janela antes de conferir a abertura. Ela verifica que o retorno
XML e o botão de salvar ficam acessíveis na abertura normal e no tamanho mínimo:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Testes\Testar-AACBSInterfaceOffline.ps1
```

Esse runner verifica a interface na escala de 144 PPI e testa o fluxo manual
de pagamentos e recolhimentos, o contexto da abertura, a invalidação de links
e a apresentação do XML. Os cliques ficam desconectados antes de mostrar a
janela. O teste aciona os handlers capturados com a fábrica simulada e dados
sintéticos. A compilação e seus artefatos ficam isolados em `.local`.

O exemplo termina na leitura e gravação explícita do XML final da consulta.
