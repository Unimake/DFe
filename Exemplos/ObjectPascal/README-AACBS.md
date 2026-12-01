# AACBS no Lazarus / Object Pascal

Abra `Treinamento.lpi` no Lazarus e execute o projeto. A tela principal contém a
aba **Demais documentos**, com os exemplos anteriores, e a aba **AACBS**, com os campos
e botões deste fluxo. Os grupos anteriores permanecem disponíveis por rolagem.
A aba e o formulário principal usam a mesma base de desenho, 144 PPI, para
preservar o layout na escala aplicada pelo Lazarus.

O consumo usa a instalação **INTEROP/COM da Unimake.DFe**, por `CreateOleObject`.
Instale uma versão da DLL com AACBS e suas dependências, registrada para a
arquitetura do executável: um programa Win64 requer COM de 64 bits; um programa
Win32 requer COM de 32 bits. O compilador disponível nesta entrega é o Free
Pascal 3.2.2 para Win64. O pacote NuGet .NET sozinho não registra os ProgIDs.
O exemplo não registra DLLs nem altera a instalação de outros aplicativos.

## Arquivos para usar como referência

| Unidade | Finalidade |
| --- | --- |
| `AACBSComum.pas` | Contexto da solicitação, resultado seguro, configuração e funções compartilhadas. |
| `AACBSAutenticar.pas` | Autenticação opcional, com HTTP, código OAuth sanitizado e indicação de token disponível. |
| `AACBSConsultarDebitos.pas` | Abertura de uma solicitação de débitos e obtenção do tíquete. |
| `AACBSConsultarCreditos.pas` | Abertura de uma solicitação de créditos e obtenção do tíquete. |
| `AACBSConsultarSituacao.pas` | Consulta da situação de processamento de um tíquete. |
| `AACBSConsultarLink.pas` | Obtenção da URL assinada e de sua expiração. |
| `AACBSBaixarArquivo.pas` | Download e recebimento do arquivo convertido pela DLL em XML. |
| `AACBSFrame.pas` / `.lfm` | Campos, botões, apresentação dos resultados e gravação explícita do XML. |

As unidades dos serviços seguem o padrão dos outros exemplos: instanciar o
modelo XML e o serviço COM, preencher suas propriedades e chamar
`Executar(IUnknown(modelo), IUnknown(configuracao))`. A DLL transforma XML/JSON,
valida e transporta. Não há montagem própria de HTTP, Basic ou Bearer.

O construtor dos exemplos aceita uma fábrica opcional somente para permitir
testes com objetos simulados. Na integração normal, basta `TAACBSConsultarCreditos.Create`.

## Como executar as etapas

O ambiente deste exemplo é **Produção Beta**, correspondente a
`TipoAmbiente = 1`. As rotas de Produção Restrita ainda não estão qualificadas
para este fluxo. Não altere o ambiente para homologação esperando uma rota igual.

1. Digite Client ID e Client Secret na aba. O segredo fica mascarado e as
   credenciais permanecem somente na memória, sem arquivo de configuração.
   Elas precisam estar habilitadas para as operações escolhidas no Beta.
2. Informe o CNPJ base da matriz com **exatamente oito dígitos**, como texto,
   preservando zeros iniciais. Um CNPJ de 14 dígitos é rejeitado, sem truncamento.
3. Escolha **Solicitar débitos** ou **Solicitar créditos**. A chamada devolve
   tíquete e estimativa de atendimento, não o arquivo com os lançamentos. Em caso
   de sucesso, a tela preenche tíquete e família e limpa o link anterior.
4. Consulte a situação do mesmo tíquete. Quando ainda estiver pendente ou em
   processamento, aguarde antes de consultar novamente. Com `CONCLUIDA`, consulte
   o link e a expiração.
5. Baixe o arquivo com a mesma base, família e tíquete da solicitação original.
   O retorno é `retBaixarArquivoRetorno`, com `retArquivoDebitos` ou
   `retArquivoCreditos`. A tela permite visualizar e salvar o XML em UTF-8.

Cada clique executa somente a operação escolhida. As chamadas são síncronas na
interface, seguindo o padrão dos outros exemplos; os controles ficam bloqueados
durante a chamada. Não há polling, espera automática, retentativa ou encadeamento.
A aplicação decide quando consultar situação e link. Abrir outra solicitação
pode consumir limites e avançar o fluxo incremental: guarde o tíquete antes disso.

Não é preciso clicar em **Testar autenticação** antes das consultas: a DLL obtém
e reutiliza o token quando necessário. A autenticação explícita exibe somente
HTTP, código OAuth permitido e indicação de token utilizável. Quando usa cache,
a tela informa que não houve chamada HTTP; zero não é um status recebido.
Token, XML de autenticação, descrição OAuth e URI de erro não são exibidos ou salvos.

Este fluxo OAuth não carrega certificado digital. O acesso está configurado como
direto (`HasProxy = False`); se necessário, adapte as propriedades de proxy de
`Configuracao` da DLL à infraestrutura da aplicação.

## Retomar, baixar e interpretar o XML

Guarde em armazenamento privado da sua aplicação o XML fiscal, a base, a família
e o tíquete. O exemplo mantém somente o último XML em memória. Após reabrir o
programa, preencha o contexto original para retomar, sem outra abertura fiscal.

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

O runner passou com **113 verificações, sem falhas**. A cobertura inclui as seis
operações, parâmetros COM, CNPJ base, autenticação segura e cache, erros fiscais,
arquivo vazio, URL longa integral, expiração opcional e referências COM nulas.
Os casos nulos preservam o tipo `varDispatch`/`varUnknown` com ponteiro nulo,
além de `Null` e `Unassigned`, sem tentar acessar o objeto inexistente.

A regressão da interface usa o startup e o manifesto reais do projeto, sem
redimensionar a janela antes de conferir a abertura. Ela verifica que o retorno
XML e o botão de salvar ficam acessíveis na abertura normal e no tamanho mínimo:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Testes\Testar-AACBSInterfaceOffline.ps1
```

Esse runner passou com **15 verificações, sem falhas**, na escala de 144 PPI.
Todos os cliques são desconectados antes da exibição da janela. O teste não
aciona serviços, não registra COM e não usa credenciais. A compilação e seus
artefatos ficam isolados em `.local`, como nos testes de serviço.

Pagamentos, recolhimentos e DARFs RAD/PCONT permanecem fora deste exemplo,
conforme as pendências reais do plano AACBS. O fluxo AACBS não inclui TXT,
FTP ou impressão UniDANFE.
