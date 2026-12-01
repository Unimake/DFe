# AACBS no exemplo xHarbour

Este projeto usa um menu de console com `AChoice`. Execute o exemplo e escolha
**AACBS - Apuracao Assistida da CBS** no menu principal. O submenu segue esse
mesmo padrão, com uma opção por serviço e sem alterar as outras demonstrações.

O ambiente desta entrega é **Produção Beta**, correspondente a
`TipoAmbiente = 1`. As rotas de Produção Restrita ainda não estão qualificadas
para este exemplo. Não troque o ambiente para homologação esperando uma rota
equivalente.

## Pré-requisitos

- Windows e a instalação **INTEROP/COM** da Unimake.DFe com suporte a AACBS,
  registrada para a arquitetura do executável. O Builder deste projeto gera
  executável de 32 bits. Instalar somente o pacote NuGet da versão .NET não
  registra os ProgIDs usados por `CreateObject`.
- Dependências correspondentes à mesma versão da DLL instalada.
- Client ID e Client Secret habilitados para as operações escolhidas no Beta.
  O consumo OAuth mostrado aqui não carrega certificado digital.
- Para salvar o retorno pelo menu, o componente Windows `ADODB.Stream`, usado
  para escrever o texto em UTF-8. A gravação é uma ação explícita do operador.

O exemplo não atualiza ou registra DLLs no Windows e não altera o cadastro de
outros aplicativos. Os testes offline não precisam de credenciais nem de COM
registrado.

### C# funciona, mas o xHarbour apresenta a mensagem genérica

O C# resolve as dependências pelo NuGet; o xHarbour carrega a instalação COM
de 32 bits. Conseguir criar os objetos com `CreateObject` não comprova que todas
as dependências usadas durante a execução estejam instaladas.

Na instalação examinada em 01/12/2026, a DLL principal correspondia ao build
INTEROP, mas faltava `System.IO.Pipelines.dll`, versão de assembly `11.0.0.0`,
exigida pelo `System.Text.Json` instalado. O processamento de um JSON sintético
reproduziu a falha sem a dependência e passou com a instalação completa. Isso é
uma falha local de instalação; não comprova erro nas credenciais. A mensagem
genérica, isoladamente, também pode ter outras causas.

Antes de repetir uma operação fiscal, execute este diagnóstico **offline** a
partir desta pasta:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Testes\Testar-AACBSDependenciasCOM.ps1
```

O script lê somente a localização da DLL no registro COM de 32 bits e testa o
parser JSON com dados sintéticos, em um processo novo do Windows PowerShell de
32 bits. Não chama serviços, não lê credenciais, não altera a instalação e não
acessa a rede. Em caso de dependência ausente, repare a instalação INTEROP com
as dependências da mesma compilação; reinicie o exemplo após o reparo.

Para reproduzir preventivamente a ausência observada e validar o conjunto
completo do build, use:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Testes\Testar-AACBSDependenciasCOM.ps1 -DiretorioInstalacao "C:\projetos\github\Unimake.DFe\source\Unimake.DFe\Compilacao\INTEROP_Release\netstandard2.0" -TestarRegressao
```

A regressão trabalha em uma cópia ignorada pelo Git, remove da massa somente
`System.IO.Pipelines.dll`, confirma a falha e depois confirma o sucesso com a
dependência restaurada. Cada cenário roda em um processo separado, evitando que
uma DLL já carregada esconda a ausência. O diretório original não é modificado.
O instalador INTEROP também precisa distribuir essa dependência; atualizar
apenas `Unimake.Business.DFe.dll` não garante uma instalação completa.

## Organização dos fontes

| Arquivo | Finalidade |
| --- | --- |
| `AACBSExemplos.prg` | Submenu, entrada de dados, configuração, contexto em memória, exibição e gravação explícita de XML. |
| `AACBS.ch` | Posições do contexto em memória, compartilhadas pelos exemplos. |
| `AACBSAutenticar.prg` | Diagnóstico opcional de autenticação. Não exibe nem grava o token. |
| `AACBSConsultarDebitos.prg` | Abre a solicitação de débitos e recebe o tíquete. |
| `AACBSConsultarCreditos.prg` | Abre a solicitação de créditos e recebe o tíquete. |
| `AACBSConsultarSituacao.prg` | Consulta o processamento do tíquete. |
| `AACBSConsultarLink.prg` | Obtém a URL assinada e a expiração do arquivo. |
| `AACBSBaixarArquivo.prg` | Baixa e recebe o arquivo convertido pela DLL para XML. |

Cada arquivo de serviço demonstra `CreateObject` do modelo XML e do serviço
correspondente, seguido de **uma** chamada `Executar(modelo, configuracao)`.
A função `AACBSExecutar` usa `Invoke("Executar", modelo, configuracao)` e lê
`OleError()` imediatamente. Isso evita os fallbacks de acesso a propriedade e
interface padrão do despacho dinâmico do xHarbour após uma falha COM. Um HRESULT
de erro interrompe o fluxo; o exemplo não tenta outra forma de chamar o serviço.
A DLL faz a validação, autenticação e conversão XML/JSON. O exemplo não monta
HTTP, Basic, Bearer ou JSON por conta própria.

## Percorrendo as operações

1. Use **Configurar Client ID e Client Secret**. Digite o par completo; o segredo
   é mascarado. Os valores permanecem na memória do submenu e não são salvos em
   configuração, XML ou log. Esc cancela a digitação do segredo.
2. Use **Informar/retomar contexto**. Informe o CNPJ base da matriz com exatamente
   **oito dígitos**, incluindo zeros iniciais, e a família: `1 = Debitos` ou
   `2 = Creditos`. Para uma abertura nova, deixe tíquete e link vazios. A tela
   não chama a API ao receber os dados e não reduz um CNPJ de 14 para oito dígitos.
3. Escolha **Solicitar débitos** ou **Solicitar créditos**. Essa chamada entrega
   tíquete e estimativa de atendimento, não o arquivo com os itens. Em caso de
   sucesso, o exemplo guarda o tíquete e a família e limpa o link anterior.
4. Escolha **Consultar situação** com o mesmo tíquete. Se o processamento ainda
   estiver pendente, aguarde antes de fazer uma nova consulta. O exemplo não
   executa polling ou repetição automática.
5. Quando a situação for `CONCLUIDA`, escolha **Consultar link e expiração**.
   A URL e a expiração são copiadas integralmente para o contexto do download.
6. Escolha **Baixar arquivo** com a mesma base, família e tíquete de origem.
   A DLL devolve `retBaixarArquivoRetorno`, contendo `retArquivoDebitos` ou
   `retArquivoCreditos`. Esse serviço usa a URL assinada e não recebe Client ID,
   Client Secret, Bearer ou certificado na configuração do download.

A autenticação explícita é opcional: as chamadas fiscais já autenticam quando
necessário e reutilizam o cache da DLL. Se o token veio do cache, o exemplo
informa que não houve chamada HTTP, em vez de apresentar zero como um status
retornado pelo servidor. Somente os seis códigos OAuth padronizados são
exibidos; códigos desconhecidos e descrições remotas não aparecem no diagnóstico.

Os objetos retornados por `Result` podem conter erro de negócio mesmo quando a
chamada terminou sem exceção COM. Confira o XML e seus campos de erro.
O tratamento de exceções informa a etapa e somente os códigos numéricos locais
`GenCode`, `SubCode`, `OsCode` e, quando disponível, o HRESULT do despacho COM.
O HRESULT é um código local COM, não um status HTTP nem um código OAuth. A etapa
`Executar da DLL` ainda abrange preparação, autenticação e operação: ela sozinha
não comprova que houve POST fiscal. Os códigos locais também não comprovam erro
de credencial. O diagnóstico não imprime `Description`,
`Operation`, `ThrowHelper:GetMessage()`, corpo OAuth ou credenciais. A exceção
.NET `AACBSAutenticacaoException` não é uma interface COM; o exemplo não promete
obter suas propriedades pelo objeto de erro do xHarbour.

Se a DLL retornar e a leitura ou apresentação do resultado falhar no exemplo,
o XML fiscal é preservado em memória antes de ler `Result`. Use as opções de
visualização/gravação do último XML para recuperar o retorno, sem repetir a
abertura. O XML de autenticação continua sem ser exibido ou preservado. Para
compartilhar um diagnóstico, envie somente as linhas `Etapa` e `Codigos locais`;
não encaminhe o XML, a URL assinada, as credenciais ou o token.

## Retomada e XMLs

Guarde em armazenamento privado da aplicação o **XML fiscal**, o tíquete, a
base e a família antes de abrir outra solicitação ou fechar o submenu. O exemplo
mantém apenas o último XML fiscal em memória. Abrir outra consulta pode consumir
limites da API e avançar o fluxo incremental; use o tíquete existente para retomar.

Ao reabrir o aplicativo, informe o contexto original manualmente. Alterar base,
família ou tíquete limpa o link e a expiração anteriores. Para retomar diretamente
o download, preencha o contexto antes de colar a URL assinada. O endereço pode
ser longo e conter parâmetros sensíveis: preserve toda a query, sem recodificá-la.
Essa entrada usa um leitor com string dinâmica, sem o limite de 255 caracteres
do comando `ACCEPT`. A tela mostra o trecho final enquanto você digita, mas mantém
o endereço completo em memória. Backspace apaga o último caractere; Enter confirma
e Esc cancela a edição sem substituir o contexto anterior.

`urlAssinadaExpiraEm` é opcional no pedido de download. Quando o retorno do link
a informar, copie o texto completo, incluindo frações de segundo e fuso. Não
invente uma data. Se o link expirou, consulte outro link para o mesmo tíquete,
sem abrir outra consulta fiscal apenas para isso.

**Salvar último XML fiscal** pede um caminho e grava em UTF-8, sem sobrescrever
um arquivo já existente. O XML de autenticação não fica disponível para salvar.
O retorno do link contém uma URL sensível e o arquivo pode conter dados fiscais:
não os publique ou inclua no Git. A lista `apuracao` pode estar vazia em um retorno
válido de consulta incremental; isso não comprova ausência de histórico fiscal.

As coleções COM usam os métodos `Get...Count()` e `Get...(indice)`, com índice
inicial zero. Por exemplo, após conferir que o download de créditos retornou um
arquivo sem erro local:

```harbour
oArquivo := oServico:Result:ArquivoCreditos
If ValType(oArquivo) == "O"
   For nI := 0 To oArquivo:GetApuracaoCount() - 1
      oPeriodo := oArquivo:GetApuracao(nI)
      ? oPeriodo:Pa
   Next
Endif
```

## Compilação

O manifesto completo utilizado pelo xHarbour Builder é `menu.exe.xbp`. No
diretório deste exemplo, compile sem abrir o aplicativo:

```powershell
& 'C:\xHB\Bin\xBuild.exe' menu.exe.xbp -Link -All
```

Os BATs de compilação existentes abrem `menu.exe` depois do build. Não os use
como teste automatizado. Os sete módulos novos também foram incluídos em
`menu.hbp` e `menu.bc`. Esses dois manifests antigos já possuíam módulos
ausentes e uma lista incompleta frente ao menu atual; sua atualização integral
continua separada deste exemplo. Os novos fontes usam ASCII para evitar problemas
de codepage com os compiladores antigos.

Os testes em `Testes` usam dados sintéticos e objetos simulados. Eles não
comprovam credenciais, habilitação ou disponibilidade real da Receita e não
registram DLLs no Windows.

Para compilar e executar somente os testes offline, no diretório deste exemplo:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Testes\Testar-AACBSOffline.ps1
```

O runner compila os mesmos sete fontes com fábricas COM, exibição e `OleError` substituídos
na compilação, confere a substituição antes de executar e grava os artefatos em
`.local`, ignorado pelo Git. Não executa `Menu.prg` nem os BATs existentes.

Validação desta entrega: menu completo compilado e linkado pelo xHarbour Builder
1.2.1 (108 objetos), e runner offline com 129 verificações aprovadas, sem falhas.
Os seis modelos e serviços também foram criados pelo COM de 32 bits instalado,
com serialização de XMLs sintéticos, sem chamar `Executar` e sem alterar registros
do Windows. Essas verificações não fazem chamadas à Receita.

As regressões cobrem falhas na configuração, no modelo, na criação do serviço,
no despacho COM e na leitura/apresentação local. Conferem que não há repetição,
que o HRESULT negativo mantém o valor integral, que os campos arbitrários do
erro não aparecem no diagnóstico e que a falha de autenticação não preserva
XML com token. A preservação do XML fiscal é testada com execução simulada.

A regressão da entrada manual usa o mesmo leitor da tela, com uma URL sintética
de 612 caracteres enviada por `Keyboard` e recebida por `Inkey` real. Confere
igualdade integral, escapes e parâmetros repetidos até o download simulado,
além de Backspace após 255 caracteres, Enter vazio e cancelamento por Esc.

Pagamentos, recolhimentos e DARFs RAD/PCONT permanecem fora deste exemplo,
conforme as pendências de comprovação real do plano AACBS. O AACBS não inclui
conversão TXT, FTP ou impressão UniDANFE.
