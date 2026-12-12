# AACBS no exemplo xHarbour

Este projeto usa um menu de console com `AChoice`. Execute o exemplo e escolha
**AACBS - Apuracao Assistida da CBS** no menu principal. O submenu segue esse
mesmo padrão, com uma opção por serviço e sem alterar as outras demonstrações.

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

Use a opção **Selecionar ambiente** no submenu; o cabeçalho mostra a seleção atual.

## Pré-requisitos

- Windows e a instalação **INTEROP/COM** da Unimake.DFe com suporte a AACBS,
  registrada para a arquitetura do executável. O Builder deste projeto gera
  executável de 32 bits. Instalar somente o pacote NuGet da versão .NET não
  registra os ProgIDs usados por `CreateObject`.
- Versão da DLL que aceite NI de oito ou 14 dígitos nos arquivos de pagamentos
  e recolhimentos, com as dependências correspondentes.
- Client ID e Client Secret habilitados para as operações escolhidas no ambiente selecionado.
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

O instalador INTEROP com `System.Text.Json` 8.0.6 fornece `System.Memory.dll`
para o parser JSON. O diagnóstico usa o resolvedor de assemblies da própria
DLL para carregar a versão de `System.Memory` distribuída com a instalação.
Se o teste apontar uma dependência ausente, a falha está no carregamento local
da instalação.

Antes de repetir uma operação fiscal, execute este diagnóstico **offline** a
partir desta pasta:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Testes\Testar-AACBSDependenciasCOM.ps1
```

Por padrão, o script localiza a DLL pelo registro COM de 32 bits. Use
`-DiretorioInstalacao` para testar os arquivos de uma instalação ou compilação
sem consultar o registro. O teste processa JSON sintético em um processo novo
do Windows PowerShell de 32 bits, sem chamar serviços, ler credenciais ou
alterar a instalação. Em caso de dependência ausente, repare o INTEROP com os
arquivos da mesma compilação e reinicie o exemplo.

Para reproduzir preventivamente a ausência observada e validar o conjunto
completo do build, use:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Testes\Testar-AACBSDependenciasCOM.ps1 -DiretorioInstalacao "C:\projetos\github\Unimake.DFe\source\Unimake.DFe\Compilacao\INTEROP_Release\netstandard2.0" -TestarRegressao
```

A regressão valida primeiro o diretório completo. Em seguida, testa uma cópia
sem `System.Memory.dll` e confirma que o script identifica o assembly ausente.
Por fim, restaura `System.Memory.dll` na cópia e confirma que o parser volta a
funcionar. Cada cenário roda em um processo separado. A cópia e o log ficam em
`.local/aacbs-exemplos/dependencias-com`, sem alterar o diretório original.

## Organização dos fontes

| Arquivo | Finalidade |
| --- | --- |
| `AACBSExemplos.prg` | Submenu, entrada de dados, configuração, contexto em memória, exibição e gravação explícita de XML. |
| `AACBS.ch` | Posições do contexto em memória, compartilhadas pelos exemplos. |
| `AACBSAutenticar.prg` | Diagnóstico opcional de autenticação. Não exibe nem grava o token. |
| `AACBSConsultarDebitos.prg` | Abre a solicitação de débitos e recebe o tíquete. |
| `AACBSConsultarCreditos.prg` | Abre a solicitação de créditos e recebe o tíquete. |
| `AACBSConsultarPagamentos.prg` | Abre a consulta de pagamentos e recebe o tíquete. |
| `AACBSConsultarRecolhimentos.prg` | Abre a consulta de recolhimentos e recebe o tíquete. |
| `AACBSGerarDarfAdquirente.prg` | Abre a solicitação de DARF do adquirente (RAD) e recebe tíquete/TEA. |
| `AACBSGerarDarfContribuinte.prg` | Abre a solicitação de DARF do contribuinte (PCONT) e recebe tíquete/TEA. |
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
   **oito dígitos**, incluindo zeros iniciais, e a família conforme a tabela
   abaixo. Para uma abertura nova, deixe tíquete e link vazios. A tela
   não chama a API ao receber os dados e não reduz um CNPJ de 14 para oito dígitos.
3. Escolha **Solicitar débitos**, **Solicitar créditos**, **Solicitar pagamentos**,
   **Solicitar recolhimentos**, **Solicitar DARF RAD (adquirente)** ou
   **Solicitar DARF PCONT (contribuinte)**. Para DARF,
   informe os dados e confirme explicitamente a abertura; a opção inicial é
   **Não**. As aberturas são assíncronas: um retorno HTTP 201 entrega tíquete e
   estimativa de atendimento (TEA). O DARF final será obtido nas etapas seguintes.
   Ao abrir pagamentos ou recolhimentos, o exemplo limpa tíquete, URL, expiração
   e XML anteriores. O novo tíquete fica associado à base e à família do pedido.
   Para acompanhar um pedido existente, use o tíquete que ele retornou.
4. Escolha **Consultar situação** com o mesmo tíquete. Se o processamento ainda
   estiver pendente, aguarde antes de fazer uma nova consulta. O exemplo não
   executa polling ou repetição automática.
5. Quando a situação for `CONCLUIDA`, escolha **Consultar link e expiração**.
   A URL e a expiração são copiadas integralmente para o contexto do download.
6. Escolha **Baixar arquivo** com a mesma base, família e tíquete de origem.
   A DLL devolve `retBaixarArquivoRetorno` com o arquivo da família informada.
   Esse serviço usa a URL assinada e não recebe Client ID, Client Secret, Bearer
   ou certificado na configuração do download.

| Família COM | Operação de origem | Arquivo após o download |
| --- | --- | --- |
| `1` | Débitos | `retArquivoDebitos` / `ArquivoDebitos` |
| `2` | Créditos | `retArquivoCreditos` / `ArquivoCreditos` |
| `3` | Pagamentos | `retArquivoPagamentos` / `ArquivoPagamentos` |
| `4` | Recolhimentos | `retArquivoRecolhimentos` / `ArquivoRecolhimentos` |
| `5` | RAD: DARF do adquirente | `retArquivoDarfAdquirente` / `ArquivoDarfAdquirente` |
| `6` | PCONT: DARF do contribuinte | `retArquivoDarfContribuinte` / `ArquivoDarfContribuinte` |

Guarde a família COM e a base no contexto original. Situação e link enviam
somente o tíquete; o download envia base, família e tíquete. Cada escolha do
operador executa uma etapa; o menu
não faz polling, retentativas nem encadeia novas requisições automaticamente.
O `ni` no XML de pagamentos e recolhimentos pode ter oito ou 14 dígitos. O
exemplo preserva esse texto integralmente, com os zeros iniciais. O `cnpj`
do pedido de abertura e do contexto de download usa oito dígitos.

### Dados para RAD e PCONT

RAD recebe de **1 a 99 chaves de DFe**, cada uma com exatamente 44 caracteres,
distintas e na ordem informada. A opção de pagamento é única para toda a
solicitação: `PAGAMENTO_TOTAL` ou `PAGAMENTO_PARCIAL`. Em pagamento parcial,
informe um valor para cada chave, mantendo a mesma ordem: o primeiro valor
pertence à primeira chave, e assim por diante. Em pagamento total, os valores
parciais são omitidos. Não ordene chaves e valores de forma independente nem
misture opções de pagamento na mesma solicitação.

PCONT recebe o período de apuração no formato **MM/AAAA**, como `01/2026`, e a
opção `PAGAMENTO_TOTAL` ou `PAGAMENTO_PARCIAL`. Somente em pagamento parcial
informe o valor do DARF parcial; em pagamento total, esse campo é omitido. Em
ambas as operações, o CNPJ continua sendo a base de oito dígitos.

Os valores monetários são textos com ponto decimal e até duas casas, por
exemplo `10.25` ou `9007199254740993.01`, sem separador de milhares, vírgula,
sinal ou notação exponencial. Preserve o texto até a DLL: RAD usa
`AddValorDarfParcial(cValor)` e PCONT usa `ValorDarfParcialField := cValor`.
Não aplique `VAL()` nem passe por `double`, para não arredondar valores grandes.
O menu valida esses dados antes de criar objetos COM ou abrir a solicitação.
Os valores podem ser zero, têm até 16 dígitos inteiros significativos e até
duas casas decimais textuais. A tela rejeita casas adicionais mesmo se forem
zeros; a DLL valida o valor decimal. A confirmação mostra todos os parâmetros,
pagina lotes RAD a cada cinco chaves e aceita somente `S` ou `s` no final.
Enter, `N`, Esc ou outra tecla cancelam sem limpar o contexto da solicitação
anterior. Depois da confirmação, o exemplo limpa tíquete, URL, expiração e
XML anteriores antes de tentar a abertura. Uma tentativa inconclusiva precisa
ser reconciliada; o tíquete de outro pedido não comprova seu resultado.

Nos testes e em demonstrações locais, use apenas bases, chaves e valores
sintéticos. A compilação e o runner offline não demonstram habilitação real
para emitir DARF no ambiente selecionado.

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
Para RAD e PCONT, a abertura também pode criar outra solicitação de DARF.
Retome pelo tíquete, sem emitir novamente para recuperar um retorno perdido.

As posições `1` a `8` de `AACBS.ch` foram preservadas. O contexto dos exemplos
usa estas posições adicionais, compartilhadas pelos módulos:

| Posição | Constante | Conteúdo |
| --- | --- | --- |
| `9` | `AACBS_CHAVES` | Array das chaves RAD, na ordem informada. |
| `10` | `AACBS_VALORES_PARCIAIS` | Array dos valores RAD como textos, alinhados às chaves. |
| `11` | `AACBS_OPCAO_PAGAMENTO` | Texto `PAGAMENTO_TOTAL` ou `PAGAMENTO_PARCIAL`. |
| `12` | `AACBS_PA` | Período PCONT no formato `MM/AAAA`. |
| `13` | `AACBS_VALOR_PARCIAL` | Valor PCONT como texto; omitido do envio no pagamento total. |
| `14` | `AACBS_AMBIENTE` | Ambiente do pedido: 1 Produção; 2 Produção Restrita (Piloto). |

Crie o array por `AACBSNovoContexto()`. Para selecionar o ambiente sem o menu,
use `AACBSDefinirAmbiente(aContexto, nAmbiente)` antes de informar o tíquete;
a função valida 1/2 e limpa o contexto remoto quando a seleção muda.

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
diretório deste exemplo, compile e linke em uma cópia isolada, sem abrir o menu:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Compilar-AACBSMenu.ps1
```

O script usa `C:\xHB\Bin\xBuild.exe` com `-Link -All`. Copia os PRGs do manifesto,
os includes locais, o projeto e o perfil de compilação para
`.local/aacbs-exemplos/menu-xharbour/<execução>`, ignorado pelo Git. O projeto
copiado recebe `LAUTORUN = .F.`, o perfil `CINI` e as pastas de saída locais.
Os fontes, manifests e executáveis existentes na pasta de exemplos permanecem
preservados. Outro diretório do compilador pode ser indicado em
`-XHarbourRoot`, sem editar o perfil versionado. O script apenas compila/linka;
não executa `menu.exe` nem instancia objetos COM.

Os BATs de compilação existentes abrem `menu.exe` depois do build. Para a
compilação isolada, use o script acima. Os onze módulos AACBS estão em
`menu.exe.xbp` e `menu.hbp`. O `menu.hbp` mantém uma lista histórica incompleta
frente ao menu atual, inclusive referências a módulos ausentes; use o XBP para
compilar o menu completo. O `menu.bc` histórico não foi adaptado para RAD/PCONT.
Os fontes AACBS usam ASCII para evitar problemas de codepage com os compiladores
antigos.

Os testes em `Testes` usam dados sintéticos e objetos simulados. Eles não
comprovam credenciais, habilitação ou disponibilidade real da Receita e não
registram DLLs no Windows.

Para compilar e executar somente os testes offline, no diretório deste exemplo:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\Testes\Testar-AACBSOffline.ps1
```

O runner compila os mesmos onze fontes AACBS com fábricas COM, exibição e
`OleError` substituídos na compilação, confere a substituição antes de executar
e grava os artefatos em `.local`, ignorado pelo Git. Não executa `Menu.prg` nem
os BATs existentes.

As regressões cobrem falhas na configuração, no modelo, na criação do serviço,
no despacho COM e na leitura/apresentação local. Conferem que não há repetição,
que o HRESULT negativo mantém o valor integral, que os campos arbitrários do
erro não aparecem no diagnóstico e que a falha de autenticação não preserva
XML com token. A preservação do XML fiscal é testada com execução simulada.

A regressão da entrada manual usa o mesmo leitor da tela, com uma URL sintética
de 612 caracteres enviada por `Keyboard` e recebida por `Inkey` real. Confere
igualdade integral, escapes e parâmetros repetidos até o download simulado,
além de Backspace após 255 caracteres, Enter vazio e cancelamento por Esc.

Os testes de pagamentos e recolhimentos executam abertura, situação, link e
download em chamadas simuladas separadas. A regressão confere o CNPJ base com
zeros iniciais no pedido e o XML integral com NI de oito e 14 dígitos.

### Validação desta adaptação — 09/12/2026

- Compilação/link do menu completo pelo XBP, incluindo os nove módulos AACBS,
  em cópia isolada; o menu não foi executado. Artefatos em
  `.local/aacbs-exemplos/menu-xharbour/88f769097ff24015b3fdb5c57eb13bdd`.
- Harness xHarbour x86: **807 verificações, zero falhas**. Foram compilados os
  nove módulos AACBS e o teste, com auditoria dos dez arquivos pré-processados
  para conferir a substituição de COM, exibição e `OleError` por mocks.
- Cobertura: RAD e PCONT total/parcial, decimais como texto, zero e limite
  monetário, ordem das listas, 1/99/100 chaves, entradas inválidas, cancelamento
  inicial e durante a revisão paginada, preservação do contexto ao cancelar,
  HRESULT de preenchimento/execução, erros XML e etapas separadas de situação,
  link e download nas famílias 1/2/5/6. A URL longa e a expiração permanecem
  integrais, e o download não recebe credenciais.
- Resultado em
  `.local/aacbs-exemplos/testes-xharbour/8faa937392324a9fac9862bbe9dd31dd/resultado.log`,
  SHA-256 `5CD06C1D583DC5D78822836765CB9F7934A8F17AE819F8086C4A0E097DF29AAE`.

Esses artefatos locais são ignorados pelo Git. A validação não leu credenciais,
não criou objetos fiscais COM reais e não chamou a Receita ou emitiu DARF.
