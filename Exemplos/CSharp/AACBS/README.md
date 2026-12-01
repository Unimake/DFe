# AACBS no exemplo C#

Abra `Exemplos/CSharp/TreinamentoDLL.sln` no Visual Studio com o workload de
desenvolvimento desktop .NET e o targeting pack do .NET Framework 4.8. Restaure
os pacotes, compile e selecione a aba **AACBS** na tela principal.

O exemplo usa o pacote NuGet `Unimake.DFe`, sem referência ao projeto fonte da
DLL. A versão local usada nesta entrega é `20261201.1220.12`, disponível no feed
`C:\projetos\NuGetOffline`. Depois da publicação de uma versão oficial que contenha
o AACBS, atualize o pacote pelo NuGet e confira os HintPaths de
`Unimake.Business.DFe.dll` e `GeradorCIOTShared.dll`. Não versione a referência a
uma versão que exista somente no feed local e não versione a pasta `packages`.

Os exemplos de uso da DLL estão em `AACBS/ExemploAACBS.cs`. Os eventos dos botões
estão em `FormTestes.AACBS.cs`; o layout permanece em `FormTestes.Designer.cs`.
O arquivo de exemplos não depende de WinForms e pode orientar a integração de
outros aplicativos C#.

## Configuração e operações

O ambiente desta entrega é **Produção Beta**, correspondente a
`TipoAmbiente.Producao` na DLL. As credenciais precisam estar habilitadas para
as operações escolhidas. Digite Client ID e Client Secret na própria aba; eles
ficam apenas na memória do processo e não são gravados em configuração. Não
inclua credenciais no código, nos XMLs de exemplo ou no Git. O consumo da API
usa OAuth, sem carregar certificado digital no exemplo. O acesso configurado
é direto (`HasProxy = false`); aplicações com proxy devem usar as propriedades
de `Configuracao` da DLL conforme sua infraestrutura.

| Botão | Serviço da DLL | O que a chamada devolve |
| --- | --- | --- |
| Autenticar | `Servicos.AACBS.Autenticar` | Diagnóstico opcional: HTTP, código OAuth sanitizado e indicação de token utilizável. O token não é exibido nem salvo. |
| 1. Solicitar débitos | `Servicos.AACBS.ConsultarDebitos` | Tíquete e estimativa de atendimento; não contém o arquivo de débitos. |
| 1. Solicitar créditos | `Servicos.AACBS.ConsultarCreditos` | Tíquete e estimativa de atendimento; não contém o arquivo de créditos. |
| 2. Consultar situação | `Servicos.AACBS.ConsultarSituacaoSolicitacao` | Situação do processamento do tíquete. |
| 3. Consultar link e expiração | `Servicos.AACBS.ConsultarLinkDownload` | URL assinada e, quando informada, sua expiração. |
| 4. Baixar arquivo de retorno | `Servicos.AACBS.BaixarArquivoRetorno` | Arquivo convertido pela DLL em `retBaixarArquivoRetorno`, contendo `retArquivoDebitos` ou `retArquivoCreditos`. |

Os números nos botões identificam as operações disponíveis. Escolha débitos
**ou** créditos para abrir uma solicitação, conforme o fluxo desejado.
Não é necessário clicar em Autenticar antes das consultas: a DLL obtém e
reutiliza o token quando necessário. Cada clique executa somente a operação
escolhida, sem repetição automática, polling ou encadeamento de chamadas.
Abrir outra solicitação pode consumir limites da API e avançar a consulta
incremental. As chamadas reais ocorrem apenas ao clicar nos respectivos botões.

## Como percorrer o fluxo

1. Informe as credenciais e o CNPJ **base da matriz com exatamente oito dígitos**,
   como string, preservando zeros iniciais. Não use o CNPJ completo de 14 dígitos.
2. Abra débitos ou créditos. Em caso de sucesso, a tela preenche o tíquete e a
   família e limpa o link anterior. Guarde o XML de abertura, o CNPJ base e a
   família antes de iniciar outra solicitação ou fechar a tela.
3. Consulte a situação com o mesmo tíquete. Quando ainda estiver pendente,
   aguarde antes de consultar novamente. O exemplo não faz essa espera sozinho.
4. Com a situação `CONCLUIDA`, consulte o link. A tela copia a URL assinada
   completa e a expiração para os campos do download.
5. Baixe o arquivo mantendo o tíquete, o CNPJ base e a família da solicitação
   original. Para retomar após reabrir o aplicativo, preencha manualmente esse
   contexto a partir dos registros guardados. Não misture dados de solicitações.

Alterar a base, o tíquete ou a família na tela limpa o link e sua expiração para
evitar reutilizar a URL de outra solicitação. Preencha o contexto antes do link.

`urlAssinadaExpiraEm` é opcional no pedido de download. Se o retorno do link a
informou, copie-a integralmente, incluindo frações e fuso. Não invente uma data
nem altere a query da URL assinada. Se a URL expirou, consulte um novo link para
o mesmo tíquete; não abra outra consulta fiscal apenas para renovar o link.
O download usa a URL assinada, sem Client ID, Client Secret, Bearer ou certificado
enviados ao armazenamento. Por isso, o botão de download não exige preencher as
credenciais.

Uma lista `apuracao` vazia pode ser um retorno válido: as consultas são
incrementais e não representam necessariamente o histórico completo do
contribuinte. Confira os erros de negócio no próprio XML, além do HTTP.
A tela permite salvar o XML fiscal retornado, sem o cabeçalho informativo
adicionado à visualização. O XML do link contém uma URL sensível e os arquivos
podem conter dados fiscais; guarde-os em local privado. O exemplo não salva o
XML de autenticação.

## Tratamento de falhas de autenticação

Na autenticação auxiliar, a DLL expõe o tipo público
`Unimake.Business.DFe.Servicos.AACBS.AACBSAutenticacaoException`.
Use suas propriedades sem interpretar a mensagem:

```csharp
try
{
    // Configuracao e pedido preenchidos com dados obtidos pela aplicação.
    using (var servico = new Unimake.Business.DFe.Servicos.AACBS.ConsultarCreditos(pedido, configuracao))
    {
        servico.Executar();
        var retorno = servico.Result;
    }
}
catch (Unimake.Business.DFe.Servicos.AACBS.AACBSAutenticacaoException ex)
{
    var httpOAuth = (int)ex.HttpStatusCode;
    var codigoOAuth = ex.CodigoOAuth; // Pode ser null para código desconhecido.
    // Informe somente esses valores. Não registre credenciais ou respostas brutas.
}
```

Esse HTTP pertence ao emissor OAuth; não o atribua à operação fiscal que ainda
não foi enviada. Erros fiscais válidos continuam disponíveis no retorno XML.
Ao testar autenticação com token ainda em cache, a tela informa que não houve
chamada HTTP; o valor zero da propriedade não é um status recebido do servidor.
Falhas técnicas recebem uma mensagem fixa na tela, sem `Exception.ToString()`,
token, descrição OAuth remota ou URL assinada no diagnóstico.

Pagamentos, recolhimentos e emissão de DARF RAD/PCONT permanecem fora deste
exemplo, conforme as pendências reais registradas no plano AACBS. Não há TXT,
FTP ou impressão UniDANFE no fluxo AACBS.

## Validação offline

Os testes de `ExemploCSharpAACBSTest` compilam o mesmo `ExemploAACBS.cs` por link
no projeto de testes e usam exclusivamente transporte simulado e dados
sintéticos. Cobrem os ciclos de débitos/créditos, erros OAuth e fiscais,
retornos vazios, expiração opcional e download sem credenciais.
Não é preciso informar credenciais reais para compilar ou executar esses testes.
