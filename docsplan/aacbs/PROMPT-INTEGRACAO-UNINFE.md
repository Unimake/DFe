# Prompt para implementar AACBS no UniNFe

**Nota de 12/12/2026:** este prompt é documentação para outro repositório; não foi executado no incremento PRR deste checkout. A seleção atual de ambientes e a tarefa futura do consumidor estão em [PENDENCIA-PRR-UNINFE.md](PENDENCIA-PRR-UNINFE.md). A pausa de testes reais continua vigente.

Implemente a integração AACBS (Apuração Assistida da CBS) no UniNFe legado, de ponta a ponta: aba independente na configuração de qualquer empresa, persistência, processamento por arquivos, cinco tarefas, retorno ao ERP, erros, exemplos, documentação e testes offline. Execute o trabalho; não entregue somente um plano ou cinco classes sem integração.

Repositório de implementação: `C:\projetos\github\UniNFe`.
Solução: `C:\projetos\github\UniNFe\source\uninfe.sln`.
Novas tarefas: `C:\projetos\github\UniNFe\source\NFe.Service\AACBS`.

Leia primeiro o AGENTS.md do UniNFe e as instruções aplicáveis aos diretórios envolvidos. Preserve alterações externas e os formatos/encodings dos arquivos existentes. Não implemente no PRO e não reabra o plano de desenvolvimento da DLL.

Decisões explícitas do solicitante para AACBS: **somente XML; sem conversão de TXT; sem FTP; sem impressão ou integração com UniDANFE**. Essas exclusões valem para UI, configuração, tarefas, retorno, erro, testes e execução em background, mesmo que opções genéricas estejam habilitadas. Não criar opções para habilitar esses recursos em AACBS. Preserve-os para os outros documentos.

Revisão de arquitetura solicitada pelo usuário: **AACBS é uma integração transversal, como eBoleto e uMessenger, disponível em qualquer TipoAplicativo válido já configurado. Não criar TipoAplicativo.AACBS ou cadastro separado de empresa. Criar uma aba AACBS própria e não expor autenticação por XML ao ERP.** As restrições acima dizem respeito às operações AACBS; não remover as funcionalidades do tipo principal da empresa.

## 1. Escopo exato

Implemente no UniNFe SOMENTE estas cinco operações da DLL por XML, cada uma com sua tarefa concreta derivada de TaskAbst:

| Tarefa nova no UniNFe | Classe em Unimake.Business.DFe.Servicos.AACBS | Função |
|---|---|---|
| TaskAACBSConsultarDebitos | ConsultarDebitos | Abrir solicitação de débitos; devolver tíquete e estimativa, sem esperar os dados finais |
| TaskAACBSConsultarCreditos | ConsultarCreditos | Abrir solicitação de créditos; devolver tíquete e estimativa, sem esperar os dados finais |
| TaskAACBSConsultarSituacaoSolicitacao | ConsultarSituacaoSolicitacao | Consultar uma vez o andamento de um tíquete |
| TaskAACBSConsultarLinkDownload | ConsultarLinkDownload | Obter a URL assinada de uma solicitação concluída |
| TaskAACBSBaixarArquivoRetorno | BaixarArquivoRetorno | Baixar o resultado e devolver o XML fiscal convertido/validado pela DLL |

Não disponibilize ConsultarPagamentos, ConsultarRecolhimentos, GerarDarfAdquirente (RAD) ou GerarDarfContribuinte (PCONT). Não criar enums de despacho, tarefas, exemplos executáveis, botões ou chamadas para essas operações. Elas existem na DLL, mas ficaram sem validação real concluída e estão fora desta integração.

Autenticar permanece um serviço auxiliar interno da DLL, mas **não será serviço por arquivo no UniNFe**. Não criar TaskAACBSAutenticar, enum de operação ERP, sufixo de envio/retorno/erro, XML de exemplo ou botão de autenticação explícita. As quatro consultas obtêm/reutilizam OAuth internamente, usando a aba AACBS da empresa e o cache da DLL; BaixarArquivoRetorno usa diretamente a URL assinada, sem obter token. Os cinco comandos exigem habilitação e contexto da empresa. Não entregar token ao ERP. Pedidos antigos/propostos de autenticação devem ser rejeitados localmente antes de obter token, sem serem interpretados como outro serviço.

BaixarArquivoRetorno aceita quatro famílias na DLL. Neste consumidor, aceite somente DEBITOS e CREDITOS; rejeite PAGAMENTOS/RECOLHIMENTOS antes de executar o serviço. Situação e link são serviços genéricos que recebem somente tíquete: preserve seus XMLs originais, sem inventar campos de família ou CNPJ. O ERP deve continuar usando o tíquete no contexto correto da empresa/credencial/ambiente; não deduza esse contexto do texto do tíquete.

O plano da DLL foi encerrado com ressalvas: débitos reais com arquivo vazio; créditos reais com dois períodos/27 créditos conferidos; pagamentos/recolhimentos HTTP 404 e DARFs reais adiados. Não afirme cobertura real adicional por causa dos testes desta integração.

## 2. Fontes locais e responsabilidade da DLL

Use os fontes a seguir como referência de contrato, sem criar ProjectReference para o checkout:

- Biblioteca: `C:\projetos\github\Unimake.DFe\source\.NET Standard\Unimake.Business.DFe`.
- Serviços: subpasta `Servicos\AACBS`.
- Modelos XML: subpasta `Xml\AACBS`.
- XSDs embutidos: subpasta `Xml\Schemas\AACBS`.
- Resolução: `Xml\Validar\ValidarConfig.xml`, `ValidarEstruturaXML.cs` e `Validator\AACBS\AACBSValidator.cs`.
- Guia: `C:\projetos\github\Unimake.DFe\docsplan\aacbs\uso\README.md`.
- Exemplos: `C:\projetos\github\Unimake.DFe\docsplan\aacbs\uso\exemplos`.
- Contratos: `C:\projetos\github\Unimake.DFe\docsplan\aacbs\contratos`.
- Limitações/retomada: `FECHAMENTO-2026-11-30.md` e `ENCERRAMENTO-TECNICO.md` nessa pasta aacbs.

Namespace dos modelos: `Unimake.Business.DFe.Xml.AACBS`.
Namespace XML: `http://www.unimake.com.br/dfe/aacbs`.
Versão do XML Unimake: `1.00`; não confundir com a versão HTTP da API.

UniNFe recebe e devolve XML. A DLL já faz OAuth, HTTP, JSON, parsing, validação e conversão XML. Não reimplemente essas camadas, não monte JSON, não crie HttpClient/rotas CBS e não copie XSDs para manter um catálogo paralelo. Use os recursos do pacote instalado e os serviços públicos da DLL.

No início desta análise, o UniNFe referenciava Unimake.DFe `20261127.1731.10`; o XML de documentação restaurado desse pacote já contém os cinco serviços e a autenticação auxiliar. Há alterações externas nas referências de pacotes no checkout; não sobrescrevê-las. Reconfira a versão efetivamente restaurada e os recursos antes de começar. Preserve a versão se atender ao contrato; a existência do código no repositório irmão não comprova qual DLL o consumidor carrega.

## 3. Referências e pontos de integração no UniNFe

Analise NFCom e NFGas como padrões de organização de tarefas e ligação com o aplicativo:

- `source\NFe.Service\NFCom\TaskConsultaStatusNFCom.cs` e demais tarefas de NFCom.
- `source\NFe.Service\NFGas\TaskConsultaStatusNFGas.cs` e demais tarefas de NFGas.

AACBS usa OAuth sem certificado, não emite documento fiscal com autorização SEFAZ. Não copie PedSta, cStat, protocolo, assinatura, chave de acesso, DANFE, contingência, lote ou rotinas de impressão/distribuição desses modelos.

Para a disponibilidade em qualquer tipo de empresa, use como referências adicionais reais `source\NFe.Service\eBoleto\TaskBoletoRegistrar.cs`, `source\NFe.Service\uMessenger\TaskUMessenger.cs` e o despacho dessas integrações em Processar. Para a UI, examine `source\NFe.UI\Formularios\userConfiguracao_Integracoes.cs`: criação da aba, Populate, Validar, changeEvent, proteção durante carregamento e ligação em userConfiguracoes. Faça uma aba AACBS separada, seguindo esse ciclo, sem misturar credenciais AACBS com as de eBank/uMessenger. Não copiar o async void, a passagem de X509, a alteração do XML de retorno ou efeitos FTP/TXT dessas tarefas; use-as como referência de coexistência, não de contrato AACBS.

Faça uma busca de referências NFCom/NFGas nos projetos afetados para completar o inventário, mas não replique indiscriminadamente todos os seus ramos. Em especial, examine e ajuste os pontos necessários em:

| Arquivo/componente | Pontos a integrar |
|---|---|
| NFe.Components/Enums.cs | Somente os cinco Servicos de operação; preservar valores existentes e não criar TipoAplicativo.AACBS |
| NFe.Components/Propriedade.cs | TipoEnvio, ListaExtensoes/Extensao e retornos XML/ERR das cinco operações |
| NFe.Service/Processar.cs | ProcessaArquivo, DefinirTipoServico, ValidarExtensao, GravaErroERP, catches externos, DeveCarregarPin e EnviarArquivo |
| NFe.Service/TaskAbst.cs | Contrato da tarefa, NomeArquivoXML, Servico, empresa da thread, ConteudoXML e retorno |
| NFe.Service/GerarXML.cs | XmlRetorno, TXTRetorno e XmlParaFTP; observar os efeitos colaterais antes de reutilizar |
| NFe.Service/TFunctions.cs | GravarArqErroServico e encaminhamentos/logs; garantir erro ERP sanitizado |
| NFe.Settings/Empresa.cs | Configurações AACBS adicionais a qualquer empresa; carga/salvamento/clone, sem mudar seu Servico, certificado ou pastas principais |
| NFe.Settings/Empresas.cs | Carregamento, identidade CNPJ+Serviço e FindEmpresaByThread |
| NFe.Settings/ConfiguracaoApp.cs | ValidarConfig adicional de AACBS, AplicarConfiguracaoProxy e preservação do cadastro/reconfiguração existente |
| NFe.UI/Formularios/FormNova.cs e NFe.UI/uninfeDummy.cs | Preservar o cadastro e as listas de TipoAplicativo existentes; não adicionar opção AACBS |
| NFe.UI/Formularios/userConfiguracoes.cs | ConfigurarAbas, cópia/carga dos dados, DadosMudaramDaEmpresa, validação e salvamento |
| NFe.UI/Formularios/userConfiguracao_Integracoes.cs | Referência de integração transversal em todos os tipos, com credenciais independentes |
| NFe.UI/Formularios/userConfiguracao_AACBS.cs, Designer e resx | Nova aba própria com Populate, Validar, changeEvent e estado de carregamento |
| NFe.UI/Formularios/userConfiguracao_diversos.cs e UserConfiguracaoPastas.cs | Preservar tipo principal e pastas; AACBS utiliza a estrutura operacional já configurada |
| NFe.Threadings | MonitoraPasta, FileSystemWatcher, ThreadControl e ThreadItem; conferir ingresso, Temp e gates A3 |
| UniNFe.Service/UniNFeService.cs | Preservar a inicialização e as regras de certificado do DFe principal; a dispensa vale somente para operações AACBS |
| NFe.Validate | Entrada genérica de validação XML, sem herdar identificação NFSe/certificado/assinatura |

Inclua novos arquivos nos .csproj clássicos. Não basta criá-los no diretório. Não migre projetos para SDK-style ou outro framework.

## 4. Contrato de arquivos a implementar

Adote para AACBS o padrão de pedido/retorno já usado no UniNFe: envio `-ped-...xml`, retorno `-ret-ped-...xml` e erro `-ret-ped-...err`. Confira os exemplos de ConsultaChavesNFCe e CIOTPedEve em NFe.Components/Propriedade.cs. Os sufixos AACBS abaixo são novos; antes de editar, confira se não há colisões. Mantenha os nomes antigos de outros serviços intactos.

Cada solicitação usa um identificador opaco e único escolhido pelo ERP, preservado no retorno. Não use token, tíquete, CNPJ ou URL como identificador/nome, pois nomes de arquivos aparecem em logs do monitor.

| Serviço | Sufixo de envio | Sufixo de retorno XML | Sufixo de erro |
|---|---|---|---|
| ConsultarDebitos | -ped-aacbs-consultar-debitos.xml | -ret-ped-aacbs-consultar-debitos.xml | -ret-ped-aacbs-consultar-debitos.err |
| ConsultarCreditos | -ped-aacbs-consultar-creditos.xml | -ret-ped-aacbs-consultar-creditos.xml | -ret-ped-aacbs-consultar-creditos.err |
| ConsultarSituacaoSolicitacao | -ped-aacbs-consultar-situacao-solicitacao.xml | -ret-ped-aacbs-consultar-situacao-solicitacao.xml | -ret-ped-aacbs-consultar-situacao-solicitacao.err |
| ConsultarLinkDownload | -ped-aacbs-consultar-link-download.xml | -ret-ped-aacbs-consultar-link-download.xml | -ret-ped-aacbs-consultar-link-download.err |
| BaixarArquivoRetorno | -ped-aacbs-baixar-arquivo.xml | -ret-ped-aacbs-baixar-arquivo.xml | -ret-ped-aacbs-baixar-arquivo.err |

Exemplo: `pedido-0001-ped-aacbs-consultar-debitos.xml` gera `pedido-0001-ret-ped-aacbs-consultar-debitos.xml` ou o .err correspondente na pasta Retorno da empresa. No download, `pedido-0004-ped-aacbs-baixar-arquivo.xml` gera `pedido-0004-ret-ped-aacbs-baixar-arquivo.xml` ou `pedido-0004-ret-ped-aacbs-baixar-arquivo.err`. O nome de arquivo usa somente `baixar-arquivo`; classe BaixarArquivoRetorno e raízes XML baixarArquivoRetorno/retBaixarArquivoRetorno continuam conforme a DLL.

Ao compor o retorno, retire somente o sufixo final de envio confirmado e acrescente o sufixo completo de retorno/erro da tabela, preservando todo o identificador. Não substitua a primeira ocorrência de -ped no nome e não acrescente -ret ao identificador. Functions.ExtrairNomeArq possui heurísticas genéricas que podem cortar trechos -ped/-env/-ret de um ID legítimo; não usar sem conferir. Teste IDs como erp-ped-001-env e um identificador terminado em hífen, preservando-os literalmente no nome do retorno.

Raízes de envio e retorno, respectivamente:

- consultarDebitos / retConsultarDebitos.
- consultarCreditos / retConsultarCreditos.
- consultarSituacaoSolicitacao / retConsultarSituacaoSolicitacao.
- consultarLinkDownload / retConsultarLinkDownload.
- baixarArquivoRetorno / retBaixarArquivoRetorno.

A saída de BaixarArquivoRetorno é o envelope retBaixarArquivoRetorno com o filho XML retArquivoDebitos ou retArquivoCreditos (propriedades C# ArquivoDebitos/ArquivoCreditos). Não o substitua por JSON, ZIP, PDF, base64, outro envelope ou retorno por item. Preserve o XML validado da DLL, inclusive NI 8/14 de débitos/créditos, zeros iniciais, decimais, datas/fuso, caracteres e opcionais.

Detecte pelo sufixo completo no nome-base, com comparação ordinal sem distinção de caixa, e confronte LocalName + NamespaceURI + versão. Suporte prefixos XML válidos. Raiz certa com namespace errado, sufixo trocado, raiz de retorno como envio e serviço excluído devem falhar antes de qualquer autenticação. Namespace AACBS não pode cair no dispatcher de outro DFe.

O sufixo -ret-ped-aacbs-* também termina em -ped-aacbs-*: não decida que é retorno somente pelo nome, pois o identificador ERP pode terminar em -ret. Use o sufixo para identificar o candidato e o QName para confirmar envio ou rejeitar raiz de retorno antes de OAuth. Teste `pedido-ret-ped-aacbs-baixar-arquivo.xml`: com raiz de envio, o ID é pedido-ret e a saída deve ser `pedido-ret-ret-ped-aacbs-baixar-arquivo.xml`; com raiz de retorno ou XML malformado, não execute a DLL.

Além dos cinco sufixos válidos, reconheça para rejeição local o namespace AACBS ou um sufixo final de operação no formato -ped-aacbs-*, inclusive pedidos de autenticação e variantes TXT. Não procure esse marcador no caminho inteiro ou em qualquer trecho do identificador ERP. Para operação conhecida, use seu .err da tabela; para pedido AACBS desconhecido, use a rejeição sanitizada de arquivo não suportado já existente, sem inventar um sexto contrato de retorno. Os XMLs de retorno são apenas saída, mesmo contendo -ped-aacbs- no nome: raiz de retorno nunca pode disparar uma nova consulta.

A pasta da empresa continua recebendo seus pedidos normais de NFe/NFSe/CTe/eBoleto/uMessenger etc. Não bloquear esses comandos porque AACBS está habilitado. O bloqueio é por operação: pedido identificado como AACBS só pode usar a lista positiva dos cinco XMLs e não pode cair nos atalhos de FTP, impressão, conversão ou outro DFe. Um pedido não AACBS continua no despacho original, com as regras e recursos de seu tipo.

Processar.DefinirTipoServico possui heurísticas de IndexOf no caminho inteiro antes do parsing. Reconheça o contrato AACBS sem deixar o nome de uma pasta ou o identificador ERP selecionar uma operação genérica anterior. Para XML AACBS malformado com sufixo conhecido, inclusive arquivo de zero bytes, gere o .err da operação correta sem OAuth. FileSystemWatcher atualmente apenas registra e mantém arquivos vazios em Temp: ajuste o ingresso AACBS para alcançar a rejeição local, preservando os outros fluxos. A conferência sufixo/raiz deve funcionar também em produção, não só no ramo atual de homologação.

Não adicionar TXT para AACBS, de entrada ou retorno, e não implementar conversão no NFe.ConvertTxt. Um TXT com sufixo parecido deve falhar localmente, sem conversor de outro DFe ou chamadas remotas. Não mapear extensão EnvioTXT/RetornoTXT para AACBS nem criar layout TXT.

## 5. Execução por arquivo e continuidade do ERP

Uma entrada corresponde a UMA execução explícita do serviço correspondente. O fluxo é:

1. ERP envia ConsultarDebitos OU ConsultarCreditos.
2. UniNFe devolve imediatamente o XML de abertura; ERP guarda o tíquete.
3. ERP envia ConsultarSituacaoSolicitacao quando decidir acompanhar.
4. Se CONCLUIDA, ERP envia ConsultarLinkDownload.
5. ERP envia BaixarArquivoRetorno com URL, tíquete, base do CNPJ e família.

Não manter thread aguardando horas, dormir dentro da tarefa, criar polling, webhook, agendador ou encadear automaticamente chamadas. PENDENTE/EM_PROCESSAMENTO são respostas válidas dessa execução; não são motivo para reabrir a consulta. ERRO/EXPIRADA devem conservar os dados fiscais retornados.

Construtores das tarefas apenas identificam arquivo/operação. Faça leitura segura e execução dentro do tratamento de erros da tarefa. Use XML sem DTD/entidades externas e preserve whitespace. Evite passar por DOM/OuterXml que altere CR/CRLF ou texto significativo; prefira o construtor string da DLL com o texto original lido de modo compatível com a declaração XML.

Uma base AACBS pequena para configuração/retornos/erros comuns é aceitável; mantenha cinco tarefas concretas e não crie um framework genérico para todos os documentos.

Use Empresas.FindEmpresaByThread e a empresa dona da pasta, independentemente do TipoAplicativo; não procure outra empresa a partir do CNPJ do XML. Nas aberturas e no download, cnpj é uma STRING de oito dígitos. Confira-a com os oito iniciais do CNPJ da matriz configurado na aba AACBS daquela empresa, sem truncar silenciosamente um pedido de 14 dígitos. Não invente CNPJ no XML de situação ou link. O documento principal pode ter CPF/CEI/IE: isso não dispensa configurar um CNPJ válido e autorizado para AACBS na aba, nem autoriza converter o documento principal ou buscar credenciais de outro cadastro.

Delimite a submissão à PastaXmlEnvio da empresa dona do arquivo e ao Temp correspondente ao fluxo real, compartilhados com seus outros serviços. Não criar uma empresa ou conjunto de pastas AACBS separado. Confira caminhos completos normalizados e o diretório correto; não use teste de prefixo de texto inseguro. MonitoraPasta pode atribuir índice 0 a arquivos da Pasta Geral: não autentique AACBS pela empresa 0 em nome de um arquivo dessa pasta. Rejeite submissão AACBS por Geral, Lote ou Contingência. Se o caminho genérico de Validar aceitar AACBS, faça somente validação offline, sem OAuth/transporte. Nada disso deve alterar os fluxos não AACBS dessas pastas.

Estude a reivindicação/movimentação já feita pelo watcher para Temp. Garanta que falha de escrita do retorno, deleção, arquivamento, exceção após o POST ou reinício não cause segundo POST automático da mesma tentativa. Não copie o finally que simplesmente apaga o pedido e admite reenvio se a exclusão falhar. Use a fila e as pastas existentes; se necessário, um registro mínimo de tentativa/estado, sem banco ou scheduler, restrito às aberturas AACBS e gravado antes de invocar o serviço. Resultado ambíguo fica retido/quarentenado fora do reenvio automático, com indicação sanitizada ao ERP. Nova tentativa exige novo comando explícito, sem zerar estado anterior. Não descarte um retorno remoto já obtido porque falhou sua gravação local.

## 6. Aba AACBS transversal e autenticação interna

Não criar TipoAplicativo.AACBS, opção no combo de tipo de serviço, empresa adicional ou diretório de empresa separado. A aba AACBS é uma integração opcional de qualquer empresa já configurada: NFe, NFCe, NFSe, CTe, NFCom, NFGas, Todos e demais tipos válidos. Os cinco comandos são reconhecidos independentemente de Empresa.Servico, como eBoleto/uMessenger. O tipo principal, sua identidade CNPJ+Serviço e suas rotinas continuam intactos.

Crie uma aba própria intitulada AACBS, com controle userConfiguracao_AACBS e seus arquivos de Designer/recursos. Preveja habilitação explícita da integração (default desabilitado nos cadastros existentes), CNPJ da matriz/base de consulta, ClientID, ClientSecret e ambiente AACBS. Use campos específicos no ciclo de Empresa, por exemplo AACBSHabilitado, AACBSCnpjMatriz, AACBSClientID, AACBSClientSecret e AACBSAmbiente; adapte os nomes ao estilo existente, mantendo separação inequívoca. Campos municipais Softplan ClientID/ClientSecret e AppID/Secret de eBank/uMessenger não são o armazenamento AACBS e não podem ser reutilizados ou sobrescritos.

Configure o CNPJ da matriz autorizado para AACBS como 14 dígitos em campo próprio da aba; use seus oito iniciais para conferir os pedidos de abertura/download. Pode sugerir inicialmente o documento da empresa quando for um CNPJ válido, mas o usuário precisa confirmar a configuração. Não inferir a base de identificadores que incluam IE ou que sejam CPF/CEI/CAEPF, não mudar o documento principal e não procurar outra empresa para obter credenciais. O CNPJ AACBS configurado deve corresponder ao acesso autorizado do usuário na Receita. Nunca alterar o valor de um pedido de 14 dígitos para fazê-lo passar no schema de oito.

AACBS desabilitado ou ainda não configurado não pode impedir o cadastro/salvamento/carga nem os serviços principais da empresa. Se chegar pedido AACBS nessas condições, devolver erro local claro antes de OAuth. Ao habilitar, validar os campos necessários. A aba não terá campo de token nem botão que autentique implicitamente ao abrir, editar, carregar ou salvar. O ERP não deverá preparar pedido de autenticação.

Persistência deve usar o XML de configuração de empresa existente, sem novo arquivo JSON/INI nem os arquivos .local do projeto DLL. Proteja o ClientSecret em repouso. ProtecaoPinCertificado.cs fornece padrão DPAPI LocalMachine, versionado e utilizável pelo aplicativo e serviço Windows na mesma máquina; adote propósito/entropia próprios de AACBS e não seu fallback legado para texto puro. Não invente criptografia reversível própria ou chave fixa. Considere os acessos da conta do serviço Windows e as permissões do arquivo; DPAPI LocalMachine não é, sozinho, isolamento por usuário. Não afirme que houve proteção de ACL sem implementá-la/verificá-la.

Use o padrão de cópia serializável no SalvarConfiguracao: não cifrar repetidamente a propriedade de runtime, não apagar segredo ao editar outro campo e não substituir parcialmente um par de credenciais numa falha. Conferir a publicação da cópia em Empresas.Configuracoes: as credenciais em uso só devem mudar depois de gravar com sucesso, ou o estado anterior precisa ser restaurado na falha. Configuração AACBS cifrada inválida deve deixar apenas AACBS indisponível, com erro sanitizado ao usar/editar essa integração; não tratar ciphertext como senha e não derrubar a carga ou os serviços principais da empresa por um erro de desproteção AACBS. Configuração antiga sem os novos campos permanece carregando como antes, com AACBS desabilitado.

Não trunque o arquivo de configuração válido antes de preparar a gravação: reaproveite o serializador atual em temporário e publique com substituição consistente no ciclo existente, se ele ainda não oferecer isso. Ao editar um campo não relacionado, preserve o conteúdo protegido AACBS que não pôde ser aberto, sem apagá-lo ou cifrar uma mensagem de erro como segredo. Cancelar/abandonar um rascunho inválido não pode obrigar o usuário a preencher credenciais. Exigir consistência ao efetivamente habilitar ou salvar alterações AACBS; separar detectar modificação de validar para gravação.

O ClientSecret deve ser mascarado na UI e não aparecer em Console, logs, .err ou telemetria. DadosMudaramDaEmpresa atualmente imprime valores antigo/novo de propriedades por reflexão: suprima valores das propriedades sensíveis AACBS, inclusive persistidas, antes de introduzi-las. NFe.Components.Info/Aplicacao.GravarXMLInformacoes também exporta propriedades por reflexão em XML/TXT: XmlIgnore sozinho não protege o segredo; excluir os campos sensíveis AACBS e sua representação cifrada dessas consultas. ConfiguracaoApp.ReconfigurarUniNFe/CadastrarEmpresa e Functions.PopulateClasse não devem oferecer um contrato administrativo novo de autenticação ou permitir injetar segredo/ciphertext AACBS por XML/TXT. Faça guard restrito aos novos campos quando necessário, preservando a reconfiguração existente das outras opções. Teste edição/cancelamento/troca de empresa, transições null/vazio e recarga.

Ambiente AACBS é independente de `Empresa.AmbienteCodigo` do documento principal e da configuração de build Beta/_BETA do UniNFe. Na tarefa futura PRR, conferir seleção e persistência próprias na aba AACBS: `Empresa.AACBSAmbiente=1` mapeia para `TipoAmbiente.Producao` e `2` para `TipoAmbiente.Homologacao` (Produção Restrita). As oito rotas PRR foram qualificadas documentalmente em 12/12 após a publicação de 11/12; o consumidor ainda precisa ser adaptado e validado com o pacote novo. Não converter silenciosamente `2` em `1`, derivar o ambiente AACBS do ambiente NF-e ou transportar tíquete/link de um ambiente para outro. Valores ausentes/inválidos e registros legados exigem política explícita. A [pendência separada](PENDENCIA-PRR-UNINFE.md) detalha implementação e validação, fora deste checkout.

Crie Configuracao nova por execução com os dados AACBS da empresa dona do arquivo; não compartilhe instância mutável entre tarefas/empresas. Mapeie AACBSClientID/ClientSecret para Configuracao.ClientID/ClientSecret e AACBSAmbiente para Configuracao.TipoAmbiente, usando TipoDFe.AACBS, sem acessar Empresa.X509Certificado, PIN ou assinatura. A DLL resolve a configuração nacional AN. Não alterar Empresa.UsaCertificado nem o certificado/UF do DFe principal para executar AACBS. Reutilize ConfiguracaoApp.AplicarConfiguracaoProxy e timeout aplicável; HasProxy=false precisa continuar significando conexão direta. Não recrie proxy/auth/HTTP na tarefa.

ConsultarDebitos, ConsultarCreditos, ConsultarSituacaoSolicitacao e ConsultarLinkDownload obtêm/reutilizam token internamente no cache da DLL: autenticação automática não significa emitir token novo por arquivo. BaixarArquivoRetorno não chama OAuth. Não chamar Autenticar separadamente antes de cada serviço, não pedir token em UI/XML e não preencher AACBSToken como bypass desnecessário. Não expor RetAutenticar ou AccessToken em arquivos de retorno. Não renovar e repetir automaticamente uma abertura após 401. O cache é em processo; não prometer que ele coordena todos os hosts/reinícios do UniNFe.

BaixarArquivoRetorno usa a URL assinada pela DLL, sem Bearer/certificado/credenciais de Receita no storage. Preserve a URL inteira, com query e escapes, e a expiração quando fornecida. Não faça download próprio.

## 7. UI, certificado e gates indiretos

Não adicionar AACBS nas listas de TipoAplicativo do FormNova, userConfiguracao_diversos ou DatasouceTipoAplicativo. Não adicionar pedido de StatusServico SEFAZ: AACBS não possui essa operação. O cadastro principal continua com o tipo escolhido pelo usuário.

Em userConfiguracoes, inclua a nova aba no ciclo createtpage/CreateControles, foco/UpdateControles e eventos de alteração. ConfigurarAbas deve carregar/exibir AACBS para qualquer tipo de empresa; prefira um ponto comum fora do switch (empresa.Servico), evitando replicar código ou esquecer um ramo. DadosMudaramDaEmpresa deve validar/copiar o rascunho AACBS uma vez em ponto comum. Siga carregandoDados/changeEvent de userConfiguracao_Integracoes para que Populate não marque modificações nem dispare validação/autenticação indevida.

A nova aba não terá controles de certificado, PIN, CSC, responsável técnico, série, lote, DANFE, contingência, TXT, FTP ou impressão/PDF. Contudo, não esconder ou desabilitar as abas/validações gerais de certificado, FTP, DANFE etc. que sejam necessárias ao DFe principal. Habilitar AACBS não pode desativar impressão de NFe, alterar seu certificado ou impedir seus pedidos normais. Preserve o startup e as regras de certificado do serviço fiscal principal; apenas as operações AACBS devem dispensar qualquer acesso ao certificado/PIN.

Nas cinco operações, Processar.DeveCarregarPin deve retornar false independentemente do TipoAplicativo da empresa. veCertificado=false em DirecionarArquivo sozinho não basta: FileSystemWatcher.RaiseFileChanged pode fazer Join após verificar A3, e ThreadItem.Run em ThreadControl entra no coordenador A3 antes de Processar. Classifique o candidato AACBS por sufixo exclusivo no nome-base, sem ler credenciais nem carregar X509, antes desses gates. A validação segura do XML vem depois, antes do OAuth. Não desabilitar A3 da empresa nem remover a serialização de suas tarefas fiscais e alterações de configuração; dispense-a somente para o arquivo AACBS. Teste empresa NFe/NFCom com A3 e provedor falso contador, além de concorrência entre AACBS e tarefa fiscal; ConcorrenciaA3Tests/ProcessamentoPinTests são referências.

Confira também o bloqueio indireto da varredura: um Join em tarefa fiscal anterior pode impedir o watcher de sequer encontrar o próximo arquivo AACBS. Faça o ajuste mínimo necessário para a varredura continuar atendendo AACBS durante a espera A3, mantendo a ordem e a serialização exigidas para os pedidos fiscais. Dispensar o gate somente depois de classificar um arquivo que o monitor ainda não alcançou não resolve esse cenário.

Não faça sonda genérica de internet/status como requisito anterior à operação AACBS: use DirecionarArquivo com veCertificado=false e veConexao=false, ou caminho dedicado equivalente, deixando o transporte da DLL reportar a falha real. EnviarArquivo não deve bloquear os cinco comandos AACBS por tpEmis FS-IA, FS-DA, offline ou EPEC da empresa; preserve as regras originais para seus documentos. Isso não autoriza a usar PastaContingencia como entrada AACBS. Em Validar, não cair em ServicesEmComum que assina/carrega certificado: validar apenas offline ou recusar localmente.

Pastas: usar Envio/Temp, Retorno e Erro existentes da empresa. AACBS não cria sua própria pasta de empresa por TipoAplicativo, não muda a estrutura de diretórios já usada pelo DFe principal e não exige EnvioEmLote, Assinado, DownloadNFe, DANFE ou Contingência para executar seus pedidos. Preserve as pastas e verificações que continuem necessárias às outras operações.

## 8. Retorno ERP, dados sensíveis e erros

Sucesso de Executar com resposta de aplicação válida de uma das cinco operações deve gravar o RetornoWSString oficial, mesmo se ele representar erro fiscal ou HTTP diferente de 200. Não converter toda resposta 4xx em .err genérico. .err é para falha de arquivo/validação/configuração/autenticação/transporte/retorno incompatível ou ausência de retorno validado; trate Result.ErroLocal/SEM_RETORNO sem inventar código da Receita. A falha OAuth auxiliar deve ser sanitizada como falha da integração, sem exportar token ou criar retorno de autenticação ao ERP. Não criar resposta de sucesso própria.

RetConsultarLinkDownload contém URL assinada; o resultado do download contém dados fiscais. Esses retornos XML operacionais são necessários ao ERP e devem ser preservados no Retorno local autorizado da empresa. Não remover campos para fabricar outro contrato nem cifrar o XML de troca de forma que o ERP deixe de conseguir lê-lo. Documente acesso/retenção adequada dessas pastas e mantenha os valores fora de diagnósticos. AccessToken é somente interno: não criar arquivo retAutenticar ou anexar token a nenhum dos cinco retornos.

TaskAbst.XmlRetorno encaminha para GerarXML.XmlRetorno, que chama XmlParaFTP e possivelmente TXTRetorno. Para AACBS, entregue somente o XML local. FTP e TXT são proibidos neste domínio, inclusive quando as flags genéricas estiverem habilitadas. Faça adaptação restrita a AACBS ou opção interna que preserve o comportamento padrão dos outros serviços; não altere globalmente todos os retornos e não exponha opção de reativar esses recursos para AACBS. Também não encaminhe retornos ou erros a canais de mensagens.

AACBS não possui impressão via UniDANFE: não criar tarefas/botões de impressão, arquivos de comando do UniDANFE, processos de impressão, PDF ou despacho para TaskDanfe/TaskDanfeContingencia. A restrição precisa valer no runtime e no host Windows Service, não somente na visibilidade da UI, inclusive diante de campos de impressão antigos ou de outro tipo presentes na configuração. O resultado permanece XML; não produzir representação gráfica dele.

TFunctions.GravarArqErroServico formata exceções/inner exceptions, escreve logs e pode encaminhar mensagens e FTP. Não passe exceções AACBS brutas que possam conter XML, token, URL assinada ou credenciais. Produza erro sanitizado com operação, categoria, indicação de resultado indeterminado quando necessário e HTTP efetivamente conhecido. A gravação de .err não pode depender do sucesso de mover o original para Erro. Se a própria pasta Retorno não permitir escrita, preserve a tentativa e registre diagnóstico local sanitizado, sem repetir o POST. Catches de Processar anteriores à tarefa precisam respeitar essa sanitização e o sufixo correto.

Não registrar request/response completo em trace ou evidências. Nunca usar configurações ou massas reais da integração da DLL, nem ler .local/aacbs. Todos os exemplos e testes devem usar valores sintéticos.

## 9. Testes e evidências de entrega

Crie testes em `source\UniNFe.Test\AACBS`, com fixtures sintéticas próprias. UniNFe.Test é net481/xUnit v2; não copiar o runner xUnit v3/net10 da DLL. Use TaskTestContextBase/TaskTestFixtureBase e os padrões de ContratosEDeteccaoTests e NFeABITestFixture como referência para empresa, thread, pastas e Processar.ProcessaArquivo. Restaure os estados estáticos após cada teste e serialize cenários que alterem Empresas/Propriedade.

Use um ponto de substituição interno pequeno, exclusivo de AACBS, para simular chamadas da DLL na fronteira das tarefas. O fluxo normal deve instanciar e executar os serviços reais da DLL. Não criar um modo de teste em produção que aceite sucesso fictício por XML/configuração e não habilitar acesso a endpoints alternativos. Teste as tarefas e o dispatcher efetivos, não apenas um helper isolado. A DLL já possui testes próprios de transporte/conversão; não refaça todos no consumidor.

Cobertura mínima:

1. Cinco sufixos/retornos/erros conforme a tabela, inclusive preservação de -ped no retorno -ret-ped e uso de baixar-arquivo somente no nome de arquivo; enum de Servicos sem colisão e nenhum TipoAplicativo novo, despacho de Processar, QName e versão, prefixo XML válido, IDs com trechos que confundiriam IndexOf/ExtrairNomeArq, XML malformado e cruzamentos sufixo/raiz. Cubra arquivo de zero bytes pelo watcher efetivo, gerando .err sem chamadas à DLL. Operações excluídas, tipoConsulta proibido e pedidos desconhecidos/de autenticação devem falhar localmente com zero chamadas/token; sem retorno retAutenticar ou token ERP.
2. Cada tarefa com entrada válida, retorno XML exato e erro local; abertura com tíquete/estimativa, situação PENDENTE e CONCLUIDA, erro/expiração, link/expiração opcional, download de débitos vazio e de créditos preenchidos. Retornos fiscais de erro continuam XML; falhas locais geram .err sanitizado.
3. Uma abertura não consulta situação/link automaticamente; pendência, 401, timeout e falha de escrita/movimentação não repetem o POST. Reentrada/fila/reinício de tentativa ambígua não reenviam. Não testar essas falhas gastando chamadas reais.
4. Parametrizar os tipos válidos de empresa, incluindo NFe, NFSe, NFCom, NFGas e Todos, sem cadastro AACBS exclusivo; duas empresas com credenciais diferentes, mesmo CNPJ em outro TipoAplicativo, Pasta Geral com índice 0, Temp correto e pasta errada. Comprovar isolamento de credencial, ambiente AACBS, retorno e zero chamada no caso proibido. Não mudar os serviços principais para aceitar AACBS.
5. Preservação de whitespace, Unicode, NI14 recebido integralmente e base8 enviada; para CR/CRLF em conteúdo XML, use referências `&#xD;` coerentes com a normalização XML e compare a saída gravada com RetornoWSString, sem exigir preservação de quebras físicas que o parser XML normaliza. Use XMLs sintéticos derivados dos exemplos públicos, sem dados reais.
6. Aba AACBS disponível em todos os tipos; nova empresa começa inativa, credenciais ausentes não impedem salvar NFe/NFSe etc.; carga/edição/cancelamento/persistência consistentes, segredo ausente em claro, cifragem inválida bloqueia só AACBS e seu conteúdo é preservado ao editar outro dado, falha de gravação mantém credencial anterior, senha mascarada e ausência de valores em logs/reflexão/ERR/consulta administrativa XML ou TXT. Não exigir autenticação ao usar a UI. Configuração AACBS não pode vazar entre empresas nem ser apagada ao trocar abas.
7. AACBS em Produção Beta com o DFe principal em homologação, sem mudar Empresa.AmbienteCodigo; ambiente AACBS não suportado recusado sem fallback. tpEmis do documento principal não bloqueia AACBS; proxy direto/manual/auto corretamente mapeado. Empresa principal com A3/PIN e fake contador: pelo watcher efetivo, despache primeiro uma tarefa fiscal, mantenha-a bloqueada e depois apresente um arquivo AACBS. Comprove que AACBS conclui sem acessar X509/PIN nem aguardar a tarefa anterior, enquanto ordem e serialização fiscal permanecem preservadas. Testar só Processar diretamente não comprova esse ingresso.
8. Ausência de conversão/retorno TXT, FTP, UniDANFE/impressão/PDF, uMessage/WhatsApp, diagnóstico ativo ou sondas extras ao processar os cinco comandos AACBS, mesmo com opções genéricas da empresa ativas. Use contadores/fakes para comprovar zero invocações e a nova aba sem controles desses recursos. No mesmo cadastro e nas mesmas pastas, pedidos NÃO AACBS de seu tipo principal/eBoleto/uMessenger continuam despachados normalmente: não bloquear sua impressão/FTP/TXT ou remover suas abas por habilitar AACBS.
9. Smoke de recursos do pacote realmente restaurado para os cinco pares de modelos e seus schemas/configurações. Não copiar XSD para fazer o teste passar. Autenticar aparece somente em testes negativos de rejeição, sem contrato ERP, tarefa ou exemplares publicados de autenticação.

Rode apenas testes novos/afetados e regressões diretamente justificadas, sem executar suítes fiscais online. Comando de referência, adaptando nomes de classes quando necessário:

```powershell
dotnet test source/UniNFe.Test/UniNFe.Test.csproj -c Debug --filter "FullyQualifiedName~UniNFe.Test.AACBS"
```

Faça builds relevantes de NFe.Service, NFe.Settings, NFe.UI e hosts afetados nas configurações Debug, Beta e Release existentes; confirme referências e recursos em cada configuração. Não recompilar repetidamente a solução inteira sem necessidade. Registre comandos, exit codes, casos, avisos e limitações reais. Não declarar validação visual ou host Windows Service executados se apenas compilaram.

Não use APIs da Receita, credenciais reais, DARF, pagamento ou consulta ao chamado para validar esta implementação. Toda prova desta entrega deve ser offline. Uma prova real futura exige autorização específica.

## 10. NuGet, exemplos e documentação

Preserve consumo exclusivamente via pacote NuGet, incluindo GeradorCIOTShared no mesmo pacote e assets netstandard2.0. Não usar DLL copiada manualmente, lib/net472 ou ProjectReference para o checkout de Unimake.DFe.

Se o pacote atual não atender a um requisito comprovado, descreva a diferença e use o fluxo oficial da DLL para pacote offline imutável, conforme AGENTS. Não publicar e não commitar no UniNFe uma versão que exista só no feed offline. Uniformize referências necessárias nos packages.config, HintPaths e PackageReference exato dos testes, sem alterações de dependência alheias. Não modifique o código da DLL como parte deste trabalho; reporte eventual impedimento que dependa dela.

### Modelos XML obrigatórios para o integrador

Crie os modelos de envio em **`C:\projetos\github\UniNFe\exemplos xml\AACBS`**. A pasta já existia, sem arquivos, no momento da análise; reconfira seu estado e preserve qualquer conteúdo externo que tenha sido acrescentado. Não deixar essa entrega apenas em teste unitário, documento Markdown ou pseudocódigo: o ERP precisa encontrar arquivos .xml completos nessa pasta.

Antes de criar os arquivos, examine os padrões reais das outras pastas:

- `exemplos xml\NFCom\consStatServNFCom-ped-sta.xml` e `consSitNFCom-ped-sit.xml`: declaração XML, namespace, versão e arquivo nomeado para o serviço.
- `exemplos xml\NFGas\consStatServNFGas-ped-sta.xml` e os demais pedidos de NFGas: formato de entrada e convenção de sufixos.
- `exemplos xml\PIX`: exemplos de pedidos e retornos distintos e comentários explicando campos.

Adote o cuidado e a organização desses exemplos, mas conserve os schemas AACBS. Não copiar tpAmb, cUF, xServ, chNFCom ou chave fiscal que não existem na raiz AACBS correspondente. Ambiente e credenciais são da configuração da empresa, não tags inventadas nos pedidos.

Crie pelo menos os seguintes **oito pedidos XML**, cobrindo as cinco operações e os dois fluxos completos; não criar autenticar.xml, retAutenticar.xml ou pedidos/retornos de autenticação:

| Arquivo de envio na raiz de exemplos xml/AACBS | Arquivo correspondente na subpasta Retornos | Conteúdo do pedido |
|---|---|---|
| debitos-0001-ped-aacbs-consultar-debitos.xml | debitos-0001-ret-ped-aacbs-consultar-debitos.xml | Raiz consultarDebitos e cnpj com oito dígitos; sem webhook no fluxo básico |
| debitos-0002-ped-aacbs-consultar-situacao-solicitacao.xml | debitos-0002-ret-ped-aacbs-consultar-situacao-solicitacao.xml | Raiz consultarSituacaoSolicitacao com tíquete sintético do fluxo de débitos |
| debitos-0003-ped-aacbs-consultar-link-download.xml | debitos-0003-ret-ped-aacbs-consultar-link-download.xml | Raiz consultarLinkDownload com o mesmo tíquete de débitos |
| debitos-0004-ped-aacbs-baixar-arquivo.xml | debitos-0004-ret-ped-aacbs-baixar-arquivo.xml | Raiz baixarArquivoRetorno, tipoConsulta DEBITOS, base8, tíquete e URL sintética coerentes |
| creditos-0001-ped-aacbs-consultar-creditos.xml | creditos-0001-ret-ped-aacbs-consultar-creditos.xml | Raiz consultarCreditos e cnpj com oito dígitos; sem webhook no fluxo básico |
| creditos-0002-ped-aacbs-consultar-situacao-solicitacao.xml | creditos-0002-ret-ped-aacbs-consultar-situacao-solicitacao.xml | Raiz consultarSituacaoSolicitacao com tíquete sintético do fluxo de créditos |
| creditos-0003-ped-aacbs-consultar-link-download.xml | creditos-0003-ret-ped-aacbs-consultar-link-download.xml | Raiz consultarLinkDownload com o mesmo tíquete de créditos |
| creditos-0004-ped-aacbs-baixar-arquivo.xml | creditos-0004-ret-ped-aacbs-baixar-arquivo.xml | Raiz baixarArquivoRetorno, tipoConsulta CREDITOS, base8, tíquete e URL sintética coerentes |

Todos os arquivos devem ter declaração XML UTF-8, o namespace AACBS e versao="1.00", ordem e tipos conforme os schemas embutidos. Use comentários XML breves explicando os campos e o que o ERP substitui; comentários não podem alterar o valor de uma tag ou introduzir campos fora do schema. Preserve zeros iniciais, por exemplo base sintética 00000001.

Crie também os oito XMLs de retorno correspondentes em `exemplos xml\AACBS\Retornos`, com o mesmo identificador e o sufixo -ret-ped-aacbs-* definido nas tabelas. Use respostas sintéticas coerentes: tíquete/estimativa de abertura, situação concluída, link e download final; no download inclua um exemplo de débitos vazio e um de créditos preenchidos. Não haverá arquivo de retorno com token de autenticação. Use os exemplos tipados públicos da DLL como base, adaptando os identificadores de todo o fluxo em conjunto; não copie respostas reais protegidas. Não invente campos de erro ou sucesso.

As URLs devem usar domínio reservado de exemplo e parâmetros sintéticos, sem acesso real. Não colocar uma data de expiração já vencida que impeça o teste offline do modelo; omita a expiração opcional no exemplo básico ou controle o relógio no teste. Explique que o ERP deve substituir o tíquete e a URL de exemplo pelos obtidos em cada chamada real e preservar integralmente a URL assinada.

Adicione um README curto em `exemplos xml\AACBS` explicando a ordem dos arquivos, campos a substituir, configuração prévia na aba AACBS de qualquer tipo de empresa e uso de suas pastas existentes de envio/retorno. Deixe claro que a autenticação é interna, sem XML ou token para o ERP; os XMLs sintéticos não podem ser enviados à Receita; os retornos da subpasta Retornos são referências; o ERP não deve copiar todos os pedidos de uma vez esperando encadeamento automático. Não criar exemplos dos quatro serviços excluídos ou de autenticação.

Faça um teste parametrizado que leia **os arquivos de exemplo efetivamente entregues**, valide todos os pedidos/retornos contra a DLL, confira correspondência nome/sufixo/raiz e reconstrua os pares de tíquete/base/família dos dois fluxos. Incluir os recursos via .csproj com cópia para o diretório de testes; não usar uma segunda massa divergente que deixe os exemplos do integrador sem validação.

Documente para o usuário/ERP: aba AACBS de qualquer empresa, ativação, credenciais e ambiente próprios da integração, pastas existentes, cinco contratos de arquivo, autenticação/cache internos, sequência manual por tíquete, XMLs de exemplo, estados pendentes/erro, arquivo vazio, dados sensíveis e tentativa ambígua. Deixe explícito que não há TipoAplicativo nem XML de autenticação AACBS; os quatro serviços excluídos não estão disponíveis; AACBS não tem TXT, FTP ou impressão/UniDANFE, preservando esses recursos no DFe principal. Siga a skill uninfe-documentacao, se disponível no repositório, e as instruções de docs/index.md, docs/_catalogo-documentacao.md e regeneração dos índices do viewer no AGENTS.

## 11. Organização da execução e aceite

Divida a execução em frentes: tarefas/dispatcher, configuração/UI e testes/documentação. Pode usar agentes em paralelo em arquivos distintos, com um responsável pelos enums/projetos/Processar e um único executor de builds/testes. Use modelo econômico para executar comandos definidos e revisão mais forte para credenciais, filas e compatibilidade. Não executar builds concorrentes no mesmo checkout.

Não pare depois da análise: implemente as cinco operações, complete as ligações de UI/arquivo/configuração, execute as verificações e corrija problemas encontrados. Não introduza gates de aprovação para cada ajuste reversível já abrangido por este pedido. Se houver impedimento externo real, conclua o trabalho independente e informe exatamente o que falta, sem declarar entrega completa.

Ao entregar, apresente os arquivos principais, o contrato de nomes implementado, como configurar a empresa e executar um ciclo pelo ERP, comandos/resultados dos testes e builds, versão do pacote efetivamente usada e limitações preservadas. Faça revisão final independente das mudanças. Não fazer commit, push, publicação, alterações em configurações reais ou instalação de consumidor fora deste checkout sem solicitação específica.
