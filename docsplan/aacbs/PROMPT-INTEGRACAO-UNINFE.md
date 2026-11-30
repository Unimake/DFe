# Prompt para implementar AACBS no UniNFe

Implemente a integração AACBS (Apuração Assistida da CBS) no UniNFe legado, de ponta a ponta: configuração da empresa na UI, persistência, processamento por arquivos, seis tarefas, retorno ao ERP, erros, exemplos, documentação e testes offline. Execute o trabalho; não entregue somente um plano ou seis classes sem integração.

Repositório de implementação: `C:\projetos\github\UniNFe`.
Solução: `C:\projetos\github\UniNFe\source\uninfe.sln`.
Novas tarefas: `C:\projetos\github\UniNFe\source\NFe.Service\AACBS`.

Leia primeiro o AGENTS.md do UniNFe e as instruções aplicáveis aos diretórios envolvidos. Preserve alterações externas e os formatos/encodings dos arquivos existentes. Não implemente no PRO e não reabra o plano de desenvolvimento da DLL.

Decisões explícitas do solicitante para AACBS: **somente XML; sem conversão de TXT; sem FTP; sem impressão ou integração com UniDANFE**. Essas exclusões valem para UI, configuração, tarefas, retorno, erro, testes e execução em background, mesmo que opções genéricas estejam habilitadas. Não criar opções para habilitar esses recursos em AACBS. Preserve-os para os outros documentos.

## 1. Escopo exato

Implemente no UniNFe SOMENTE estas seis operações da DLL, cada uma com sua tarefa concreta derivada de TaskAbst:

| Tarefa nova no UniNFe | Classe em Unimake.Business.DFe.Servicos.AACBS | Função |
|---|---|---|
| TaskAACBSAutenticar | Autenticar | Obter/reutilizar token explicitamente, quando solicitado por arquivo |
| TaskAACBSConsultarDebitos | ConsultarDebitos | Abrir solicitação de débitos; devolver tíquete e estimativa, sem esperar os dados finais |
| TaskAACBSConsultarCreditos | ConsultarCreditos | Abrir solicitação de créditos; devolver tíquete e estimativa, sem esperar os dados finais |
| TaskAACBSConsultarSituacaoSolicitacao | ConsultarSituacaoSolicitacao | Consultar uma vez o andamento de um tíquete |
| TaskAACBSConsultarLinkDownload | ConsultarLinkDownload | Obter a URL assinada de uma solicitação concluída |
| TaskAACBSBaixarArquivoRetorno | BaixarArquivoRetorno | Baixar o resultado e devolver o XML fiscal convertido/validado pela DLL |

Não disponibilize ConsultarPagamentos, ConsultarRecolhimentos, GerarDarfAdquirente (RAD) ou GerarDarfContribuinte (PCONT). Não criar enums de despacho, tarefas, exemplos executáveis, botões ou chamadas para essas operações. Elas existem na DLL, mas ficaram sem validação real concluída e estão fora desta integração.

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

No início desta análise, o UniNFe referenciava Unimake.DFe `20261127.1731.10`; o XML de documentação restaurado desse pacote já contém os seis tipos. Há alterações externas nas referências de pacotes no checkout; não sobrescrevê-las. Reconfira a versão efetivamente restaurada e os recursos antes de começar. Preserve a versão se atender ao contrato; a existência do código no repositório irmão não comprova qual DLL o consumidor carrega.

## 3. Referências e pontos de integração no UniNFe

Analise NFCom e NFGas como padrões de organização de tarefas e ligação com o aplicativo:

- `source\NFe.Service\NFCom\TaskConsultaStatusNFCom.cs` e demais tarefas de NFCom.
- `source\NFe.Service\NFGas\TaskConsultaStatusNFGas.cs` e demais tarefas de NFGas.

AACBS usa OAuth sem certificado, não emite documento fiscal com autorização SEFAZ. Não copie PedSta, cStat, protocolo, assinatura, chave de acesso, DANFE, contingência, lote ou rotinas de impressão/distribuição desses modelos.

Faça uma busca de referências NFCom/NFGas nos projetos afetados para completar o inventário, mas não replique indiscriminadamente todos os seus ramos. Em especial, examine e ajuste os pontos necessários em:

| Arquivo/componente | Pontos a integrar |
|---|---|
| NFe.Components/Enums.cs | Servicos e TipoAplicativo; valores numéricos explícitos, sem renumerar existentes |
| NFe.Components/Propriedade.cs | TipoEnvio, ListaExtensoes/Extensao e retornos XML/ERR das seis operações |
| NFe.Service/Processar.cs | ProcessaArquivo, DefinirTipoServico, ValidarExtensao, GravaErroERP, catches externos, DeveCarregarPin e EnviarArquivo |
| NFe.Service/TaskAbst.cs | Contrato da tarefa, NomeArquivoXML, Servico, empresa da thread, ConteudoXML e retorno |
| NFe.Service/GerarXML.cs | XmlRetorno, TXTRetorno e XmlParaFTP; observar os efeitos colaterais antes de reutilizar |
| NFe.Service/TFunctions.cs | GravarArqErroServico e encaminhamentos/logs; garantir erro ERP sanitizado |
| NFe.Settings/Empresa.cs | Propriedades, BuscaConfiguracao, SalvarConfiguracao, limpeza/clone e criação/validação de pastas |
| NFe.Settings/Empresas.cs | Carregamento, identidade CNPJ+Serviço e FindEmpresaByThread |
| NFe.Settings/ConfiguracaoApp.cs | ValidarConfig, AplicarConfiguracaoProxy, cadastro/reconfiguração e allowlists de tipos |
| NFe.UI/Formularios/FormNova.cs | Cadastro do tipo e identificação por CNPJ |
| NFe.UI/uninfeDummy.cs | DatasouceTipoAplicativo; cadastro e listagem de consultas de status têm finalidades diferentes; conferir também o host source/uninfe/uninfeDummy.cs |
| NFe.UI/Formularios/userConfiguracoes.cs | ConfigurarAbas, cópia/carga dos dados, DadosMudaramDaEmpresa, validação e salvamento |
| NFe.UI/Formularios/userConfiguracao_diversos.cs | Populate, Configurar, Validar e seleção/troca de serviço |
| NFe.UI/Formularios/UserConfiguracaoPastas.cs | Visibilidade, validação e criação das pastas realmente usadas |
| NFe.Threadings | MonitoraPasta, FileSystemWatcher, ThreadControl e ThreadItem; conferir ingresso, Temp e gates A3 |
| UniNFe.Service/UniNFeService.cs | Inicialização da empresa sem exigir certificado para AACBS |
| NFe.Validate | Entrada genérica de validação XML, sem herdar identificação NFSe/certificado/assinatura |

Inclua novos arquivos nos .csproj clássicos. Não basta criá-los no diretório. Não migre projetos para SDK-style ou outro framework.

## 4. Contrato de arquivos a implementar

Use esta convenção NOVA e específica de AACBS. Ela é uma decisão deste trabalho, não um contrato já existente no UniNFe. Antes de editar, confira se não há colisões. Mantenha os nomes antigos de outros serviços intactos.

Cada solicitação usa um identificador opaco e único escolhido pelo ERP, preservado no retorno. Não use token, tíquete, CNPJ ou URL como identificador/nome, pois nomes de arquivos aparecem em logs do monitor.

| Serviço | Sufixo de envio | Sufixo de retorno XML | Sufixo de erro |
|---|---|---|---|
| Autenticar | -ped-aacbs-autenticar.xml | -ret-aacbs-autenticar.xml | -ret-aacbs-autenticar.err |
| ConsultarDebitos | -ped-aacbs-consultar-debitos.xml | -ret-aacbs-consultar-debitos.xml | -ret-aacbs-consultar-debitos.err |
| ConsultarCreditos | -ped-aacbs-consultar-creditos.xml | -ret-aacbs-consultar-creditos.xml | -ret-aacbs-consultar-creditos.err |
| ConsultarSituacaoSolicitacao | -ped-aacbs-consultar-situacao-solicitacao.xml | -ret-aacbs-consultar-situacao-solicitacao.xml | -ret-aacbs-consultar-situacao-solicitacao.err |
| ConsultarLinkDownload | -ped-aacbs-consultar-link-download.xml | -ret-aacbs-consultar-link-download.xml | -ret-aacbs-consultar-link-download.err |
| BaixarArquivoRetorno | -ped-aacbs-baixar-arquivo-retorno.xml | -ret-aacbs-baixar-arquivo-retorno.xml | -ret-aacbs-baixar-arquivo-retorno.err |

Exemplo: `pedido-0001-ped-aacbs-consultar-debitos.xml` gera `pedido-0001-ret-aacbs-consultar-debitos.xml` ou o .err correspondente na pasta Retorno da empresa.

Raízes de envio e retorno, respectivamente:

- autenticar / retAutenticar.
- consultarDebitos / retConsultarDebitos.
- consultarCreditos / retConsultarCreditos.
- consultarSituacaoSolicitacao / retConsultarSituacaoSolicitacao.
- consultarLinkDownload / retConsultarLinkDownload.
- baixarArquivoRetorno / retBaixarArquivoRetorno.

A saída de BaixarArquivoRetorno é o envelope retBaixarArquivoRetorno com ArquivoDebitos ou ArquivoCreditos. Não o substitua por JSON, ZIP, PDF, base64, outro envelope ou retorno por item. Preserve o XML validado da DLL, inclusive NI 8/14 de débitos/créditos, zeros iniciais, decimais, datas/fuso, caracteres e opcionais.

Detecte pelo sufixo completo no nome-base, com comparação ordinal sem distinção de caixa, e confronte LocalName + NamespaceURI + versão. Suporte prefixos XML válidos. Raiz certa com namespace errado, sufixo trocado, raiz de retorno como envio e serviço excluído devem falhar antes de qualquer autenticação. Namespace AACBS não pode cair no dispatcher de outro DFe.

O bloqueio também vale no sentido inverso: a entrada operacional de uma empresa TipoAplicativo.AACBS não pode despachar comandos legados de FTP, impressão/UniDANFE, conversão, assinatura ou operações fiscais de outro documento, mesmo que usem seus próprios namespaces/sufixos. Faça essa conferência antes dos atalhos do dispatcher. Preserve somente os comandos administrativos globais que o UniNFe de fato suporte e que não ativem recursos proibidos; documente a distinção e não libere novos comandos por analogia.

Processar.DefinirTipoServico possui heurísticas de IndexOf no caminho inteiro antes do parsing. Reconheça o contrato AACBS sem deixar o nome de uma pasta ou o identificador ERP selecionar uma operação genérica anterior. Para XML AACBS malformado com sufixo conhecido, gere o .err da operação correta. A conferência sufixo/raiz deve funcionar também em produção, não só no ramo atual de homologação.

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

Uma base AACBS pequena para configuração/retornos/erros comuns é aceitável; mantenha seis tarefas concretas e não crie um framework genérico para todos os documentos.

Use Empresas.FindEmpresaByThread e a empresa dona da pasta; não procure outra empresa a partir do CNPJ do XML. Nas aberturas e no download, cnpj é uma STRING de oito dígitos. Confira a raiz com a matriz configurada, sem truncar silenciosamente um envio de 14 dígitos. Não invente CNPJ no XML de autenticar, situação ou link.

Delimite a submissão à PastaXmlEnvio da empresa AACBS e ao Temp correspondente ao fluxo real. Confira caminhos completos normalizados e o diretório correto; não use teste de prefixo de texto inseguro. MonitoraPasta pode atribuir índice 0 a arquivos da Pasta Geral: não autentique AACBS pela empresa 0 em nome de um arquivo dessa pasta. Rejeite submissão AACBS por Geral, Lote ou Contingência. Se o caminho genérico de Validar aceitar AACBS, faça somente validação offline, sem OAuth/transporte.

Estude a reivindicação/movimentação já feita pelo watcher para Temp. Garanta que falha de escrita do retorno, deleção, arquivamento, exceção após o POST ou reinício não cause segundo POST automático da mesma tentativa. Não copie o finally que simplesmente apaga o pedido e admite reenvio se a exclusão falhar. Use a fila e as pastas existentes; se necessário, um registro mínimo de tentativa/estado, sem banco ou scheduler, restrito às aberturas AACBS e gravado antes de invocar o serviço. Resultado ambíguo fica retido/quarentenado fora do reenvio automático, com indicação sanitizada ao ERP. Nova tentativa exige novo comando explícito, sem zerar estado anterior. Não descarte um retorno remoto já obtido porque falhou sua gravação local.

## 6. Configuração sem certificado e sem transporte paralelo

Crie TipoAplicativo.AACBS próprio; na árvore analisada, 18 era o próximo valor livre após NFeABI=17, com Nulo=100. Reconfira colisões e use um valor explícito livre, sem alterar ordinais persistidos. A inclusão é para cadastro AACBS dedicado, não habilitação automática em Todos. Teste coexistência do mesmo CNPJ com outros tipos de serviço e suas pastas/configurações isoladas.

Configure pela UI: CNPJ da matriz, ClientID e ClientSecret específicos de AACBS, ambiente e pastas úteis. Campos municipais Softplan existentes chamados ClientID/ClientSecret e AppID/Secret de eBank não são o armazenamento AACBS. Use propriedades específicas no ciclo existente de Empresa e mapeie em memória para Configuracao.ClientID e Configuracao.ClientSecret da DLL.

Persistência deve usar o XML de configuração de empresa existente, sem novo arquivo JSON/INI nem os arquivos .local do projeto DLL. Proteja o ClientSecret em repouso. ProtecaoPinCertificado.cs fornece padrão DPAPI LocalMachine, versionado e utilizável pelo aplicativo e serviço Windows na mesma máquina; adote propósito/entropia próprios de AACBS e não seu fallback legado para texto puro. Não invente criptografia reversível própria ou chave fixa. Considere os acessos da conta do serviço Windows e as permissões do arquivo; DPAPI LocalMachine não é, sozinho, isolamento por usuário. Não afirme que houve proteção de ACL sem implementá-la/verificá-la.

Use o padrão de cópia serializável no SalvarConfiguracao: não cifrar repetidamente a propriedade de runtime, não apagar segredo ao editar outro campo e não substituir parcialmente um par de credenciais numa falha. Carga corrompida/incompatível deve impedir envio com erro amigável, sem tratar o ciphertext como senha nem usar credencial de outra empresa. Configuração antiga sem AACBS continua carregando como antes.

O ClientSecret deve ser mascarado na UI, não retornar em XML de consulta de configurações nem aparecer em Console, logs, .err ou telemetria. DadosMudaramDaEmpresa atualmente imprime valores antigo/novo de propriedades por reflexão: suprima valores das propriedades sensíveis AACBS, inclusive persistidas, antes de introduzi-las. Teste edição/cancelamento/troca de empresa e recarga.

Ambiente suportado nesta entrega: **Produção Beta da Receita**, mapeado para TipoAmbiente.Producao (1). É independente da configuração de build Beta/_BETA do UniNFe. A DLL atual bloqueia Produção Restrita/Piloto por falta de rota qualificada. Não invente endpoint, não copie produção para homologação e não converta silenciosamente ambiente 2 em 1. UI deve informar o limite, e a validação de runtime deve recusar configuração não suportada antes de chamar a DLL.

Crie Configuracao nova por execução com o contexto da empresa; não compartilhe instância mutável entre tarefas/empresas. Use TipoDFe.AACBS e ambiente configurado, sem X509Certificado, PIN ou assinatura; a DLL resolve a configuração nacional AN. A UF cadastral não seleciona endpoint estadual. Reutilize ConfiguracaoApp.AplicarConfiguracaoProxy e timeout aplicável; HasProxy=false precisa continuar significando conexão direta. Não recrie proxy/auth/HTTP na tarefa.

Os serviços autenticados já obtêm/reutilizam token no cache da DLL. Não chamar Autenticar antes de cada arquivo, não pedir token em campo de UI e não preencher AACBSToken como bypass desnecessário. Autenticar explícito pode retornar XML válido com HttpStatusCode=0 quando usou cache; isso não é falha. ExpiresIn conserva a validade da emissão original. Não renovar e repetir automaticamente uma abertura após 401. O cache é em processo; não prometer que ele coordena todos os hosts/reinícios do UniNFe.

BaixarArquivoRetorno usa a URL assinada pela DLL, sem Bearer/certificado/credenciais de Receita no storage. Preserve a URL inteira, com query e escapes, e a expiração quando fornecida. Não faça download próprio.

## 7. UI, certificado e gates indiretos

Inclua AACBS na fonte de tipos do cadastro usada por FormNova e userConfiguracao_diversos. Não incluir na lista de pedido de StatusServico SEFAZ de DatasouceTipoAplicativo(true)/userPedidoSituacao: AACBS não possui essa operação.

Adapte ConfigurarAbas, Populate, Validar, Configurar, troca de serviço e gravação para mostrar apenas controles aplicáveis. Não obrigar certificado, PIN, CSC, responsável técnico, série fiscal, lote, DANFE ou contingência. Não mostrar nem validar controles de TXT, FTP, impressão, UniDANFE, impressora, pasta de PDF ou envio de cópia impressa. Não acionar OAuth ao abrir/salvar a tela.

No runtime, normalizar AACBS com UsaCertificado=false também no reload, não só no formulário. Empresa.BuscaConfiguracao hoje força certificado para tipos existentes; trate AACBS antes de procurar X509/PFX. O host Windows Service deve carregar a empresa sem certificado. ReconfigurarUniNFe/CadastrarEmpresa e allowlists literais de TipoAplicativo precisam reconhecer o novo tipo, sem criar por acidente um modo de configurar ClientSecret em XML ERP não protegido.

Nas seis operações, Processar.DeveCarregarPin deve retornar false. veCertificado=false em DirecionarArquivo sozinho não basta. Revise gates em ThreadControl, FileSystemWatcher e ThreadItem para assegurar que uma empresa AACBS não entra na coordenação A3. Preserve o comportamento dos demais tipos.

Não faça sonda genérica de internet/status como requisito anterior à operação AACBS: deixe o transporte da DLL reportar a falha real. EnviarArquivo não deve bloquear AACBS por tpEmis FS-IA, FS-DA, offline ou EPEC; são modos de emissão de outros documentos. Isso não autoriza a usar PastaContingencia como entrada AACBS.

Pastas: manter Envio/Temp, Retorno e Erro do fluxo de tarefas; Validar/Enviados/Backup somente quando realmente utilizados. Revise criação automática e validação de pastas ocultas para não exigir EnvioEmLote, Assinado, DownloadNFe, DANFE ou Contingência para AACBS. Preserve verificações de colisão e identidade da empresa.

## 8. Retorno ERP, dados sensíveis e erros

Sucesso de Executar com resposta de aplicação válida deve gravar o RetornoWSString oficial, mesmo se ele representar erro fiscal/OAuth ou HTTP diferente de 200. Não converter toda resposta 4xx em .err genérico. .err é para falha de arquivo/validação/configuração/transporte/retorno incompatível ou ausência de retorno validado; trate Result.ErroLocal/SEM_RETORNO sem inventar código da Receita. Não criar resposta de sucesso própria.

RetAutenticar contém access_token; RetConsultarLinkDownload contém URL assinada; o resultado do download contém dados fiscais. Eles são retornos XML operacionais necessários ao ERP e devem ser preservados no Retorno local autorizado da empresa. Não remover campos para fabricar outro contrato nem cifrar o XML de troca de forma que o ERP deixe de conseguir lê-lo. Documente acesso/retenção adequada dessas pastas e mantenha os valores fora de diagnósticos.

TaskAbst.XmlRetorno encaminha para GerarXML.XmlRetorno, que chama XmlParaFTP e possivelmente TXTRetorno. Para AACBS, entregue somente o XML local. FTP e TXT são proibidos neste domínio, inclusive quando as flags genéricas estiverem habilitadas. Faça adaptação restrita a AACBS ou opção interna que preserve o comportamento padrão dos outros serviços; não altere globalmente todos os retornos e não exponha opção de reativar esses recursos para AACBS. Também não encaminhe retornos ou erros a canais de mensagens.

AACBS não possui impressão via UniDANFE: não criar tarefas/botões de impressão, arquivos de comando do UniDANFE, processos de impressão, PDF ou despacho para TaskDanfe/TaskDanfeContingencia. A restrição precisa valer no runtime e no host Windows Service, não somente na visibilidade da UI, inclusive diante de campos de impressão antigos ou de outro tipo presentes na configuração. O resultado permanece XML; não produzir representação gráfica dele.

TFunctions.GravarArqErroServico formata exceções/inner exceptions, escreve logs e pode encaminhar mensagens e FTP. Não passe exceções AACBS brutas que possam conter XML, token, URL assinada ou credenciais. Produza erro sanitizado com operação, categoria, indicação de resultado indeterminado quando necessário e HTTP efetivamente conhecido. Garanta .err mesmo se mover o arquivo original para Erro falhar. Catches de Processar anteriores à tarefa precisam respeitar essa sanitização e o sufixo correto.

Não registrar request/response completo em trace ou evidências. Nunca usar configurações ou massas reais da integração da DLL, nem ler .local/aacbs. Todos os exemplos e testes devem usar valores sintéticos.

## 9. Testes e evidências de entrega

Crie testes em `source\UniNFe.Test\AACBS`, com fixtures sintéticas próprias. UniNFe.Test é net481/xUnit v2; não copiar o runner xUnit v3/net10 da DLL. Use TaskTestContextBase/TaskTestFixtureBase e os padrões de ContratosEDeteccaoTests e NFeABITestFixture como referência para empresa, thread, pastas e Processar.ProcessaArquivo. Restaure os estados estáticos após cada teste e serialize cenários que alterem Empresas/Propriedade.

Use um ponto de substituição interno pequeno, exclusivo de AACBS, para simular chamadas da DLL na fronteira das tarefas. O fluxo normal deve instanciar e executar os serviços reais da DLL. Não criar um modo de teste em produção que aceite sucesso fictício por XML/configuração e não habilitar acesso a endpoints alternativos. Teste as tarefas e o dispatcher efetivos, não apenas um helper isolado. A DLL já possui testes próprios de transporte/conversão; não refaça todos no consumidor.

Cobertura mínima:

1. Seis sufixos/retornos/erros, enum sem colisão, despacho de Processar, QName e versão, prefixo XML válido, nomes com trechos que confundiriam IndexOf, XML malformado e cruzamentos sufixo/raiz. Operações excluídas e famílias proibidas com zero chamadas.
2. Cada tarefa com entrada válida, retorno XML exato e erro local; abertura com tíquete/estimativa, situação PENDENTE e CONCLUIDA, erro/expiração, link/expiração opcional, download de débitos vazio e de créditos preenchidos. Retornos fiscais de erro continuam XML; falhas locais geram .err sanitizado.
3. Uma abertura não consulta situação/link automaticamente; pendência, 401, timeout e falha de escrita/movimentação não repetem o POST. Reentrada/fila/reinício de tentativa ambígua não reenviam. Não testar essas falhas gastando chamadas reais.
4. Duas empresas, mesmo CNPJ em outro TipoAplicativo, Pasta Geral com índice 0, arquivo no Temp correto e pasta errada: isolamento de credencial, ambiente, retorno e zero chamada no caso proibido.
5. Preservação de whitespace, CR/CRLF, Unicode, NI14 recebido integralmente e base8 enviada; use XMLs sintéticos derivados dos exemplos públicos, sem dados reais.
6. Cadastro/carregamento/edição/cancelamento e persistência das credenciais; segredo ausente em claro no arquivo, cifragem inválida recusada, parâmetros mantidos após editar outro campo, senha mascarada e ausência de valores em logs/reflexão/ERR. Sem certificado/PIN em UI, serviço e processamento.
7. Produção Beta explicitamente escolhida, ambiente não suportado recusado sem fallback, tpEmis de outro documento não bloqueia AACBS, proxy direto/manual/auto corretamente mapeado.
8. Ausência de conversão/retorno TXT, FTP, UniDANFE/impressão/PDF, uMessage/WhatsApp, diagnóstico ativo ou sondas extras no caminho AACBS, mesmo com opções genéricas da empresa ativas. Teste comandos legados de FTP/impressão/conversão colocados na entrada AACBS, sem namespace AACBS, para comprovar o bloqueio recíproco antes do dispatcher genérico. Use contadores/fakes dos pontos de saída para comprovar zero invocações, além de testar a UI sem esses controles. Não desabilitar tais recursos globalmente nos outros documentos.
9. Smoke de recursos do pacote realmente restaurado para os seis modelos e seus schemas/configurações. Não copiar XSD para fazer o teste passar.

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

Crie pelo menos os seguintes **nove pedidos XML**, cobrindo as seis operações e os dois fluxos completos:

| Arquivo na raiz de exemplos xml/AACBS | Conteúdo |
|---|---|
| exemplo-0001-ped-aacbs-autenticar.xml | Raiz autenticar, sem ClientID, ClientSecret ou token dentro do XML |
| debitos-0001-ped-aacbs-consultar-debitos.xml | Raiz consultarDebitos e cnpj com oito dígitos; sem webhook no fluxo básico |
| debitos-0002-ped-aacbs-consultar-situacao-solicitacao.xml | Raiz consultarSituacaoSolicitacao com tíquete sintético do fluxo de débitos |
| debitos-0003-ped-aacbs-consultar-link-download.xml | Raiz consultarLinkDownload com o mesmo tíquete de débitos |
| debitos-0004-ped-aacbs-baixar-arquivo-retorno.xml | Raiz baixarArquivoRetorno, tipoConsulta DEBITOS, base8, tíquete e URL sintética coerentes |
| creditos-0001-ped-aacbs-consultar-creditos.xml | Raiz consultarCreditos e cnpj com oito dígitos; sem webhook no fluxo básico |
| creditos-0002-ped-aacbs-consultar-situacao-solicitacao.xml | Raiz consultarSituacaoSolicitacao com tíquete sintético do fluxo de créditos |
| creditos-0003-ped-aacbs-consultar-link-download.xml | Raiz consultarLinkDownload com o mesmo tíquete de créditos |
| creditos-0004-ped-aacbs-baixar-arquivo-retorno.xml | Raiz baixarArquivoRetorno, tipoConsulta CREDITOS, base8, tíquete e URL sintética coerentes |

Todos os arquivos devem ter declaração XML UTF-8, o namespace AACBS e versao="1.00", ordem e tipos conforme os schemas embutidos. Use comentários XML breves explicando os campos e o que o ERP substitui; comentários não podem alterar o valor de uma tag ou introduzir campos fora do schema. Preserve zeros iniciais, por exemplo base sintética 00000001.

Crie também os nove XMLs de retorno correspondentes em `exemplos xml\AACBS\Retornos`, com o mesmo identificador e o sufixo -ret-aacbs-* definido na tabela de contratos. Use respostas sintéticas coerentes: tíquete/estimativa de abertura, situação concluída, link e download final; no download inclua um exemplo de débitos vazio e um de créditos preenchidos. O retAutenticar deve ter token claramente sintético e sem validade real. Use os exemplos tipados públicos da DLL como base, adaptando os identificadores de todo o fluxo em conjunto; não copie respostas reais protegidas. Não invente campos de erro ou sucesso.

As URLs devem usar domínio reservado de exemplo e parâmetros sintéticos, sem acesso real. Não colocar uma data de expiração já vencida que impeça o teste offline do modelo; omita a expiração opcional no exemplo básico ou controle o relógio no teste. Explique que o ERP deve substituir o tíquete e a URL de exemplo pelos obtidos em cada chamada real e preservar integralmente a URL assinada.

Adicione um README curto em `exemplos xml\AACBS` explicando a ordem dos arquivos, campos a substituir, configuração prévia da empresa e pastas de envio/retorno. Deixe claro que os XMLs sintéticos não podem ser enviados à Receita, que os retornos da subpasta Retornos são somente referências e que o ERP não deve copiar todos os pedidos de uma vez esperando que o UniNFe encadeie as operações. Não criar exemplos dos quatro serviços excluídos.

Faça um teste parametrizado que leia **os arquivos de exemplo efetivamente entregues**, valide todos os pedidos/retornos contra a DLL, confira correspondência nome/sufixo/raiz e reconstrua os pares de tíquete/base/família dos dois fluxos. Incluir os recursos via .csproj com cópia para o diretório de testes; não usar uma segunda massa divergente que deixe os exemplos do integrador sem validação.

Documente para o usuário/ERP: cadastro AACBS e credenciais, ambiente suportado, pastas, tabela dos seis contratos de arquivo, sequência manual por tíquete, XMLs de exemplo, estados pendentes/erro, arquivo vazio, dados sensíveis, e tratamento de tentativa ambígua. Deixe explícito que os quatro serviços excluídos não estão disponíveis e que AACBS não tem TXT, FTP ou impressão/UniDANFE. Siga a skill uninfe-documentacao, se disponível no repositório, e as instruções de docs/index.md, docs/_catalogo-documentacao.md e regeneração dos índices do viewer no AGENTS.

## 11. Organização da execução e aceite

Divida a execução em frentes: tarefas/dispatcher, configuração/UI e testes/documentação. Pode usar agentes em paralelo em arquivos distintos, com um responsável pelos enums/projetos/Processar e um único executor de builds/testes. Use modelo econômico para executar comandos definidos e revisão mais forte para credenciais, filas e compatibilidade. Não executar builds concorrentes no mesmo checkout.

Não pare depois da análise: implemente as seis operações, complete as ligações de UI/arquivo/configuração, execute as verificações e corrija problemas encontrados. Não introduza gates de aprovação para cada ajuste reversível já abrangido por este pedido. Se houver impedimento externo real, conclua o trabalho independente e informe exatamente o que falta, sem declarar entrega completa.

Ao entregar, apresente os arquivos principais, o contrato de nomes implementado, como configurar a empresa e executar um ciclo pelo ERP, comandos/resultados dos testes e builds, versão do pacote efetivamente usada e limitações preservadas. Faça revisão final independente das mudanças. Não fazer commit, push, publicação, alterações em configurações reais ou instalação de consumidor fora deste checkout sem solicitação específica.
