# Prompt — adaptar AACBS do UniNFe aos DARFs assíncronos

**Nota de 12/12/2026:** este prompt pertence a tarefa separada no UniNFe. O incremento PRR deste checkout não implementa consumidores nem executa os comandos abaixo. Conferir a seleção independente de ambiente, retomada e validação com pacote novo em [PENDENCIA-PRR-UNINFE.md](PENDENCIA-PRR-UNINFE.md); testes reais continuam pausados.

Implemente no UniNFe a integração dos DARFs RAD e PCONT conforme o novo contrato assíncrono já implementado na DLL Unimake.DFe. Analise o fluxo AACBS existente e entregue a adaptação completa: tarefas, identificação de arquivos, despacho, retomada local, retorno ao ERP, exemplos, documentação e testes offline.

Repositório de implementação: C:\projetos\github\UniNFe.
Solução: C:\projetos\github\UniNFe\source\uninfe.sln.
Pasta das tarefas AACBS: C:\projetos\github\UniNFe\source\NFe.Service\AACBS.

Considere o pacote Unimake.DFe já atualizado para o contrato descrito abaixo. A atualização do pacote fica sob minha responsabilidade e está fora desta tarefa. Não gerar pacote, publicar, alterar versões ou substituir referências NuGet. Não adicionar ProjectReference nem referência direta ao checkout da DLL.

Leia o AGENTS.md e as instruções aplicáveis do UniNFe. Preserve alterações externas, inclusive as existentes em .csproj e packages.config. Antes de editar, registre o estado inicial e delimite os trechos desta tarefa. Ao incluir arquivos nos projetos clássicos, altere somente os Compile Include necessários, preservando referências e versões.

Execute a implementação; não entregue apenas análise, plano ou duas classes sem integração. Não faça commit sem solicitação.

## 1. Escopo e decisões já tomadas

AACBS já funciona no UniNFe como integração transversal. Preserve essa arquitetura e acrescente as duas aberturas DARF.

| Operação UniNFe | Situação | Serviço da DLL em Unimake.Business.DFe.Servicos.AACBS |
| --- | --- | --- |
| TaskAACBSConsultarDebitos | Preservar | ConsultarDebitos |
| TaskAACBSConsultarCreditos | Preservar | ConsultarCreditos |
| TaskAACBSConsultarSituacaoSolicitacao | Ampliar documentação/cobertura para DARF | ConsultarSituacaoSolicitacao |
| TaskAACBSConsultarLinkDownload | Reutilizar para os quatro fluxos | ConsultarLinkDownload |
| TaskAACBSBaixarArquivoRetorno | Ampliar os ramos aceitos | BaixarArquivoRetorno |
| TaskAACBSGerarDarfAdquirente | Criar | GerarDarfAdquirente |
| TaskAACBSGerarDarfContribuinte | Criar | GerarDarfContribuinte |

O resultado deve ter sete operações por arquivo. Não criar serviços separados para consultar situação RAD/PCONT, obter seus links ou baixar cada família. Os novos modelos RetArquivoDarfAdquirente e RetArquivoDarfContribuinte são resultados, não serviços adicionais.

Continuam fora desta integração ConsultarPagamentos, ConsultarRecolhimentos e Autenticar como comando do ERP. Preserve a rejeição local dessas operações. Autenticação permanece auxiliar da DLL; o download usa sua URL assinada e não solicita token.

Este incremento substitui a antiga decisão do prompt inicial que excluía RAD/PCONT. Não reaplique aquela exclusão aos dois novos serviços. A dispensa de compatibilidade foi autorizada para o contrato DARF antigo; preserve os contratos de débitos, créditos e os demais fluxos já utilizados.

Decisões obrigatórias:

* Somente XML, sem conversão de TXT, retorno TXT, FTP, UniDANFE, impressão, download automático de PDF ou pagamento.
* AACBS deve continuar disponível para qualquer TipoAplicativo válido já configurado, em sua aba própria. Não criar TipoAplicativo.AACBS, tipo de empresa DARF ou cadastro paralelo.
* Não criar nova tela, novos campos persistidos ou autorização interativa por arquivo para RAD/PCONT. Chaves, PA, opção, valores e urlRetorno pertencem aos pedidos XML.
* Cada pedido executa uma operação explícita. O ERP guarda o tíquete e decide quando enviar a próxima etapa. Não criar polling, espera de horas, webhook receptor, scheduler ou encadeamento automático.
* Toda validação fiscal desta implementação será offline, com dados sintéticos, empresas e pastas temporárias e execução simulada. Não iniciar o aplicativo ou monitores com cadastros/pastas operacionais.
* Não chamar a Receita, autenticar com credenciais reais, emitir DARF, executar pagamento ou enviar mensagens externas. Não ler credenciais, tokens, configurações reais de empresas ou .local/aacbs.
* A RAD-01 histórica continua indeterminada. Não ler, migrar, excluir ou repetir seus registros. Qualquer teste real futuro depende da minha confirmação específica do cenário e dos parâmetros.

## 2. Fontes de contrato e divisão de responsabilidades

Use como referência de leitura, sem criar dependência ao checkout:

* DLL: C:\projetos\github\Unimake.DFe\source\.NET Standard\Unimake.Business.DFe.
* Serviços: Servicos\AACBS.
* Modelos: Xml\AACBS.
* XSDs: Xml\Schemas\AACBS.
* Validação: Xml\Validar\ValidarConfig.xml, Xml\Validar\ValidarEstruturaXML.cs e Validator\AACBS\AACBSValidator.cs.
* Contrato vigente: C:\projetos\github\Unimake.DFe\docsplan\aacbs\contratos\DARF.md e DARF-CAMPOS.csv.
* Guia e massas: C:\projetos\github\Unimake.DFe\docsplan\aacbs\uso\README.md e uso\exemplos.
* Entrega e limites: C:\projetos\github\Unimake.DFe\docsplan\aacbs\evidencias\DARF-ASSINCRONO-2026-12-09\ENTREGA.md.

Namespace dos modelos: Unimake.Business.DFe.Xml.AACBS.
Namespace XML: http://www.unimake.com.br/dfe/aacbs.
Versão XML Unimake: 1.00.

A DLL já faz OAuth, cache, transporte, JSON, parsing, validação e conversão para XML. UniNFe identifica o pedido, usa a configuração da empresa, executa o serviço e entrega o XML ao ERP. Não criar HttpClient, rotas CBS, montagem de Basic/JSON, parser fiscal, cópia paralela de schemas ou regras fiscais próprias no UniNFe.

## 3. Fluxo atual que deve ser reaproveitado

Analise os arquivos abaixo antes de alterar. A integração atual já tem os mecanismos necessários.

| Arquivo/ponto | Responsabilidade no incremento |
| --- | --- |
| source/NFe.Service/AACBS/TaskAACBSConsultarDebitos.cs e TaskAACBSConsultarCreditos.cs | Padrão das duas novas tarefas, com abertura: true |
| source/NFe.Service/AACBS/TaskAACBS.cs | Validação, configuração, execução, journal, recuperação, conferência de ramo e classificação de falhas |
| source/NFe.Service/AACBS/AACBSTentativa.cs | Lock, registro durável, integridade, estados e compatibilidade de leitura dos registros existentes |
| source/NFe.Service/AACBS/AACBSRetornos.cs | Captura da empresa, publicação atômica, .err sanitizado e arquivamento |
| source/NFe.Components/Enums.cs | Novos Servicos AACBS, preservando valores anteriores |
| source/NFe.Components/Propriedade.cs | TipoEnvio, ListaExtensoes e helper ExtensaoAACBS |
| source/NFe.Components/AACBSArquivos.cs | Mapeamento das operações, classificação pelo nome/QName e reconhecimento dos retornos |
| source/NFe.Service/Processar.cs | TentarClassificarAACBS, ProcessarAACBS, CriarTarefaAACBS e ReconciliarPedidoAACBS |
| source/NFe.Threadings/FileSystemWatcher.cs | Reivindicação para Temp, exclusão mútua, descoberta e reconciliação local |
| source/NFe.Threadings/ThreadControl.cs e ThreadControlEvents.cs | Workers e coexistência com o coordenador A3 |
| source/NFe.Settings/Empresa.cs | Snapshot de configuração, CNPJ matriz, contexto AACBS e identidade das tentativas |
| source/NFe.Settings/ConfiguracaoApp.cs | Proxy global e preservação da configuração AACBS |
| source/NFe.UI/Formularios/userConfiguracao_AACBS.cs e userConfiguracoes.cs | Aba transversal já pronta; preservar seu ciclo e configurações |
| source/NFe.Service/NFe.Service.csproj | Incluir os dois arquivos novos sem alterar referências externas |

AACBS é classificado antes do fluxo fiscal legado em Processar. A factory CriarTarefaAACBS é compartilhada com a reconciliação. Use esse caminho; não acrescente DARF indiscriminadamente aos switches fiscais, ao GravaErroERP legado ou às rotinas de emissão dos outros documentos.

O monitor já trata AACBS por seus helpers. Amplie os catálogos centrais e confirme o percurso real; altere o monitor somente onde houver necessidade demonstrada. Não criar outro monitor ou fila.

## 4. Contrato dos dois serviços de abertura

Crie TaskAACBSGerarDarfAdquirente e TaskAACBSGerarDarfContribuinte herdando de TaskAACBS, conforme as tarefas de abertura atuais.

Cada construtor deve informar:

* Servicos.AACBSGerarDarfAdquirente ou Servicos.AACBSGerarDarfContribuinte, no enum do UniNFe.
* Unimake.Business.DFe.Servicos.Servico.AACBSGerarDarfAdquirente ou AACBSGerarDarfContribuinte, no enum da DLL.
* Raiz gerarDarfAdquirente ou gerarDarfContribuinte.
* abertura: true, obrigatoriamente.

CriarServico deve instanciar a classe correspondente da DLL com o XML original e Configuracao, seguindo o padrão existente. Preserve a leitura segura, sem DTD/entidades externas, e o texto significativo. Não criar outra base de serviços.

Adicione os dois valores a Servicos e TipoEnvio sem renumerar os existentes. Registre as extensões pelo helper ExtensaoAACBS, amplie AACBSArquivos.TiposEnvio e a factory de tarefas. Retire RAD/PCONT da lista de operações expressamente excluídas. Mantenha autenticar/pagamentos/recolhimentos rejeitados. Atualize mensagens que mencionam somente cinco contratos, preferencialmente evitando contagem fixa.

### RAD — GerarDarfAdquirente

* cnpj é texto com oito dígitos ASCII, incluindo zeros iniciais, e deve corresponder à base da matriz configurada na aba AACBS.
* chaveDFE/item contém de 1 a 99 chaves textuais de 44 caracteres, sem duplicadas e na ordem do pedido.
* opcaoPagamento é global para o lote: PAGAMENTO_TOTAL ou PAGAMENTO_PARCIAL.
* No parcial, valorDarfParcial/item tem um valor para cada chave, na mesma ordem. No total, o grupo parcial é omitido.
* urlRetorno é opcional. Ausente ou vazio, a DLL transmite string vazia.
* Não recuperar o formato antigo Solicitacoes, o array de objetos do POST nem o CNPJ de 14 dígitos no pedido.
* Não adicionar validação própria de chave numérica/dígito verificador, mínimo local de R$ 10,00, saldo ou recomposição do principal. O contrato e a elegibilidade são tratados pela DLL/Receita.

### PCONT — GerarDarfContribuinte

* cnpj também é a base de oito dígitos.
* pa usa MM/yyyy.
* opcaoPagamento admite total ou parcial.
* No parcial, valorDarfParcial é um campo escalar obrigatório na raiz. No total, ele é omitido.
* urlRetorno segue o mesmo comportamento do RAD.

A validação existente de TaskAACBS usa ValidarEstruturaXML.ValidarServico da DLL antes da reserva da abertura. Reaproveite-a para schema e conteúdo; não duplique as regras dos dois contratos no UniNFe.

## 5. Arquivos públicos de pedido, retorno e erro

Mantenha os cinco contratos atuais. Acrescente exatamente:

| Operação | Envio | Retorno XML | Erro |
| --- | --- | --- | --- |
| RAD | -ped-aacbs-gerar-darf-adquirente.xml | -ret-ped-aacbs-gerar-darf-adquirente.xml | -ret-ped-aacbs-gerar-darf-adquirente.err |
| PCONT | -ped-aacbs-gerar-darf-contribuinte.xml | -ret-ped-aacbs-gerar-darf-contribuinte.xml | -ret-ped-aacbs-gerar-darf-contribuinte.err |

Exemplo: rad-0001-ped-aacbs-gerar-darf-adquirente.xml produz rad-0001-ret-ped-aacbs-gerar-darf-adquirente.xml ou o .err correspondente.

Preserve todo o identificador ERP, retirando somente o sufixo final confirmado. Use os helpers AACBS existentes, sem heurísticas genéricas que cortem -ped, -ret ou -env no identificador. Não introduzir filtro novo sobre o conteúdo de identificadores já aceitos. Nos exemplos e testes, use identificadores sintéticos/opacos, sem CNPJ, chave DF-e, token ou tíquete; na documentação, recomende IDs sem dados protegidos, pois nomes de arquivos aparecem em logs.

Confronte nome, raiz, namespace e versão antes de executar. Preserve prefixos XML válidos e o tratamento de arquivo vazio/malformado. Uma raiz de retorno jamais pode iniciar serviço; o fato de o nome conter -ret-ped-aacbs- não basta para classificá-lo, pois o identificador pode terminar em -ret.

TXT dos novos serviços deve produzir rejeição local, sem conversão nem autenticação. Um marcador AACBS no nome de uma pasta ou dentro do identificador de outro serviço não deve sequestrar um pedido de outro documento.

## 6. Recibo, acompanhamento e download

As novas aberturas devolvem retGerarDarfAdquirente e retGerarDarfContribuinte. Em HTTP 201, Result contém TiqueteSolicitacao e TEASegundos; -1 indica estimativa desconhecida. Esse retorno confirma somente a abertura.

Fluxo de responsabilidade do ERP:

1. Enviar um pedido de abertura RAD ou PCONT.
2. Guardar o recibo/tíquete, a família, o CNPJ base, o ambiente e o contexto de acesso.
3. Enviar ConsultarSituacaoSolicitacao quando decidir acompanhar.
4. Em CONCLUIDA, enviar ConsultarLinkDownload para o mesmo tíquete.
5. Enviar BaixarArquivoRetorno com o contexto, a URL e a expiração quando conhecida.
6. Interpretar o XML final e o cdRetorno, verificando os grupos efetivamente presentes.

Situação e link continuam recebendo somente seu XML original com tíquete. Não acrescentar CNPJ/família a esses contratos nem tentar inferi-los do texto do tíquete. O snapshot da empresa protege uma execução; o journal local não comprova vínculo entre todas as fases. Documente a responsabilidade do ERP por manter o contexto correto, sem prometer correlação que o código não faz.

Amplie TaskAACBS.RamoRetorno e os caminhos de recuperação de respostas para aceitar somente estas quatro famílias neste consumidor:

| tipoConsulta do pedido | Filho esperado de retBaixarArquivoRetorno | Propriedade Result da DLL |
| --- | --- | --- |
| DEBITOS | retArquivoDebitos | ArquivoDebitos |
| CREDITOS | retArquivoCreditos | ArquivoCreditos |
| DARF_ADQUIRENTE | retArquivoDarfAdquirente | ArquivoDarfAdquirente |
| DARF_CONTRIBUINTE | retArquivoDarfContribuinte | ArquivoDarfContribuinte |

PAGAMENTOS, RECOLHIMENTOS e tipos desconhecidos continuam rejeitados. Não liberar indiscriminadamente todo valor de TipoConsultaAACBS da DLL.

O retorno continua sendo o envelope retBaixarArquivoRetorno entregue pela DLL, com o filho correspondente. Não substituí-lo pelo filho isolado, por JSON, PDF, base64, outro envelope ou um arquivo por chave do lote RAD. Não criar sufixo de download específico para cada família.

No arquivo DARF não há ni/apuracao como nas consultas. Não aplicar a regra de NI das consultas a DARF. O tíquete deve corresponder ao pedido; use a validação da DLL e confira o ramo esperado no fluxo normal e na recuperação local.

O arquivo final contém cdRetorno e o resultado ou erro fiscal. HTTP 200 do storage, sozinho, não confirma geração. Para DARF_GERADO, PCONT exige Darf e InformacoesPagamento; RAD permite ausência de um ou ambos os grupos conforme seu schema. Entregue fielmente o que a DLL validou, sem criar campos ou afirmar que uma guia está completa.

Preserve chavePIX, codigoBarras, linkDarfPDF, principal, multa/juros quando aplicáveis, total, decimais e a variante recebida dataMaximaPagamento ou dataVencimento. Não somar valores, arredondar, normalizar URLs ou converter números monetários em double. O resultado RAD é global para o lote.

O serviço de download da DLL já usa a URL assinada integral sem Bearer, cookies ou redirects e respeita expiração conhecida. Reutilize-o, inclusive na execução de DARF. Não buscar o PDF de linkDarfPDF.

## 7. Retomada, concorrência e diagnóstico

As novas tarefas devem passar pela abertura existente de TaskAACBS, com lock e registro durável anterior à chamada. Preserve AACBSTentativa, o formato AACBS-R2, a leitura legada, a verificação de integridade e a publicação atômica de AACBSRetornos.

Uma redescoberta, reinício, falha de gravação do retorno, falha de movimentação/exclusão ou repetição do mesmo arquivo não pode iniciar outro POST. Recupere o desfecho local já obtido. Resultado sem confirmação fica indeterminado e preservado para reconciliação.

Não alterar identidade da empresa, hash dos registros ou nomenclatura das tentativas para forçar uma nova execução. Um identificador de arquivo diferente pode provocar outra abertura; não tratá-lo como garantia de idempotência fiscal remota.

Revise a mensagem de TaskAACBS.Reconciliar que hoje orienta enviar novo pedido com outro identificador quando não recupera registro. Para as aberturas DARF, uma interrupção sem resultado não autoriza outra emissão. Mantenha orientação de conciliação, sem sugerir troca automática de ID, e use ResultadoIndeterminado|true quando não for possível excluir envio/processamento anterior. Preserve o comportamento dos outros serviços fora do necessário.

Os intervalos de reconciliação e descoberta do watcher são locais. Não transformá-los em consultas remotas de situação. Preserve a proteção das pastas AACBS/Temp na limpeza e dos registros de abertura ou não entregues.

Retorno reconhecido de aplicação continua XML:

* Abertura com CodigoErro, MensagemErro e DadosInvalidos.
* Situação ERRO ou EXPIRADA.
* Arquivo final com CdRetorno de erro, Mensagem e DadosInvalidos textuais, inclusive em HTTP 200.

Na abertura/situação, DadosInvalidos é estruturado por campo, valor e tipo texto/número; no arquivo final é uma lista textual. Preserve o XML sem achatar os dois formatos, perder presença de grupos vazios ou transformar esses erros em .err genérico.

.err é para rejeição local, autenticação, transporte ou contrato incompatível. Preserve categoria, HTTP conhecido, código OAuth sanitizado e separação entre HTTP da autenticação e HTTP fiscal. Uma falha OAuth anterior ao POST não confirma envio fiscal. Uma falha técnica posterior ao possível envio exige conservar a ambiguidade.

Use AACBSRetornos e a classificação já existente, sem imprimir exceção bruta, corpo remoto, cabeçalhos, ClientID/ClientSecret, token, tíquete, URL assinada/query ou dados da guia em logs/diagnósticos. Não acrescentar retentativa em 401/403/429, timeout ou erro de parsing. Não presumir para DARF a cota diária publicada para consultas.

## 8. Configuração e isolamento a preservar

A aba já é transversal e contém tudo que o incremento precisa. Preserve:

* CNPJ da matriz de 14 dígitos no cadastro e uso dos oito primeiros somente como base dos pedidos, sem truncar silenciosamente um XML inválido de 14 dígitos.
* Ambiente AACBS próprio, independente do ambiente do documento fiscal principal.
* ClientSecret protegido pelo mecanismo DPAPI existente, mascaramento e preservação de segredo ilegível até correção pela UI.
* Carga, salvamento atômico, clones/snapshots e identidade persistente das tentativas.
* Bloqueio de leitura/escrita dos campos AACBS pelos serviços administrativos de arquivo e sua omissão na consulta de informações.
* Proxy global via CriarConfiguracaoAACBS/AplicarConfiguracaoProxy; sem criar proxy DARF ou herdar proxy do sistema quando desativado.
* Empresa dona da pasta e destino capturados para a execução, inclusive se o cadastro mudar durante a chamada.

Use Envio/Temp da empresa. Não buscar credenciais em outra empresa pelo CNPJ do XML nem usar a empresa 0 por engano em pedido da Pasta Geral. Preserve a rejeição de Geral, Validar, Lote, Contingência e origens conflitantes. A validação offline de modelos/testes não autoriza executar serviços a partir de PastaValidar.

AACBS não depende do certificado ou do PIN A3 do documento principal. Preserve seu processamento durante espera A3 de outro serviço, sem alterar semáforos, regras de certificado ou funcionamento dos demais documentos.

Não copiar para os novos serviços os efeitos de TXT, FTP ou impressão das tarefas fiscais genéricas, mesmo que essas opções estejam habilitadas na empresa.

## 9. Modelos XML de uso

Atualize C:\projetos\github\UniNFe\exemplos xml\AACBS, preservando a estrutura de pedidos na raiz e respostas em Retornos.

Crie dois ciclos completos sintéticos, um RAD e um PCONT:

* rad-0001-ped-aacbs-gerar-darf-adquirente.xml e seu recibo em Retornos.
* rad-0002-ped-aacbs-consultar-situacao-solicitacao.xml e seu retorno.
* rad-0003-ped-aacbs-consultar-link-download.xml e seu retorno.
* rad-0004-ped-aacbs-baixar-arquivo.xml e o envelope final com retArquivoDarfAdquirente.
* pcont-0001-ped-aacbs-gerar-darf-contribuinte.xml e seu recibo em Retornos.
* pcont-0002-ped-aacbs-consultar-situacao-solicitacao.xml e seu retorno.
* pcont-0003-ped-aacbs-consultar-link-download.xml e seu retorno.
* pcont-0004-ped-aacbs-baixar-arquivo.xml e o envelope final com retArquivoDarfContribuinte.

Todos os retornos usam <identificador>-ret-ped-aacbs-<operacao>.xml. Inclua também pedidos exemplificativos de pagamento parcial RAD e PCONT com seus recibos, usando identificadores diferentes dos ciclos de pagamento total.

Mantenha coerentes família, base, tíquete, URL e expiração dentro de cada ciclo. Use somente dados sintéticos, sem copiar CNPJ, chave de NF-e ou parâmetros da RAD-01. As massas da DLL são referência de estrutura; não enviar exemplos à Receita.

Nos pedidos de download, mantenha um comentário XML informando que urlAssinadaExpiraEm é opcional, mas, quando vier no retConsultarLinkDownload, é recomendado copiar o mesmo valor para o pedido de baixa. Preserve query/escapes e represente & como &amp; no XML.

Atualize o README com os quatro fluxos, os sete serviços, os modelos total/parcial e a responsabilidade do ERP por cada etapa. Não incluir autenticação por XML, TXT, pagamentos/recolhimentos ou exemplos de PDF/pagamento automático.

## 10. Testes offline e validação

Amplie source/UniNFe.Test/AACBS reaproveitando AACBSTestFixture, a coleção AACBS Serial e TaskAACBS.ExecutarServico. Use as fixtures de monitoramento já existentes e suas pastas temporárias. Restaure delegates/estado global ao finalizar cada teste. Não criar testes que usem configurações reais ou transporte de rede.

Pontos existentes que precisam de ajuste:

| Teste/arquivo | Adaptação |
| --- | --- |
| AACBSModelosTests | Hoje fixa cinco operações e oito pedidos/retornos; passar a validar os sete serviços e todos os modelos realmente adicionados |
| AACBSModelosTests — download | Separar o contrato DARF do pressuposto ni/apuracao dos arquivos de consulta |
| AACBSProcessamentoTests.Operacoes | Incluir as duas aberturas e continuidade/download RAD/PCONT |
| AACBSRejeicaoERetomadaTests | Retirar somente RAD/PCONT dos serviços proibidos; manter demais rejeições |
| DownloadRejeitaFamiliasForaDoContrato | Aceitar os dois tipos DARF e continuar recusando pagamentos/recolhimentos/desconhecidos |
| DownloadRejeitaEnvelopeDeFamiliaDiferenteDaSolicitada | Cruzar RAD/PCONT e DARF/débitos/créditos |
| AACBSContextoRetornoTests | Novas aberturas e downloads preservando destinos e recuperando XML sem nova execução |
| AACBSMonitoramentoTests | Novas operações no watcher, reinício/reconciliação sem replay e coexistência com A3 |
| AACBSClassificacaoArquivosTests e AACBSClassificacaoTransporteTests | Classificação, nomes, rejeições, autenticação auxiliar e HTTP sem regressão |
| AACBSConfiguracaoTests | Manter verdes persistência, proteção do segredo, isolamento e administração por arquivo |

Cubra, com as massas/fixtures e o menor conjunto de testes significativo:

1. Registro e despacho das sete operações, sufixos corretos, identificadores com -ped/-env/-ret e XML retornado preservado integralmente.
2. RAD total/parcial e PCONT total/parcial: opção global, listas ordenadas/paralelas, PA, valor zero e precisão decimal permitida pelo contrato.
3. Rejeição antes da execução por CNPJ/base incompatível, lote fora dos limites, chave inválida/duplicada, parcial ausente/cardinalidade divergente, PA, raiz, namespace, versão ou família inválidos.
4. Recibo com tíquete/estimativa, inclusive -1, erro estruturado de abertura e todas as situações relevantes, sem guia no recibo e sem encadeamento.
5. Envelope final da família correta; erros de aplicação como XML, dados estruturados na situação e lista textual no arquivo.
6. RAD com grupos opcionais ausentes conforme contrato e PCONT com seus grupos obrigatórios; não exigir ni em DARF.
7. Preservação de variantes de data, decimais, PIX/código de barras/link sintéticos, URLs longas com mais de 255 caracteres, query/escapes e expiração opcional. Cubra também a falha por URL com expiração conhecida já vencida, preservando o tíquete sem nova abertura ou renovação automática; isso é diferente da situação remota EXPIRADA.
8. Falhas de contrato/HTTP/transporte, autenticação auxiliar reconhecida ou técnica e diagnóstico sanitizado, sem transferir o HTTP OAuth para a operação fiscal.
9. Para ambas as aberturas, repetição do mesmo identificador, timeout/resultado indeterminado, falha de publicação/movimentação, registro truncado/adulterado, reinício e recuperação sem segundo POST.
10. Família correta também na recuperação de .entrega/cópia local, mesmo após troca de cadastro durante a execução.
11. Rejeição TXT e origens proibidas sem executar o serviço; ausência de FTP/TXT/UniDANFE mesmo com opções genéricas habilitadas; coexistência com os outros documentos e A3.

Assert.Single(Chamadas), zero chamadas na rejeição/recuperação e preservação literal do retorno devem provar o fluxo da aplicação. O delegate da fixture não prova autenticação HTTP ou tráfego real da DLL; não apresentar esses testes como validação operacional da Receita. Reaproveite os contratos/validações do pacote para os testes de modelos.

O projeto UniNFe.Test usa xUnit v2 e net481. Não copiar o comando do runner xUnit v3 da DLL. Execute a suíte AACBS focada e os builds relevantes, por exemplo, a partir da raiz:

~~~powershell
dotnet test source/UniNFe.Test/UniNFe.Test.csproj -c Debug --no-restore --filter "FullyQualifiedName~UniNFe.Test.AACBS"
dotnet build source/uninfe.sln -c Debug --no-restore
dotnet build source/uninfe.sln -c Beta --no-restore
dotnet build source/uninfe.sln -c Release --no-restore
~~~

Use MSBuild do Visual Studio se exigido pelos projetos clássicos. Execute os builds sequencialmente: há projetos que compartilham bin\Release entre configurações. Registre ferramenta, configuração e resultado efetivos; não reaproveite um binário Debug como prova de Beta ou Release. Não rode toda a suíte sem necessidade demonstrada.

## 11. Documentação e entrega

Use a skill de documentação do UniNFe indicada em seu AGENTS.md. Atualize somente documentação comprovada pela implementação:

* docs/servicos/aacbs/consulta-debitos-creditos.md: ampliar o guia para incluir DARF, preservando o caminho e a âncora configuracao-da-empresa usada por links existentes.
* docs/servicos/aacbs/consultar-situacao-solicitacao.md e consultar-link-download.md: continuidade DARF e erros estruturados, sem novos campos de entrada.
* docs/servicos/aacbs/baixar-arquivo-retorno.md: quatro famílias aceitas, ramos e erros finais, sem tratar ni/apuracao como campos universais.
* Novas páginas gerar-darf-adquirente.md e gerar-darf-contribuinte.md em docs/servicos/aacbs, com os sufixos, estruturas e modelos implementados.
* docs/configuracao/telas-cadastros-configuracoes.md: ampliar a finalidade da aba AACBS sem inventar controles.
* exemplos xml/AACBS/README.md, docs/index.md e docs/_catalogo-documentacao.md.

Regere os índices oficiais do viewer conforme o AGENTS.md, executando node viewer/build-docs-index.js dentro de docs quando houver alterações documentais, e inclua os artefatos resultantes no conjunto da entrega.

Explique que o fluxo termina na entrega do XML final ao ERP. A geração e a disponibilidade real não foram comprovadas por esta implementação offline. Não afirmar que os 404 foram resolvidos, que a RAD-01 foi reconciliada ou que houve emissão/pagamento.

Se usar agentes, divida por arquivos: um para tarefas/fluxo, outro para testes e outro para modelos/documentação. Coordene mudanças em TaskAACBS, fixtures e catálogos para não haver edição concorrente no mesmo arquivo. Builds com saída compartilhada ficam com um único executor.

Ao finalizar, informe:

* As sete operações disponíveis e as duas novas, com sufixos de pedido/retorno/erro.
* Os quatro ramos de download aceitos e um exemplo de ciclo RAD e PCONT.
* Arquivos alterados e decisões relevantes de retomada/resultado indeterminado.
* Testes e builds executados com resultados e limitações reais.
* Confirmação de que as alterações externas foram preservadas e de que não houve chamadas à Receita, credenciais reais, emissão, pagamento, publicação ou commit.

Conclua a implementação e a validação offline autorizadas. Não pare após criar as tarefas sem integrar exemplos, documentação, dispatcher, recuperação local e testes.
