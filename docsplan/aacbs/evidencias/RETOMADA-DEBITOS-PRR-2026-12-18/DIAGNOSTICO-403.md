# Investigação do HTTP 403 de débitos PRR

Pesquisa pública e inspeção local, sem nova autenticação, POST fiscal, leitura de segredo ou alteração do cache/journal. A tentativa original permanece `AberturaAmbigua`, sem tíquete confirmado. Este diagnóstico não comprova ausência de processamento remoto.

## Conferências locais

- A DLL efetivamente usada pelo roteiro, `Exemplos/CSharp/bin/Debug/Unimake.Business.DFe.dll`, tem ProductVersion `20261214.1700.25+d0d4b904275773b9b643e6d7d01b4e6079408794`.
- A leitura somente do recurso embutido `Servicos.Config.AACBS.AN.xml` confirmou POST de débitos em `https://api.receitafederal.gov.br/prr-apuracao-cbs/v2/debitos/{cnpj}` para homologação. Produção permanece em `/apuracao-cbs/v2/debitos/{cnpj}`. Ambos configuram o emissor `https://api.receitafederal.gov.br/token`.
- O roteiro deriva o CNPJ-base pelos oito primeiros dígitos da matriz. `ConsultarDebitos.ExecutarOperacao` substitui esse valor no path e monta JSON com `urlRetorno`, vazio quando não informado. `EnviarFiscal` usa Bearer e `StringContent` JSON UTF-8; `Enviar` adiciona Accept application/json. O roteiro entrega o token persistido por `Configuracao.AACBSToken`.
- Não foi capturado um dump da requisição real. A conferência da montagem é por fonte, configuração embutida e evidência sanitizada da execução, sem exibir Authorization ou token.
- `RespostaAACBS.Abertura` aceita qualquer status 400–599 quando o corpo segue o objeto contratado com `codigoErro` e `mensagemErro`. Não existe rejeição apenas por ser HTTP 403. A incompatibilidade em `$` não permite reconstruir o corpo original nem identificar se era HTML, outro JSON ou outra estrutura.

## Fontes públicas e permissões

1. [Débitos CBS](https://docs.receitafederal.gov.br/apuracao-cbs/debito.html), versão 1.5 de 11/12/2026: publica exatamente a rota PRR embutida, CNPJ-base com oito dígitos, Bearer, Content-Type application/json e urlRetorno vazio sem webhook.
2. [Regras comuns](https://docs.receitafederal.gov.br/apuracao-cbs/guiaapiassincrona.html), versão 1.2 de 11/12/2026: exige credencial válida para o estabelecimento matriz e token de autenticação.
3. [Manual Receita Integra 1.4](https://cgibs.gov.br/upload/arquivos/202609/05164748-08-manual-de-integracao-tecnica-receita-integra-v-1-4.pdf), atualizado em 17/07/2026, página física 5: descreve 403 como token válido sem escopo/permissão para o recurso; erros podem vir do gateway ou backend. Isso orienta uma hipótese, sem determinar a causa desta resposta.
4. [Portal oficial do Piloto](https://www.gov.br/receitafederal/pt-br/acesso-a-informacao/acoes-e-programas/reforma-tributaria-do-consumo/piloto): para representantes, verificar procuração com `Piloto da CBS na Reforma Tributária sobre o Consumo` e poder específico `Gerar credenciais para acessar API` para geração da chave. Esses poderes não comprovam, isoladamente, autorização do recurso na credencial emitida.
5. [Comunicado oficial de credenciais](https://www.gov.br/receitafederal/pt-br/assuntos/noticias/2026/agosto/credenciais-de-acesso-as-api-da-reforma-tributaria-serao-atualizadas), atualizado em 16/10/2026: permite a mesma credencial entre APIs respeitando autorização por serviço; distingue `Consultar débitos de CBS` de `[Produção Restrita] Consultar débitos de CBS`. Conferir este último serviço no cadastro/consentimento da credencial usada, sem cancelar a chave atual apenas como experimento.
6. [Espelho Receita Integra de débitos](https://docs-integrarfb.estaleiro.serpro.gov.br/servicos/api_apuracao_assistida/debito/) ainda mostra versão 1.3 de 13/11/2026 e somente produção. Sua omissão de PRR não invalida a publicação mais recente do portal AACBS.

## Diagnóstico e próximos passos sem tráfego fiscal

Não foi encontrada divergência entre a URL de débitos PRR publicada e a configuração embutida na DLL testada, nem divergência evidente no formato de envio. Autenticação HTTP 200 comprova obtenção de token, mas não a autorização da credencial para débitos PRR do contribuinte.

A primeira verificação deve ser no portal do Piloto, no contexto da matriz: conferir o serviço de débitos com o prefixo Produção Restrita, a vinculação da credencial à matriz e os poderes do representante, quando aplicáveis. Não foi acessado cadastro autenticado e não se afirma que essas permissões estejam ausentes. Não há nome técnico de scope exigido na requisição documentado nas fontes consultadas que justifique inventar um parâmetro no POST /token.

Se estiver tudo habilitado, solicitar à Receita verificação da autorização e do roteamento PRR, correlacionando a tentativa de 18/12/2026 às 10:52:23 UTC (07:52:23 Brasília), operação débitos, HTTP 403. Não existe request ID remoto preservado; a correlação do roteiro é local. Pedir também reconciliação da tentativa antes de considerar outra abertura.

O token cifrado e a proteção da abertura indeterminada foram preservados. A validade do token continua limitada à expiração original; armazená-lo não estende sua duração. Nenhuma alteração funcional na DLL ou commit foi realizado nesta investigação.

## Complemento: telas fornecidas pelo DEV

As telas mostram o contexto da matriz em Produção Restrita e, na lista Serviços TLS, `Apuração de CBS (v2)` e `Apuração de CBS (v2) - P.Rest` marcados. O nome agrupado exibido pelo portal substitui, para orientação nessa tela, a busca pelo rótulo individual de débitos citado no comunicado antigo. A hipótese de falta de seleção baseada apenas na ausência daquele rótulo individual não está sustentada pelos prints. A imagem não comprova a propagação da autorização até o gateway.

O DEV confirmou que o par da tela coincide com o cadastro local. Foi tentada adicionalmente uma comparação offline por OCR da imagem com o PSCredential protegido. Ela foi inconclusiva: as melhores linhas reconhecidas apresentaram três diferenças para Client ID e duas para Client Secret, ambos com 32 caracteres; isso não distingue erros de OCR de diferenças reais. Não foi alterado o cadastro a partir de texto reconhecido automaticamente. Nenhum valor de chave, texto OCR ou imagem foi copiado para o repositório.

Nenhuma chamada HTTP foi efetuada nessa conferência. O token e o journal continuam preservados, inclusive a abertura sem tíquete. Nova abertura exige esclarecer a retomada diante da orientação anterior de não repetir resultado indeterminado; os prints não reconciliam a tentativa original.
