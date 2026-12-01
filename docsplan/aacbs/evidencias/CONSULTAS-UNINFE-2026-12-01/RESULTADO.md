# Conferência de consultas do UniNFe com a DLL — 01/12/2026

## Escopo e proteção dos dados

O DEV pediu a análise dos pedidos de `C:\Users\Wandrey\OneDrive\Downloads\AACBS`, dos retornos em `D:\testenfe\Retorno` e uma comparação direta pela DLL. Foram analisados oito pedidos e nove retornos XML AACBS, sem copiar seu conteúdo fiscal para o repositório nem expor CNPJ, tíquete, URL assinada, query, credenciais ou token.

Foram reaproveitados os tíquetes e as URLs dos resultados existentes. A prova remota foi a execução de `BaixarArquivoRetorno` uma vez por família, com o texto original dos dois pedidos de download apresentados pelo DEV. Os resultados intermediários foram conferidos nos arquivos do UniNFe; situação e link não foram consultados novamente. Não houve abertura nova, autenticação, consulta de outra família ou emissão de DARF. Isso preserva o resultado da mesma solicitação, em vez de criar outra janela incremental.

## Coerência do fluxo apresentado

| Família | Abertura | Acompanhamento | Link e contexto | Arquivo final do UniNFe |
|---|---|---|---|---|
| Créditos | Tíquete e estimativa presentes | CONCLUIDA | Tíquete, base e URL coerentes | Apuração presente, zero itens |
| Débitos | Tíquete e estimativa presentes | EM_PROCESSAMENTO e depois CONCLUIDA | Tíquete, base e URL coerentes | Apuração presente, zero itens |

Em cada família, o tíquete coincide entre a abertura, os pedidos de situação/link/download e o arquivo final. A URL do pedido de download coincide integralmente com a resposta de link. As duas famílias têm tíquetes e URLs próprios, e o ni final corresponde à base do pedido. A ausência de CNPJ nos pedidos de situação e link está de acordo com os modelos, que recebem somente tíquete.

Os 17 XMLs foram validados offline contra os XSDs locais correspondentes à raiz e à versão: oito pedidos e nove retornos válidos, zero erros e zero avisos. O resolvedor foi pré-carregado somente com os schemas locais, sem fallback para rede; as referências include/import/schemaLocation foram previamente conferidas como locais. Nenhum XML precisou ser alterado.

## Comparação real com a DLL

DLL Release do checkout: AssemblyVersion/FileVersion `2026.11.30.1712`, arquivo `source/Unimake.DFe/Compilacao/Release/netstandard2.0/Unimake.Business.DFe.dll`, SHA-256 `7E906DDC43F515D65ADB7BC93B56CD705816C4D75E0823E2D4C0BCDED353B88E`. Execução em processo PowerShell 7.6 novo, com o carregador oficial de assembly e dependências do roteiro local. Nenhuma credencial foi lida para esses downloads: a DLL usa a URL assinada sem Bearer, Basic ou certificado de cliente.

| Família | Início em Brasília | Fim em Brasília | HTTP | Entradas de transporte | Períodos | Registros | XML igual ao UniNFe |
|---|---|---|---|---|---|---|---|
| Créditos | 01/12/2026 10:46:28.2653004 UTC−03 | 10:46:28.6742164 UTC−03 | 200 | 1 | 0 | 0 | Sim |
| Débitos | 01/12/2026 10:46:28.6957458 UTC−03 | 10:46:28.8711335 UTC−03 | 200 | 1 | 0 | 0 | Sim |

A comparação usou igualdade ordinal entre `RetornoWSString` da DLL direta e o texto do XML correspondente salvo pelo UniNFe. Nas duas famílias houve igualdade integral, não apenas de contagens. Tíquete e base também foram conferidos após a desserialização. O canal de observação confirmou uma entrada de transporte por download. As duas execuções passaram pelas validações de envio e retorno do serviço da DLL.

## Significado da apuração vazia

A documentação oficial de [débitos](https://docs.receitafederal.gov.br/apuracao-cbs/debito.html) e [créditos](https://docs.receitafederal.gov.br/apuracao-cbs/credito.html), seções 3 e 5, prevê consultas incrementais e `apuracao: []` quando não houver itens que atendam à janela aplicável. Havendo consulta concluída nos últimos três meses, a janela considera inclusões e atualizações desde a mais recente, limitada aos últimos oito dias. Sem consulta concluída nesse período, a busca começa no primeiro dia do mês corrente. A [FAQ, seção 13](https://docs.receitafederal.gov.br/apuracao-cbs/faq.html), exige que a consulta anterior tenha concluído sem erro.

O retorno vazio é compatível com esse contrato e não significa saldo fiscal zero, inexistência de operações ou ausência de créditos históricos. O arquivo antigo com 27 créditos não precisa reaparecer integralmente em uma consulta incremental posterior. Isso é uma explicação compatível com o histórico, não uma comprovação da janela exata escolhida pelo servidor nestes tíquetes. A documentação consultada não esclarece a composição completa da chave do marcador anterior, portanto não se afirma que trocar a credencial ou o consumidor reinicia a consulta.

No parser da DLL, `apuracao` é obrigatoriamente lida como array e todos os itens são percorridos. Array ausente ou incompatível causaria falha de contrato; array vazio produz a lista vazia admitida pelos schemas. Os dois XMLs finais foram também validados offline contra o XSD atual de `retBaixarArquivoRetorno`, sem erros ou avisos.

## Observação sobre os pedidos de download

Os retornos de link informam `urlAssinadaExpiraEm`, mas os dois pedidos de download apresentados omitem essa tag opcional. As URLs estavam válidas, inclusive na comparação direta. Recomenda-se copiar também a expiração recebida para permitir que a DLL recuse localmente um link expirado antes do transporte. A omissão não explica a apuração vazia nem invalida os arquivos analisados.

Após autorização do DEV, a tag foi incluída nos dois pedidos de download de sua pasta Downloads/AACBS, copiando exatamente o valor do retorno de link da respectiva família. URL assinada, tíquete, CNPJ e tipoConsulta foram preservados e conferidos em memória. Os dois arquivos ajustados passaram no schema embutido da DLL antes da substituição local. A alteração foi exclusivamente local, sem reenvio, autenticação ou novo download; os XMLs de retorno permaneceram intactos.

## Conclusão

Os fluxos apresentados são coerentes e os arquivos finais vazios foram reproduzidos diretamente pela DLL para os mesmos resultados remotos. Não foi constatada perda de conteúdo na gravação do UniNFe. A prova não abre consulta nova nem comprova o histórico fiscal completo do contribuinte. Após a comparação, somente os dois pedidos locais de download receberam a tag opcional de expiração, conforme autorização do DEV. Os demais arquivos do DEV, os retornos, as configurações do UniNFe e os estados de tentativa permaneceram sem alteração.
