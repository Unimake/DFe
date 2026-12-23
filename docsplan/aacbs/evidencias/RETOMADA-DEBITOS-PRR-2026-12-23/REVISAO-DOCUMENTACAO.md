# Revisita à documentação pública — 23/12/2026

Pesquisa solicitada pelo DEV após os testes de débitos PRR 403 e Produção 503. Somente navegação pública: nenhuma autenticação, abertura, leitura de token/credencial ou alteração do cache.

## Contrato de débitos e autenticação

- [Débitos CBS](https://docs.receitafederal.gov.br/apuracao-cbs/debito.html): histórico permanece na versão 1.5 de 11/12/2026. Permanecem as rotas `/apuracao-cbs/v2/debitos/{cnpj}` e `/prr-apuracao-cbs/v2/debitos/{cnpj}`, CNPJ-base com oito dígitos, POST, Bearer, JSON e `urlRetorno` vazio sem webhook. Não foi encontrada orientação nova que demande trocar o envio utilizado.
- [Guia assíncrono](https://docs.receitafederal.gov.br/apuracao-cbs/guiaapiassincrona.html): versão 1.2 de 11/12/2026. Mantém credencial da matriz, token, fluxo com tíquete, quatro aberturas/dia por credencial/API e demais regras já consideradas. As regras de allowlist tratam do recebimento do webhook pelo cliente; não documentam um novo cadastro de IP de saída como requisito para abrir consulta sem webhook.
- [FAQ](https://docs.receitafederal.gov.br/apuracao-cbs/faq.html): confirma webhook opcional, corpo vazio nesse campo e fluxo com tíquete. Não foi localizada solução específica para os HTTP 403/503 observados.
- [Guia de credenciais Receita Integra](https://docs-integrarfb.estaleiro.serpro.gov.br/gerando_credenciais/): agora exibe data de 18/12/2026 e orienta Portal de Serviços da Receita Federal → Negócios → Controle de Acesso → Acessar → Gerar Credencial de Acesso para API. Antes, o guia consultado indicava o portal consumo.tributos.gov.br. Mantém POST `https://api.receitafederal.gov.br/token`, client_credentials, validade de uma hora e Bearer. Seu exemplo usa credenciais no formulário, como já ocorria na consulta anterior; isso não é novidade identificada nesta revisão e não justifica atribuir o 403 fiscal à montagem Basic que obteve HTTP 200. Não foi encontrada ordem para regenerar a chave atual ou adicionar scope na chamada fiscal.

## Avisos operacionais

1. [Liberação das APIs, Receita Federal](https://www.gov.br/receitafederal/pt-br/assuntos/noticias/2026/dezembro/liberadas-novas-apis-para-apuracao-de-cbs/), publicado em 11/12 e atualizado em 14/12: anuncia as consultas e DARFs para PRR e Beta; não esclarece as recusas atuais do contribuinte.
2. [Fechamento de Beta a partir de 14/12](https://www.gov.br/receitafederal/pt-br/assuntos/noticias/2026/dezembro/reforma-tributaria-do-consumo-ambiente-beta-da-cbs-sera-fechado-a-partir-de-14-de-dezembro-para-preparar-entrada-em-producao), atualizado em 11/12: informa preparação das bases, continuidade do Piloto e menciona APIs disponíveis. Não autoriza concluir que a rota de Produção mudou ou que toda API ficou encerrada.
3. [Indisponibilidade do Portal Tributação sobre o Consumo](https://www.gov.br/receitafederal/pt-br/assuntos/noticias/portal-tributacao-sobre-o-consumo-fica-temporariamente-indisponivel-mas-acesso-ao-sistema-de-opcao-pelo-regime-regular-permanece-disponivel/), publicado em 16/12: anuncia indisponibilidade do portal até 31/12/2026 para preparação dos sistemas. O aviso trata do portal; não individualiza o endpoint de débitos, não comprova a origem do HTTP 503 e não explica o 403 PRR. A data não é garantia de restabelecimento das APIs.

## Conclusão

Há atualização útil do caminho de gerenciamento das credenciais e avisos de transição operacional. Nas fontes consultadas, não foi identificada mudança técnica de rota, payload ou requisito que resolva comprovadamente os erros atuais. Não alterar a DLL, trocar chaves ou inventar parâmetro a partir desses avisos. Manter o acompanhamento do protocolo **202601489805**, destacando a confirmação de `Apuração de CBS (v2) - P.Rest` no portal e os resultados recentes em ambos os ambientes. As tentativas sem tíquete e as condições de retomada permanecem preservadas. Nenhum commit realizado nesta revisão.
