# Captura pública de 12/12/2026 — Produção Restrita

Nove HTMLs obtidos exclusivamente em `https://docs.receitafederal.gov.br/apuracao-cbs/`: as oito operações de negócio e o guia comum. O [manifesto](MANIFESTO-FONTES.csv) registra URL, instante UTC, bytes e SHA-256 dos arquivos obtidos. A [comparação](COMPARACAO-FONTES-ANTERIORES.csv) relaciona o hash novo à última captura disponível de cada arquivo, sem substituir qualquer fonte ou manifesto anterior.

Os HTMLs preservam os bytes recebidos, inclusive espaços no fim de linhas da fonte oficial. O `.gitattributes` desta pasta desabilita a conversão de fim de linha somente nesses HTMLs, para que checkout com `core.autocrlf=true` não invalide o manifesto. Sua integridade é conferida por SHA-256 e tamanho; a checagem de whitespace do código/documentação exclui somente essas capturas brutas.

| Página | Revisão declarada capturada | Qualificação deste incremento |
| --- | --- | --- |
| Débitos e créditos | 1.5, de 11/12/2026 | Produção e PRR sob bases explicitamente publicadas. As notas também mencionam domínios de origem/documento, fora do escopo de implementação deste incremento. |
| Pagamentos e recolhimentos | 1.5, de 11/12/2026 | Rotas PRR de abertura. |
| Situação | 1.4, de 11/12/2026 | Rota PRR de acompanhamento pelo tíquete. |
| Link de download | 1.1, de 11/12/2026 | Rota PRR de obtenção da URL assinada. |
| RAD e PCONT | 1.2, de 11/12/2026 | Rotas PRR das aberturas assíncronas. |
| Guia comum | 1.2, com histórico de 11/12/2026 | Reuso do fluxo assíncrono e download da URL assinada sem Bearer. A data declarada difere da captura de 09/12, que permanece intacta. |

A [matriz](../../MATRIZ-APIS.md) usa produção em `https://api.receitafederal.gov.br/apuracao-cbs/v2` e PRR em `https://api.receitafederal.gov.br/prr-apuracao-cbs/v2`. O emissor explícito dos dois ambientes é `POST https://api.receitafederal.gov.br/token`, conforme o contrato Receita Integra já qualificado e a seleção autorizada para o incremento; não foi inventado um `/prr/token`. O [manual Receita Integra 1.4](../2026-11-24/receita-integra-v1.4.pdf), identificado no [manifesto de 24/11](../2026-11-24/MANIFESTO-FONTES.csv), continua como fonte de autenticação, validade e cache. Não foi recapturado nem alterado nesta pasta.

A captura comprova a publicação documental, sem comprovar habilitação da credencial, funcionamento remoto ou processamento fiscal. Nenhuma chamada foi feita ao host da API fiscal, ao endpoint de token ou a uma URL assinada; nenhuma credencial foi lida. A primeira tentativa de captura pelo shell restrito falhou por resolução de nome; a repetição com acesso de rede autorizado obteve somente os nove documentos públicos. Não houve erro ou tentativa da API fiscal.

Os contratos fiscais e os seis JSON Schemas permanecem vinculados às capturas anteriores e às compatibilidades já aprovadas. A revisão de domínios mencionada nas páginas de débitos/créditos exige análise futura separada. O XML Unimake continua `1.00`, inclusive a compatibilidade de `ni` com oito ou 14 dígitos nos quatro arquivos de consulta. A [entrega PRR](../../evidencias/PRR-2026-12-12/ENTREGA.md) reúne a verificação offline e as pendências operacionais.
