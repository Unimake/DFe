# Adaptação offline dos DARFs assíncronos — 09/12/2026

Estado: **APPROVED — aceite explícito do DEV em 09/12/2026**. Escopo adicional autorizado após a verificação documental; não reabre nem altera o aceite histórico da AACBS-005. [Entrega e resultados](ENTREGA.md) · [Aceite e consolidação posterior](../CONSOLIDACAO-APROVADA-2026-12-09/ENTREGA.md). As autorizações, restrições e verificações descritas abaixo preservam o contexto da execução offline original.

## Autorização e limites

O DEV autorizou adaptar a DLL, XMLs, XSDs, serviços e testes offline ao novo fluxo RAD/PCONT, registrar evidências e preservar a RAD-01. Esclareceu que não é necessário manter compatibilidade com os DARFs anteriores, pois ainda não existem consumidores. Implementar diretamente o contrato novo, sem adaptador síncrono, divisão automática de lote ou reenvio. Preservar o comportamento das quatro consultas e sua numeração COM existente.

Não executar chamadas reais, autenticar, abrir credenciais ou acessar `.local/aacbs`. Não modificar journals/ledger, emitir/pagar DARF, baixar PDF, publicar pacote ou fazer commit. Os únicos transportes de teste serão simulados. Qualquer futura chamada real depende de confirmação do DEV; a resposta genérica de manutenção não reconciliou a RAD-01.

## Contrato comum de implementação

- Namespace e versão XML AACBS existentes, `1.00`; este incremento substitui o formato DARF não consumido. Classes `GerarDarfAdquirente`/`GerarDarfContribuinte` continuam representando um único POST de abertura. CNPJ base de oito dígitos, `UrlRetorno` e opção global.
- RAD: propriedade `ChaveDFE` como lista textual, XML `chaveDFE/item`; `ValorDarfParcial` como lista decimal, XML `valorDarfParcial/item`. Entre 1 e 99 chaves de 44 caracteres, sem duplicadas. No parcial, listas de igual comprimento; no total, valores parciais ficam fora do JSON. Não converter chaves em números ou aparar seus textos.
- PCONT: PA `MM/yyyy`, opção global e valor decimal obrigatório no parcial, opcional no XML e omitido do JSON no total. O XSD permite ausência para expressar o total; o validator aplica a condição do parcial. Ambos enviam `urlRetorno=""` quando ausente o webhook.
- `RetGerarDarfAdquirente`/`RetGerarDarfContribuinte` passam a representar recibo de abertura: `TiqueteSolicitacao`, `TEASegundos`/`TEASegundosField`, ou `CodigoErro`/`MensagemErro`, e `DadosInvalidos` estruturados quando presentes. HTTP 201 comprova abertura, sem afirmar guia gerada.
- Dados inválidos estruturados: coleção `List<DadoInvalidoAACBS>` serializada como `dadosInvalidos/item`. Cada item contém `campo`, `valor` e atributo `tipo` (`texto` ou `numero`, enum `TipoValorDadoInvalidoAACBS`). Preservar ordem, chave e representação textual do valor JSON numérico; não aceitar objetos/listas/bool/null como valores sem fonte que os qualifique. A mesma coleção fica disponível na consulta de situação.
- Acrescentar `TipoConsultaAACBS.DarfAdquirente=5` (`DARF_ADQUIRENTE`) e `DarfContribuinte=6` (`DARF_CONTRIBUINTE`). Não alterar 1–4.
- Resultado de arquivo: novas raízes/classes `retArquivoDarfAdquirente`/`RetArquivoDarfAdquirente` e `retArquivoDarfContribuinte`/`RetArquivoDarfContribuinte`. Expor em `RetBaixarArquivoRetorno.ArquivoDarfAdquirente`/`ArquivoDarfContribuinte`. Preservar obrigatoriamente o tíquete do arquivo e compará-lo ao pedido. A aplicação controla situação, link e download; a DLL não encadeia etapas.
- Arquivo final: `cdRetorno`, dados da guia, informações de pagamento ou erro/lista textual de dados inválidos, conforme a fonte de cada operação. Preservar escolha exclusiva de `dataMaximaPagamento`/`dataVencimento` já qualificada, sem normalizar a grafia recebida. Sucesso RAD admite os grupos opcionais conforme o JSON Schema atual; validar cada grupo presente e não fabricar ausentes. PCONT exige ambos. Documentar que somente o código RAD não comprova dados completos da guia.
- Mínimo agregado RAD de R$ 10,00 é regra de elegibilidade da Receita. Não estimar principal no pagamento total nem fabricar saldo; preservar o erro correspondente da consulta de situação. A cota das quatro consultas não é presumida para geração de DARF.
- C# 7.3/netstandard2.0, APIs públicas documentadas, INTEROP e helpers COM para listas. Transporte/autenticação/cache/proxy permanecem nos caminhos existentes, com uma execução por serviço. Storage continua sem Bearer/cookies/redirecionamentos e sem consumo automático do PDF.

## Agentes e propriedade dos arquivos

| Tarefa | Modelo/esforço solicitado | Propriedade |
|---|---|---|
| `darf_xml` | gpt-6.2-sol / medium | Modelos XML DARF/retornos, tipos de dados inválidos, envelope/situação e XSDs AACBS afetados; não editar enums, validator, csproj ou serviços |
| `darf_servicos` | gpt-6.2-sol / high | Dois serviços DARF, parsers `RespostaAACBS*` e continuidade dos arquivos; não editar modelos, XSDs, testes ou base de transporte |
| `darf_testes` | gpt-6.2-sol / high | Testes e Resources AACBS; autoria sem execução concorrente de builds |
| Orquestrador | modelo/esforço herdados da sessão | Enums, validator, recursos/configurações, diagnóstico passivo se afetado, documentação/exemplos de uso e integração das entregas |
| `darf_revisao` | gpt-6.2-astra / high | Revisão independente somente leitura de modelos, schemas, serviços e validação contra fontes capturadas |

Um único executor será designado após estabilizar o checkpoint. A revisão independente usará slot liberado. Modelos/esforços são os solicitados na ferramenta; não há estimativa de preço. Todos os agentes trabalham somente nos arquivos atribuídos, sem rede ou acesso privado.

Após concluir os mappers, `darf_servicos` recebeu a atualização de `contratos/DARF.md`, suas matrizes/catálogo e o guia/exemplos de uso DARF. Não há sobreposição com os arquivos dos outros autores. A revisão de disponibilidade confirmou ausência de reconhecedor AACBS específico na infraestrutura atual; não se criará sonda, promoção de HTTP 201 a guia gerada ou classificação por texto arbitrário.

## Etapas abrangentes

| Etapa deste incremento | Estado | Evidência esperada |
|---|---|---|
| Contratos e implementação | CONCLUÍDO | XML/XSD, mappers, erros por fase, ciclo explícito e documentação alinhados |
| Testes e compilação offline | CONCLUÍDO | Debug: 627 testes; INTEROP: 637; todos sem erros, falhas ou pulos. Builds aprovados, sem API real |
| Revisão e entrega | APPROVED | Achados resolvidos e revisão independente sem pendências; checkpoint, logs e limitações entregues. Aceite explícito posterior do DEV registrado no PDCA e na consolidação |

Fontes qualificadas: [captura de 09/12](../../fontes/2026-12-09/README.md) e [análise inicial](../RETOMADA-DARF-2026-12-09/RESULTADO.md). A captura anterior e as provas da RAD-01 permanecem históricas e intocadas.
