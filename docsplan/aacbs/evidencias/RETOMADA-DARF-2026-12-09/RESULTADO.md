# Retomada DARF — verificação documental de 09/12/2026

Este resultado documenta a verificação anterior à adaptação assíncrona de RAD/PCONT. O DEV aprovou a entrega offline posterior em 09/12/2026. Os HTTP 404 de pagamentos e recolhimentos seguem sem resolução e a RAD-01 permanece indeterminada. [Consolidação aprovada](../CONSOLIDACAO-APROVADA-2026-12-09/ENTREGA.md) · [PDCA](../../PDCA.md)

## Resultado e limites

**A documentação oficial mudou e a DLL entregue ainda implementa o contrato anterior de DARF. Não houve teste fiscal real nesta verificação.** A atualização da documentação foi comprovada; o restabelecimento operacional da API em 08/12 não foi comprovado.

O DEV pediu verificar a atualização e forneceu a [resposta do atendimento de 04/12](../../encaminhamento-receita/RESPOSTA-2026-12-04.md). Ela informa manutenção desde 02/12, impossibilidade de examinar a apuração e orientação para acompanhar o restabelecimento. Não informa data de retorno nem reconcilia a RAD-01 de novembro. Nas fontes públicas consultadas, não foi localizado anúncio específico que confirmasse o restabelecimento em 08/12. Essa ausência de confirmação não prova que a API continue indisponível.

As [fontes capturadas](../../fontes/2026-12-09/README.md) preservam páginas, schemas, URLs e hashes. RAD e PCONT registram revisão 1.1 em **07/12/2026**; o guia comum registra revisão 1.2 em **09/12/2026**. São datas de revisão documental, sem equivalência presumida com a implantação do servidor.

## Mudanças que afetam a implementação

| Aspecto | Contrato implementado no fechamento | Documentação atual |
|---|---|---|
| Geração RAD/PCONT | Síncrona, com resultado final no POST | Assíncrona; abertura HTTP 201 entrega tíquete e estimativa |
| CNPJ no path | Completo, 14 dígitos | Base, 8 dígitos |
| Corpo RAD | Array de objetos, opção e valor por item | Objeto com `urlRetorno`, lista `chaveDFE`, opção global e lista paralela de valores no parcial |
| Limites RAD | Coleção sem máximo oficial qualificado; chave até 100 caracteres | 1 a 99 chaves de 44 caracteres; duplicidade e cardinalidade do parcial têm erros próprios |
| Mínimo RAD | Sem mínimo oficial qualificado | Principal agregado mínimo de R$ 10,00; elegibilidade apurada pela Receita |
| Corpo PCONT | PA, opção e valor parcial condicional | Preserva esses dados e acrescenta `urlRetorno`; sem webhook, enviar string vazia |
| Resposta de abertura | `cdRetorno` e dados do DARF | `tiqueteSolicitacao` e `tEASegundos`; erro com `codigoErro`/`mensagemErro` |
| Resultado final | Interpretado diretamente no POST | Situação, link e download do JSON final, que também contém `tiqueteSolicitacao` |

Referências oficiais: [RAD](https://docs.receitafederal.gov.br/apuracao-cbs/gerar-darf-ad.html), [PCONT](https://docs.receitafederal.gov.br/apuracao-cbs/gerar-darf-contrib.html), [guia comum](https://docs.receitafederal.gov.br/apuracao-cbs/guiaapiassincrona.html), [situação](https://docs.receitafederal.gov.br/apuracao-cbs/situacao-solicitacao.html) e [link de download](https://docs.receitafederal.gov.br/apuracao-cbs/download.html).

As rotas lógicas `/apuracao-cbs/v2/rad/{cnpj}` e `/apuracao-cbs/v2/pcont/{cnpj}` permanecem. A mudança de CNPJ agora publicada não explica retroativamente o HTTP 404 de novembro, quando a documentação qualificada exigia 14 dígitos.

## Impacto confirmado no código

- `Servicos/AACBS/GerarDarfAdquirente.cs`: ainda monta `JArray` com opção por item; `GerarDarfContribuinte.cs` ainda omite `urlRetorno`.
- XMLs e XSDs de envio ainda exigem CNPJ de 14 dígitos. O contrato XML público e a compatibilidade COM precisam de decisão explícita; a revisão oficial 1.1 não altera automaticamente a versão XML Unimake 1.00.
- `Servicos/AACBS/RespostaAACBS.Darf.cs` exige `cdRetorno` e sucesso HTTP 200. Rejeitaria o recibo HTTP 201 com tíquete. Um efeito remoto seguido dessa falha local poderia ficar indeterminado.
- O parser DARF também precisa aceitar e conferir o tíquete do arquivo final. Os retornos atuais não o preservam.
- Situação e link já usam rotas genéricas por tíquete, mas precisam cobrir os novos erros e seus dados. `dadosInvalidos` pode ser objeto no erro de abertura/situação; não deve ser confundido com a lista textual do arquivo final.
- `TipoConsultaAACBS`, `BaixarArquivoRetorno`, seu XSD e o envelope de retorno têm somente as quatro famílias de consultas. É necessário acrescentar a continuidade dos DARFs, preservando os valores COM existentes.
- O XML segue sendo a interface do consumidor; a aplicação guarda o tíquete e decide quando consultar ou baixar. A DLL não deve encadear chamadas, dividir lote misto em vários POSTs ou introduzir reenvio automático.

O contrato em `contratos/DARF.md`, os exemplos de uso e os testes atuais descrevem a implementação anterior. Permanecem como histórico da entrega; não qualificam o novo fluxo para teste real.

## Pontos a resolver na adaptação

1. Definir XMLs/XSDs de abertura e de arquivo final e a transição do contrato público/COM. O RAD atual admite opções por item; o novo endpoint tem opção global.
2. Preservar erros por fase, tipos e campos, inclusive dados estruturados e códigos novos da consulta de situação.
3. Manter a escolha exclusiva entre `dataMaximaPagamento` das tabelas/exemplos e `dataVencimento` dos JSON Schemas. A divergência continua presente.
4. Qualificar a obrigatoriedade de `darf` e `informacoesPagamento` no sucesso RAD: a tabela os descreve presentes em `DARF_GERADO`, mas o schema atual exige na raiz somente tíquete e código. Não fabricar grupos ausentes nem considerar apenas esse código prova de guia completa.
5. Definir orçamento próprio de geração. A FAQ e o guia continuam atribuindo quatro aberturas/dia/credencial às quatro consultas; não estender essa cota aos DARFs por inferência.

## Validação necessária antes do real

Testes offline devem cobrir rota/CNPJ8 e payload literal, limites 1/99 chaves, rejeições locais de 0/100 e duplicadas, listas parciais alinhadas, opção global, HTTP 201 e estimativa -1, erros de abertura/situação, ciclo explícito até o arquivo final, conferência do tíquete, URLs longas/expiração e download sem Bearer. Preservar as quatro consultas, sanitização, falha original e ausência de requisições adicionais. Compilar os alvos aplicáveis, incluindo INTEROP, no incremento adaptado. Nada disso foi executado nesta análise documental.

Depois, preparar cenário elegível e concreto para confirmação do DEV. A RAD-01 continua com resultado indeterminado e ledger intacto; uma resposta genérica de manutenção não autoriza sua repetição. PCONT continua dependente de período com saldo autorizado. Nenhum pagamento ou consumo do PDF integra a prova proposta.

## Evidência de execução desta análise

Orquestrador: pesquisa pública, captura das fontes e registros documentais. Subagente `/root/aacbs_darf_delta`: inspeção independente somente leitura de serviços, modelos, XSDs, parsers, enum e testes. A constatação de incompatibilidade resulta dessa comparação; não é resultado de um POST ao servidor.

Foram acessados somente documentos públicos e fontes locais versionados. Nenhuma credencial, token, XML fiscal privado ou journal foi aberto. Nenhuma chamada ao host fiscal, autenticação, emissão, pagamento, mensagem externa, build, teste, pacote ou commit foi realizado.
