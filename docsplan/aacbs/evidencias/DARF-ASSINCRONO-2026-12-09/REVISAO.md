# Revisão independente da adaptação assíncrona

Revisor: `/root/darf_revisao`, modelo solicitado `gpt-6.2-astra`, esforço `high`. Revisão somente leitura das fontes públicas capturadas, diff de produção e testes após o fechamento da autoria. Sem rede, acesso privado, build ou execução de testes pelo revisor.

## Achados e resolução

1. **Itens nulos de `ChaveDFE` eram omitidos pelo XmlSerializer.** Isso permitiria transmitir somente parte da lista ou converter 100 posições, uma nula, em 99 chaves. Corrigido com `XmlArrayItem(IsNullable=true)`: o nulo permanece como `xsi:nil` e é rejeitado pelo XSD antes de qualquer transporte. Testes exercitam os dois casos com zero requisições simuladas.
2. **A faceta de comprimento do XSD .NET contava unidades UTF-16.** Corrigido com guarda de 44 a 88 unidades no XSD e validação exata de 44 pontos Unicode em `AACBSValidator`. Os testes cobrem caracteres suplementares, espaços preservados e comprimentos inválidos.
3. A primeira execução integrada encontrou o mesmo problema de supressão de nulos nas três coleções de dados inválidos estruturados. Corrigido nos recibos RAD/PCONT e na situação; os testes de round-trip passaram sem remover ou enfraquecer as asserções.

Os problemas transitórios de autoria de testes (entrada PCONT parcial sem valor, seleção LINQ indexada e literal de string) foram corrigidos antes do build integrado. Uma chave de fixture com 45 caracteres foi ajustada para 44 e sincronizada no exemplo de uso antes do checkpoint.

## Parecer no incremento

Sem achados remanescentes no código e nos testes revisados. Conferidos payloads, precedência HTTP, recibo 201, erros por fase, tipos/representação numérica dos dados inválidos, consulta/link sem encadeamento, download sem credenciais e com correlação ordinal do tíquete, grupos opcionais RAD e obrigatórios PCONT, escolha da data, precisão monetária, enum COM e recursos embutidos.

Esse parecer não aprova a entrega pelo DEV, não comprova disponibilidade remota e não reconcilia a RAD-01. As execuções e seus resultados estão na [entrega](ENTREGA.md).
