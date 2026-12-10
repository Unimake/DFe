# Consolidação aprovada da entrega offline AACBS-DARF-ASYNC — 09/12/2026

## Identificação e aceite

| Campo | Registro |
|---|---|
| Atividade | `AACBS-DARF-ASYNC`, aditivo ao [fechamento da AACBS-005 de 30/11/2026](../../FECHAMENTO-2026-11-30.md) |
| Estado | `APPROVED` em 09/12/2026, com a transição registrada no [PDCA](../../PDCA.md) |
| Base da consolidação | `main`, HEAD `e67b14f3a41060ac03e946ace3162d1eb5334921`, árvore limpa na conferência inicial |
| Escopo aceito | Adaptação offline da DLL e os cinco exemplos entregues no ticket `ID #190456` |
| Fonte do contrato | Revisão oficial 1.1 capturada em 09/12/2026. [Fontes qualificadas](../../fontes/2026-12-09/README.md) · [Contrato DARF](../../contratos/DARF.md) |

Mensagem do DEV em 09/12/2026:

> Aprovo a entrega offline AACBS-DARF-ASYNC. Consolide o plano e as evidências com as adaptações da DLL e os exemplos já entregues, preservando o histórico, as pendências reais e a RAD-01. Não faça chamadas reais, emissões, pagamentos ou publicação.

O aceite encerra o aditivo offline. O encerramento aprovado de novembro e as condições de retomada fiscal seguem registrados.

## DLL e critérios atendidos

| Critério | Entrega comprovada |
|---|---|
| Abrir RAD e PCONT pelo contrato assíncrono | XML/XSD e serviços atualizados na versão XML Unimake `1.00`. O POST com CNPJ base retorna recibo HTTP 201 com tíquete e estimativa ou erro estruturado. A compatibilidade com o DARF anterior foi dispensada pelo DEV. Implementação `fc70076f1`. [Contrato DARF](../../contratos/DARF.md) |
| Obter o arquivo final com o contexto correto | O consumidor guarda o tíquete e chama situação, link e download explicitamente, sem reenvio automático da abertura. As famílias 5 e 6 selecionam o resultado DARF tipado. As quatro famílias de consulta e seus valores COM seguem preservados. [Guia da DLL](../../uso/README.md) |
| Validar o fluxo e as regressões offline | Testes `27ad97610` e evidências `58769213d`. Builds da biblioteca e dos testes aprovados em Debug e `INTEROP_Release`. O runner xUnit v3 registrou **627 testes em Debug** e **637 em `INTEROP_Release`**, ambos com zero erros, falhas e pulos. [Log Debug](../DARF-ASSINCRONO-2026-12-09/testes-debug.log) · [Log INTEROP](../DARF-ASSINCRONO-2026-12-09/testes-interop.log) · [Dossiê original da DLL e checkpoint](../DARF-ASSINCRONO-2026-12-09/ENTREGA.md) |

O checkpoint anterior da DLL cobre os arquivos e os binários daquela execução, com transporte simulado, biblioteca `netstandard2.0` em C# 7.3, testes `net10.0` e SDK 11.0.100. [Verificação offline da DLL](../DARF-ASSINCRONO-2026-12-09/VERIFICACAO.json)

## Exemplos entregues no ticket `ID #190456`

Os cinco exemplos cobrem RAD e PCONT total e parcial, confirmação da abertura e continuidade explícita por tíquete, situação, link e download. As verificações usam dados sintéticos e transporte ou objetos simulados.

| Exemplo | Commits de implementação, testes e documentação | Fontes, guias e evidência offline |
|---|---|---|
| C# | `8b63dae4a`, `70a982814`, `c2b7bbafd` | Os testes usam o mesmo código do exemplo e cobrem recibos, variantes total/parcial, erros e download, com controle das requisições. [Fonte](../../../../Exemplos/CSharp/AACBS/ExemploAACBS.cs) · [Interface](../../../../Exemplos/CSharp/FormTestes.AACBS.cs) · [Testes](../../../../source/Unimake.DFe.Test/AACBS/Utilitarios/ExemploCSharpAACBSTest.cs) · [Leia-me](../../../../Exemplos/CSharp/AACBS/README.md) |
| Object Pascal / Lazarus | `5e691bdae`, `880092fea`, `2a50c5bbd` | As suítes versionadas cobrem parâmetros COM, decimais textuais, recibos, erros, famílias 5/6 e geometria da interface a 144 PPI. [Fonte da interface](../../../../Exemplos/ObjectPascal/AACBSFrame.pas) · [Runner de serviços](../../../../Exemplos/ObjectPascal/Testes/Testar-AACBSOffline.ps1) · [Runner de interface](../../../../Exemplos/ObjectPascal/Testes/Testar-AACBSInterfaceOffline.ps1) · [Leia-me](../../../../Exemplos/ObjectPascal/README-AACBS.md) |
| xHarbour | `825eed5b6`, `8c5f318b5`, `21460917b`, com compilação isolada em `6280388b0` | O leia-me registra **807 verificações, zero falhas**, e compilação/link do menu completo via XBP em cópia isolada, sem executar o menu. [Fonte](../../../../Exemplos/xharbour/Unimake.DFe/AACBSExemplos.prg) · [Runner](../../../../Exemplos/xharbour/Unimake.DFe/Testes/Testar-AACBSOffline.ps1) · [Leia-me e resultados](../../../../Exemplos/xharbour/Unimake.DFe/README-AACBS.md) |
| Visual FoxPro | `0a3b7b444`, `8bc07283d`, `d163e1fd6` | O histórico do chat registra **823 verificações, zero falhas**, e geração do `.APP` em cópia isolada, sem executar o aplicativo. O runner versionado cobre o fluxo com objetos simulados e regressões da interface. [Fonte da interface](../../../../Exemplos/VFP/TreinamentoUnimake/Progs/aacbsinterface.prg) · [Runner](../../../../Exemplos/VFP/TreinamentoUnimake/Testes/Testar-AACBSOffline.ps1) · [Leia-me](../../../../Exemplos/VFP/TreinamentoUnimake/README-AACBS.md) |
| VB6 | `2a7cd8e89`, `10862cdaf`, `e67b14f3a` | O leia-me registra **1.424 verificações, zero falhas**, e compilação nativa do projeto completo em cópia isolada com VB6 `6.00.8176`, sem executar a aplicação fiscal. [Fonte da interface](../../../../Exemplos/VB6/Aplicativo%20de%20exemplo%201/Controls/ctlAACBS.ctl) · [Runner](../../../../Exemplos/VB6/Aplicativo%20de%20exemplo%201/Testes/Testar-AACBSOffline.ps1) · [Leia-me e resultados](../../../../Exemplos/VB6/Aplicativo%20de%20exemplo%201/README-AACBS.md) |

Para C# e Object Pascal, as evidências consultadas identificam a cobertura do código versionado. Contagens de execução desses exemplos não foram registradas nos documentos consultados.

A adaptação do UniNFe tem instruções versionadas no commit `bf780a723`. A execução em seu repositório, a integração e a versão efetivamente consumida seguem sem verificação nesta consolidação. [Prompt de adaptação](../../PROMPT-ADAPTACAO-DARF-ASSINCRONO-UNINFE.md)

## Verificação documental e propriedade dos arquivos

- O orquestrador, com modelo e esforço herdados da sessão, é responsável pelo registro do aceite dado pelo DEV, pelos documentos centrais e pelo registro de verificação. `consolidar_aacbs_evidencias` (`gpt-6.2-sol`, `medium`) é responsável por este dossiê. `consolidar_aacbs_historico` (`gpt-6.2-sol`, `medium`) é responsável pelos avisos nas evidências históricas.
- A revisão independente, somente leitura, cabe a `consolidar_aacbs_revisao` (`gpt-6.2-astra`, `high`). O parecer e as conferências desta consolidação constam da [verificação documental](VERIFICACAO.json).
- Os números acima identificam execuções anteriores. A consolidação conferiu documentação, referências e histórico Git sem reexecutar testes ou compilações, consultar artefatos locais privados, fazer chamadas reais, emitir DARF, pagar ou publicar pacote.

## Pendências reais preservadas

| Ponto | Situação e condição de retomada |
|---|---|
| RAD-01 | `ResultadoIndeterminado` após a única tentativa autorizada com HTTP 404. A proteção de reenvio segue vigente. A reconciliação oficial da chamada original precede qualquer avaliação de nova emissão. [Resultado sanitizado](../AACBS-005/tentativa-0003/RESULTADO-REAL-RAD01.json) |
| Prova real dos DARFs | Adiada. Uma futura execução requer fonte e ambiente revalidados, cenário elegível, parâmetros e orçamento confirmados especificamente pelo DEV, além da análise de reconciliação da RAD-01. Para PCONT, o contribuinte atual está sem saldo elegível informado pelo DEV. É preciso contribuinte representado com acesso autorizado, período com saldo e opção total/parcial, com valor quando parcial. [Condições de retomada](../../ENCERRAMENTO-TECNICO.md#condições-de-retomada-e-responsáveis) |
| Pagamentos e recolhimentos | Aberturas HTTP 404 ambíguas em Produção Beta, sem ciclo real comprovado. Seguem pendentes a confirmação operacional, o rastreio das solicitações e a recuperação de tíquete se existir. [Investigação dos 404](../AACBS-005/tentativa-0002/INVESTIGACAO-404.md) |
| Débitos | Ciclo real comprovado com arquivo vazio. Retorno com itens reais segue pendente e os itens têm cobertura sintética. [Entrega AACBS-003](../AACBS-003/tentativa-0001/ENTREGA.md) |
| Produção Restrita (PRR) | Adiada por decisão do DEV. O roteiro de confirmação e as condições de retomada seguem preservados. [Pesquisa PRR](../PESQUISA-PRR-2026-11-25/RESULTADO.md) |
