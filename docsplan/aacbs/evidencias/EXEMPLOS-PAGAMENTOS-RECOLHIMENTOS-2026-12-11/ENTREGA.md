# Pagamentos e recolhimentos nos cinco exemplos AACBS

Data: 11/12/2026. Estado na entrega original: entregue com validação offline. Escopo autorizado pelo DEV neste chat: incluir as duas consultas em C#, Lazarus, Visual FoxPro, VB6 e xHarbour, com botões/menu, fluxo completo e testes offline, sem chamadas reais. A entrega complementa os exemplos existentes e preserva o histórico do plano, a RAD-01 e as pendências reais.

## Comportamento entregue

Cada aplicativo oferece `ConsultarPagamentos` e `ConsultarRecolhimentos`. O recibo identifica a abertura; o usuário acompanha o mesmo tíquete por situação, link e download, em chamadas separadas. Os seletores contêm as seis famílias na ordem do enum: débitos (1), créditos (2), pagamentos (3), recolhimentos (4), RAD (5) e PCONT (6). Não há polling, repetição automática, autenticação prévia obrigatória ou encadeamento remoto ao abrir a consulta.

Os pedidos continuam usando CNPJ-base textual de oito dígitos e zeros iniciais. O download recebe a família, a base, o tíquete e a URL assinada da própria solicitação. Credenciais OAuth não são encaminhadas ao armazenamento. O XML retornado é exibido e salvo integralmente, inclusive NI de oito ou 14 dígitos. Consultar pagamentos/recolhimentos não efetua pagamento nem gera DARF.

Foram atualizados wrappers, botões/menu, seletores e projetos de cada linguagem, além dos READMEs e dos testes existentes. O Visual FoxPro teve somente duas entradas relativas acrescentadas ao par PJX/PJT; os 78 registros preexistentes foram preservados. O VB6 e o xHarbour tiveram os novos módulos incluídos também nos manifestos de compilação e nos runners offline.

## Implementação e revisão

| Responsável | Modelo/esforço | Escopo |
|---|---|---|
| Orquestrador | Herdados da sessão | C#, testes .NET/INTEROP, pacote local, interface e consolidação |
| `exemplos_pagrec_pascal` | `gpt-6.2-sol` / `high` | Lazarus, fábrica simulada compartilhada e testes de interface |
| `exemplos_pagrec_vfp` | `gpt-6.2-sol` / `high` | Visual FoxPro, testes nativos e projeto PJX/PJT |
| `exemplos_pagrec_vb6_xharbour` | `gpt-6.2-sol` / `high` | VB6, xHarbour, menus, projetos e testes nativos |
| `revisao_exemplos_pagrec_a` | `gpt-6.2-astra` / `high` | Revisão independente C#/Lazarus e testes |
| `revisao_exemplos_pagrec_b` | `gpt-6.2-sol` / `high` | Revisão independente VFP/VB6/xHarbour e projetos |

A revisão identificou duas incoerências na simulação Lazarus: NI8 de outra raiz e XML de créditos devolvido nas etapas de situação/link. A massa foi corrigida para a mesma raiz e as etapas ganharam XML próprio e asserções. Os dois runners Lazarus passaram novamente. No C#, foi removido o corte de entrada do campo de CNPJ: um valor de 14 dígitos permanece integral para ser recusado pela validação da DLL antes do transporte. A interface foi recompilada e seu teste executado novamente. As demais observações não exigiram mudança funcional neste escopo.

## Resultados

| Verificação executada | Resultado final |
|---|---|
| `ExemploCSharpAACBSTest`, Debug/net10.0 | 46 casos, zero erros, falhas, pulos ou não executados |
| Mesmo filtro, INTEROP_Release/net10.0 | 46 casos, zero erros, falhas, pulos ou não executados |
| Interface C# compilada, Windows PowerShell 5.1 | 55 verificações, zero falhas; sem exibir a tela ou clicar em serviços |
| Lazarus console, Free Pascal 3.2.2 Win64 | 488 verificações, zero falhas |
| Lazarus interface, 144 PPI, janela normal e mínima | 248 verificações, zero falhas; resultado atualizado após corrigir a asserção de situação |
| Visual FoxPro 9, runner nativo | 925 verificações, zero falhas |
| VB6 6.00.8176, runner nativo | 1.926 verificações, zero falhas |
| xHarbour Builder x86 1.2.1 rev. 9592 | 939 verificações, zero falhas |
| Builds C# Debug e projeto de testes Debug/INTEROP_Release | Aprovados; avisos preexistentes de obsolescência/analisadores fora da alteração |
| Compilação do VBP principal em cópia isolada | Aprovada, sem executar o aplicativo |
| Compilação/link do menu completo xHarbour | Aprovados, sem executar o menu |
| `git diff --check` | Sem erros |

Os testes .NET compilam por link o mesmo `ExemploAACBS.cs` usado pela tela e executam a DLL com `AACBSTransporteControlado`/`ApiTransportExecutorFactory.Override`. Os dois ciclos novos cobrem NI8/14, apuração vazia/preenchida, zeros iniciais, status HTTP, recibo, tíquete, família, URL/expiração, serialização/desserialização e XSD do envelope. Há rejeição de CNPJ14 antes de qualquer request e falha OAuth sem POST fiscal. O transporte contabiliza uma autenticação, uma abertura, duas consultas explícitas de situação, um link e um download, sem requests adicionais.

Os runners das outras linguagens exercitam os wrappers de produção com fábricas/IDispatch simulados e dados sintéticos. Os testes de interface Lazarus/VFP/VB6 acionam os handlers com essas fábricas. O xHarbour testa os wrappers do submenu e audita a substituição de COM antes de executar o harness. Essas simulações comprovam a montagem das chamadas e a preservação do XML; a interpretação JSON/XSD pela DLL é coberta separadamente nos testes .NET. O teste de interface C# verifica controles, seis mapeamentos de família, limpeza do contexto anterior e registro do novo tíquete sem acionar operações remotas.

## Reprodução e artefatos

Na raiz do repositório, compile `source/Unimake.DFe.Test/Unimake.DFe.Test.csproj` e execute o runner xUnit v3 diretamente com `dotnet source/Unimake.DFe.Test/bin/<configuracao>/net10.0/Unimake.DFe.Test.dll -class Unimake.DFe.Test.AACBS.Utilitarios.ExemploCSharpAACBSTest`. Configurações executadas: `Debug` e `INTEROP_Release`. Não use o runner legado VSTest.

Após compilar o C# Debug, execute `powershell.exe -NoProfile -STA -ExecutionPolicy Bypass -File "Exemplos/CSharp/AACBS/Testes/Testar-InterfaceOffline.ps1"`. Para Lazarus, VFP, VB6 e xHarbour, use o `Testes/Testar-AACBSOffline.ps1` da própria pasta. Lazarus também usa `Testes/Testar-AACBSInterfaceOffline.ps1`. Os READMEs de cada linguagem registram pré-requisitos e comandos completos.

Os logs ficam em diretórios ignorados, sem dados reais: `.local/aacbs-exemplos-pagrec`, `.local/aacbs-exemplos-lazarus-tests/469a3a0c5b9d451a8f74526531f78229`, `.local/aacbs-exemplos-lazarus-ui-tests/06418f38959040aaa53a69ed9767230f`, `.local/aacbs-exemplos-vfp-tests/20743ede4a3148bc878cda9d8fc0bb20`, `.local/aacbs-exemplos-vb6-tests/a85a0b42b0a846d59086d1f5ef9622cc` e `.local/aacbs-exemplos/testes-xharbour/6d97df5052cf4898b1de283df0aff74f`. O [registro de verificação](VERIFICACAO.json) conserva resultados e hashes, e o [checkpoint](CHECKPOINT-VALIDADO.csv) identifica os arquivos finais deste complemento. O checkpoint anterior do ajuste NI continua histórico e não foi reescrito.

## Correção da asserção de situação Lazarus — 11/12/2026

A revisão posterior identificou que a busca global por `CONCLUIDA` no memo também aceitava a orientação fixa ou o XML, independentemente do estado do resumo. A correção limita o predicado ao prefixo `Situação: CONCLUIDA.` no início da segunda linha, após a linha HTTP, e explicita a codificação UTF-8 do teste. A contagem de chamadas e a exigência de URL vazia permanecem nas asserções do fluxo de pagamentos e recolhimentos.

Foram acrescentadas oito verificações locais: estado concluído válido, `EM_PROCESSAMENTO` com `CONCLUIDA` simultaneamente na dica e no XML, reconhecimento do estado efetivo, palavra apenas no XML, prefixo deslocado, estado com sufixo inválido, resumo ausente e resumo incompleto. O mesmo predicado é aplicado ao memo real das duas consultas com fábrica simulada. Nenhum arquivo de produção, massa compartilhada ou runner de outra linguagem foi modificado nesta correção.

Comando executado a partir da raiz: `powershell.exe -NoProfile -ExecutionPolicy Bypass -File "Exemplos/ObjectPascal/Testes/Testar-AACBSInterfaceOffline.ps1"`. O runner recompilou o teste com Free Pascal 3.2.2 Win64 e terminou com **248 verificações e zero falhas**, em 144 PPI e nos tamanhos normal/mínimo. O novo log está em `.local/aacbs-exemplos-lazarus-ui-tests/bc880b50005a43d1b361a6b7888d4a70/resultado.log`; o log anterior de 240 verificações permanece preservado. O JSON conserva o resultado anterior no histórico e o checkpoint atualiza somente o hash de `AACBSInterfaceOffline.lpr`. Os demais 54 arquivos e seus resultados anteriores permanecem iguais, sem repetir testes alheios à correção.

A revisão independente `revisao_assercao_lazarus`, com `gpt-6.2-sol` / `medium`, conferiu a posição da linha, a fronteira UTF-8 e os casos de regressão sem encontrar defeito remanescente. `git diff --check` passou. Toda a execução usou dados sintéticos e objetos simulados, sem chamadas reais, credenciais, registro COM fiscal, publicação ou commit.

## Pacote C# e limites

O DEV autorizou usar o pacote offline no exemplo C# e informou que substituirá a referência pela versão pública antes do commit. Foram atualizados `Exemplos/CSharp/packages.config` e os dois HintPaths em `TreinamentoDLL.csproj`, para `Unimake.DFe` **20261211.1031.50**, assembly **2026.12.11.1031**. O restore usou somente feed/cache locais por configuração temporária ignorada. A DLL principal e `GeradorCIOTShared.dll` vêm do mesmo pacote. A geração oficial e a validação desse pacote já constam no [dossiê NI](../NI-PAGAMENTOS-RECOLHIMENTOS-2026-12-11/ENTREGA.md); não foi necessário criar outro pacote, pois este complemento modifica apenas exemplos e testes.

Nenhuma publicação, commit, mudança no UniNFe, registro COM fiscal ou consulta à Receita foi executada neste complemento. Alguns compiladores/controles Windows exigiram execução local fora do sandbox; foram usados exclusivamente scripts de teste com objetos simulados. Não houve leitura de `.local/aacbs`, uso de credenciais reais, nova emissão, pagamento ou alteração da RAD-01. O instalador INTEROP e a atualização dos componentes COM serão providenciados pelo DEV. Os testes offline não comprovam disponibilidade atual dos endpoints nem reconciliam os HTTP 404 históricos.

## Aceite consolidado — 14/12/2026

Estado atual deste complemento: **APPROVED**, incluindo a correção da asserção de situação Lazarus documentada acima. O DEV aprovou expressamente as entregas concluídas que ainda aguardavam aceite e determinou manter as pendências para tratamento futuro: "se tiver qualquer coisa pendente de aprovação minha, já pode atualizar como aprovado". O [PDCA](../../PDCA.md) registra essa autoridade e a [consolidação aprovada de 14/12](../CONSOLIDACAO-APROVADA-2026-12-14/ENTREGA.md) reúne as entregas e os limites vigentes.

Os resultados e checkpoints originais permanecem preservados. A aprovação dos exemplos e de seus testes offline não comprova funcionamento fiscal real, instalação COM nova nem reconciliação da RAD-01 ou das demais tentativas sem desfecho confirmado. A pausa dos testes reais continua vigente, sem novas emissões ou pagamentos autorizados.

O DEV informou que fará posteriormente a atualização da DLL/pacote no exemplo C#. Essa atualização e a conferência da instalação INTEROP/COM continuam pendentes; não foram executadas para este aceite documental. As melhorias futuras de cobertura dos códigos de origem/documento permanecem separadas das provas já realizadas.
