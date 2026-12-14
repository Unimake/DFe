# Adequar o UniNFe aos domínios atuais de débitos e créditos AACBS

**Situação posterior em 14/12/2026: tarefa de adoção/domínios implementada e versionada no UniNFe.** Commits `bd0a8ca5` (testes), `aaae1b71` (documentação) e `f549a26e` (pacote `20261214.1700.25`). A [conferência e o encerramento](evidencias/CONSOLIDACAO-APROVADA-2026-12-14/ADOCAO-PACOTE.md) distinguem implementação, identidade dos binários e resultados históricos, sem declarar nova execução de suítes. O prompt abaixo permanece como referência do trabalho solicitado, não como pendência de reexecução. A integração funcional PRR continua fora desta tarefa.

Trabalhe no repositório `C:\projetos\github\UniNFe`. Leia o `AGENTS.md` e as instruções aplicáveis antes de começar. Preserve todas as alterações locais anteriores ou externas a esta tarefa.

Implemente a adoção e a cobertura de integração da correção dos domínios de débitos e créditos AACBS feita na Unimake.DFe. O objetivo é comprovar que o UniNFe usa o pacote corrigido, entrega os códigos atuais ao ERP sem modificá-los e recupera os retornos locais válidos com os schemas atualizados.

Toda a validação deve ser offline, com dados sintéticos e execução simulada. Não faça chamadas à Receita, autenticação real, emissão de DARF, pagamento, leitura ou alteração de credenciais, publicação, commit ou push. Não implemente outras pendências da AACBS nesta tarefa.

## 1. Contexto verificado em 14/12/2026

A correção na DLL pertence ao ticket `ID #190572` e está nestes commits do repositório `C:\projetos\github\Unimake.DFe`:

- `8e175a0c4`: parser e XSDs dos domínios atuais;
- `a1beab1c3`: testes dos domínios e da separação entre famílias;
- `545d65ce8`: documentação, fontes e evidências.

A DLL mantém XML `1.00`, namespace `http://www.unimake.com.br/dfe/aacbs` e as propriedades públicas `Origem` e `Documento` como `int`. Não foram criados endpoints, serviços, campos de envio ou configurações por esta correção.

Os domínios esperados, conforme as fontes qualificadas nesse incremento, são:

| Campo | Valores aceitos |
| --- | --- |
| Origem de débitos | `0, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 50, 51, 52, 53, 54, 55, 56` |
| Origem de créditos | `0, 20, 23, 32, 52` |
| Documento de débitos e créditos | `55, 57, 62, 63, 65, 66, 67, 83, 91, 92, 93, 97, 98` |

Créditos deixam de aceitar as origens antigas `21, 22, 30, 31, 50, 51, 53, 54, 55`, além de qualquer outra origem fora de seu domínio. Documentos `64` e `94` deixam de ser aceitos nas duas famílias. Não faça união com o domínio legado, remapeamento, substituição por zero ou descarte de registros inválidos.

No estado analisado, os dez projetos clássicos e o `UniNFe.Test` ainda referenciam `Unimake.DFe` `20261212.1044.38`. A inspeção dos XSDs embutidos nessa DLL confirmou os domínios anteriores. Reconfira as referências no início da tarefa, pois o checkout pode ter avançado.

Já houve uma validação temporária deste UniNFe com o pacote offline `20261214.1511.29`: 506 testes AACBS e builds Debug, Beta e Release passaram, conforme a evidência da DLL. As referências foram restauradas depois. Algumas saídas `bin` ainda contêm esse binário temporário; sua presença não comprova adoção permanente no projeto nem substitui os testes novos desta tarefa.

## 2. Fontes locais e divisão de responsabilidades

Leia no repositório da DLL, preservando seu código e suas alterações locais. Se for necessário gerar pacote offline, limite eventuais mudanças temporárias ao fluxo oficial e restaure os arquivos controlados por ele, conforme as instruções do projeto:

- `source/.NET Standard/Unimake.Business.DFe/Servicos/AACBS/RespostaAACBS.cs`;
- `source/.NET Standard/Unimake.Business.DFe/Servicos/AACBS/RespostaAACBS.Arquivos.cs`;
- `source/.NET Standard/Unimake.Business.DFe/Xml/Schemas/AACBS/retArquivoDebitos_v1.00.xsd` e `retArquivoCreditos_v1.00.xsd`;
- `source/.NET Standard/Unimake.Business.DFe/Xml/Schemas/AACBS/retBaixarArquivoRetorno_v1.00.xsd` e suas dependências;
- `source/Unimake.DFe.Test/AACBS/Parsing/AACBSDominiosArquivosTest.cs`;
- `source/Unimake.DFe.Test/AACBS/Validacao/AACBSDominiosContrato.cs` e `AACBSDominiosSchemaTest.cs`;
- `docsplan/aacbs/contratos/CONSULTAS.md`;
- `docsplan/aacbs/evidencias/DOMINIOS-2026-12-14/ENTREGA.md` e `CONSUMIDOR-PACOTE.json`;
- `docsplan/aacbs/fontes/2026-12-14/README.md`, com as capturas oficiais qualificadas.

No UniNFe, inspecione principalmente:

- `source/NFe.Service/AACBS/TaskAACBS.cs`, `TaskAACBSBaixarArquivoRetorno.cs`, `AACBSTentativa.cs` e `AACBSRetornos.cs`;
- `source/NFe.Components/AACBSArquivos.cs`;
- `source/UniNFe.Test/AACBS/AACBSTestFixture.cs`, `AACBSCompatibilidadeNiPacoteTests.cs`, `AACBSProcessamentoTests.cs`, `AACBSContextoRetornoTests.cs` e `AACBSModelosTests.cs`;
- `exemplos xml/AACBS/Retornos` e `docs/servicos/aacbs`.

O fluxo atual cria `Unimake.Business.DFe.Servicos.AACBS.BaixarArquivoRetorno`, executa o serviço e publica o XML validado pela DLL. Nas simulações e nas recuperações locais, `ConferirRetorno` também valida o XML usando os schemas do pacote carregado. Não há necessidade demonstrada de novos serviços ou alteração de telas para esta correção.

Mantenha a validação fiscal na DLL. Não crie no UniNFe parser JSON, cópia dos XSDs, enum de domínio ou listas de validação de `origem`/`documento`. Valores esperados independentes nos testes são necessários; não os obtenha refletindo as listas privadas da implementação. Preserve a confiança no retorno validado da DLL no caminho normal, sem acrescentar uma segunda validação redundante apenas para atender aos testes.

## 3. Selecionar e comprovar o pacote corrigido

1. Confira a versão exata em todos os `packages.config`, `HintPath` dos projetos clássicos e no `PackageReference` incondicional do `source/UniNFe.Test/UniNFe.Test.csproj`.
2. Use uma versão oficial que contenha a correção quando disponível. Não escolha uma versão apenas porque é numericamente maior: confira a origem e os domínios efetivos do pacote.
3. Se o pacote corrigido ainda não estiver publicado, use para validação local o pacote offline qualificado ou gere uma nova versão imutável pelo fluxo oficial da DLL (`source/packDFeOffline.bat` / `source/Packaging/Pack-DFe.ps1`). Não monte outro empacotamento. Referências a versões exclusivas do feed offline são temporárias e não podem integrar a entrega versionável do UniNFe; restaure-as ao terminar e registre a adoção oficial como pendência.
4. O pacote offline já qualificado é `20261214.1511.29`, com `AssemblyVersion=2026.12.14.1511` e SHA-256 da DLL `0DA34FCE4981E8C828BF5FE704F1E78750E7D537DB11402E81D74F2220EB2E37`. Ele foi produzido antes dos commits, com `ProductVersion` terminado em `+e5fba5ddc1f82ae3fdff88b79e9e9900376d8ad9`; o vínculo com o código corrigido está no checkpoint e na evidência, e não somente nesse identificador de base. Outro pacote terá seus próprios metadados e hashes.
5. Restaure e recompile os projetos antes de executar os testes. Não use somente o conteúdo preexistente de `bin` nem referências à DLL do checkout irmão. Preserve o consumo exclusivo via NuGet e os assets `lib/netstandard2.0`, incluindo `GeradorCIOTShared.dll` do mesmo pacote.
6. Registre a versão do pacote, `AssemblyVersion`, `ProductVersion`, localização e SHA-256 da DLL realmente usada pelos testes e pelas saídas relevantes. Confirme que correspondem ao pacote selecionado. Não altere `NuGet.Config` versionado para acrescentar o feed local.

## 4. Testes de compatibilidade do pacote

Crie uma classe focada, por exemplo `source/UniNFe.Test/AACBS/AACBSCompatibilidadeDominiosPacoteTests.cs`, seguindo o padrão de `AACBSCompatibilidadeNiPacoteTests`. Use os modelos e `ValidarSchema` do pacote efetivamente restaurado.

Monte retornos preenchidos sintéticos e estruturalmente válidos, mantendo todos os campos obrigatórios da família. Cubra:

1. Cada origem aceita em débitos e cada origem aceita em créditos. Inclua expressamente débito `23` e `56`, crédito `23`, `32`, `52` e o valor válido `0` em ambas.
2. Todas as origens exclusivas de débito rejeitadas em créditos: `21, 22, 24, 25, 26, 27, 28, 29, 30, 31, 33, 34, 50, 51, 53, 54, 55, 56`. Demonstre que, por exemplo, `31` e `56` são válidos em débito e inválidos em crédito.
3. Os 13 documentos atuais nas duas famílias, especialmente `83` e `98`, e a rejeição de `64` e `94` em ambas. Inclua representantes fora do domínio.
4. Validação XSD tanto do arquivo individual (`retArquivoDebitos` / `retArquivoCreditos`) quanto do ramo em `retBaixarArquivoRetorno`.
5. Desserialização, leitura das propriedades públicas e serialização novamente dos casos válidos com `XMLUtility` e `GerarXML()`, preservando os inteiros recebidos. Valide também o XML regenerado. Não suponha que desserializar sozinho executa validação XSD.
6. Apuração vazia continua válida; não confunda a rejeição de um item inválido com retorno vazio. Mantenha os testes existentes de NI 8/14 e de pedidos com CNPJ-base de oito dígitos.

Esses testes comprovam schemas/modelos do pacote. O parser JSON e o transporte controlado já têm testes próprios na DLL: não declare que devolver um XML pronto no UniNFe exercitou JSON ou HTTP real.

## 5. Processamento de arquivos e retomada local

Reaproveite `AACBSTestFixture` e a substituição `TaskAACBS.ExecutarServico`, com dados sintéticos. Use `AACBSProcessamentoTests` e `AACBSContextoRetornoTests` como referência.

- Processe pedidos de download de débitos e créditos e devolva envelopes com os novos códigos. Confirme a entrega integral em `<identificador>-ret-ped-aacbs-baixar-arquivo.xml`, a ausência de `.err` no sucesso, a preservação de `origem`, `documento`, dos demais campos e do identificador do pedido. Não altere extensões ou formato XML.
- Para XML fora do domínio, confirme o erro pelo fluxo existente e a ausência de entrega de XML de sucesso ou de conteúdo parcial. Não introduza mensagem com corpo remoto, URL assinada, credenciais ou exceção bruta.
- Simule falha local de publicação e recuperação por registro e por cópia, seguindo o teste `ReconciliacaoRecuperaDownloadAposTrocaDoRetornoDuranteExecucao`. Use retornos válidos com códigos novos e confirme a entrega após reconciliação, sem nova chamada ao executor.
- Cubra também resposta persistida fora do domínio atual. Ela não pode ser publicada como sucesso nem provocar nova execução remota durante a reconciliação. Preserve os mecanismos atuais de proteção da tentativa e o tratamento seguro já existente.
- Preserve a identificação da família, as conferências de tíquete já existentes, os destinos da empresa, os controles de duplicidade e o resultado indeterminado de aberturas. Não aproveite a tarefa para ampliar ou refatorar essas regras.

Um arquivo antigo com código removido pode ser recusado ao ser revalidado com o pacote novo. Registre isso na documentação: não migre, reescreva ou recodifique resultados históricos automaticamente e não faça reprocessamento remoto para mascarar a incompatibilidade.

## 6. Modelos e documentação

O modelo público de créditos `exemplos xml/AACBS/Retornos/creditos-0004-ret-ped-aacbs-baixar-arquivo.xml` usa `origem=0` e `documento=55`, ambos válidos. O modelo de débitos demonstra apuração vazia. Eles não precisam ser trocados por estarem incompatíveis.

Prefira recursos de teste próprios ou montagem por objetos/XML DOM para os cenários novos. `AACBSModelosTests` confere exatamente 26 modelos de envio e o conjunto de arquivos públicos. Se houver uma melhoria justificada nos exemplos públicos, revise conscientemente o inventário correspondente e mantenha o exemplo vazio; não amplie a pasta com cenários de teste negativos.

Atualize de forma breve a documentação AACBS de débitos, créditos e download para explicar:

- `origem` possui domínios diferentes para débitos e créditos;
- os códigos recebidos são preservados e devem ser interpretados conforme a família;
- o pacote atualizado é necessário para aceitar os códigos novos e aplica a rejeição dos códigos removidos;
- o formato XML continua `1.00`, e não há novos serviços ou parâmetros por esta correção;
- a recuperação local também usa o contrato do pacote instalado.

Use a skill de documentação exigida pelo `AGENTS.md` do UniNFe quando editar `docs`. Atualize os índices e o viewer quando as instruções do projeto exigirem. Não transforme essa entrega em revisão de ambientes, OAuth ou do fluxo de DARF.

## 7. Validação e entrega

Execute os testes novos e alterados e a regressão offline AACBS:

```powershell
dotnet test source/UniNFe.Test/UniNFe.Test.csproj --configuration Debug --no-restore --filter 'FullyQualifiedName~UniNFe.Test.AACBS' -v:minimal
```

Execute os builds da solução `source/uninfe.sln` em `Debug`, `Beta` e `Release`, com o MSBuild e a plataforma aplicáveis ao projeto. Confirme o pacote e o binário efetivamente usados; não apresente o binário anterior ou uma saída residual como prova do código adotado. Não rode outras suítes extensas sem necessidade demonstrada.

Ao terminar, informe:

1. O que precisou mudar no UniNFe e o que já era compatível.
2. Arquivos alterados e preservação das mudanças externas.
3. Versão e identidade do pacote/DLL usados em cada validação e situação final das referências: oficial adotada ou offline temporária restaurada.
4. Testes executados, resultados e builds Debug/Beta/Release, com limitações explícitas.
5. Evidências simples da entrega dos códigos novos ao ERP e da retomada sem nova execução simulada.
6. Eventuais pendências de publicação/adoção, distinguindo-as de validação fiscal real.

Encerre sem commit, push, publicação ou operação real. Caso a inspeção confirme que o código funcional do UniNFe já basta, entregue a adoção do pacote permitida, os testes de integração e a documentação; não crie alterações de produção apenas para aumentar o escopo.
