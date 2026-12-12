# Verificações offline — 12/12/2026

Execuções sequenciais pelo orquestrador no Windows. Base Git e hashes dos fontes em [CHECKPOINT-CODIGO.csv](CHECKPOINT-CODIGO.csv); resultado e limites em [ENTREGA.md](ENTREGA.md). Não houve restore, publicação, instalação/registro COM, leitura de `.local/aacbs` ou chamada às APIs fiscais. As consultas às fontes públicas tiveram somente finalidade documental.

## Biblioteca e testes

Comandos a partir da raiz, com dependências previamente restauradas. `dotnet build` usa Debug quando não há `-c`.

```powershell
dotnet build "source/.NET Standard/Unimake.Business.DFe/Unimake.Business.DFe.csproj" --no-restore -v:q
dotnet build "source/.NET Standard/Unimake.Business.DFe/Unimake.Business.DFe.csproj" --no-restore -c INTEROP_Release -v:q
dotnet build source/Unimake.DFe.Test/Unimake.DFe.Test.csproj --no-restore -v:q
dotnet "source/Unimake.DFe.Test/bin/Debug/net10.0/Unimake.DFe.Test.dll" -trait "DFe=AACBS" -noLogo
dotnet build source/Unimake.DFe.Test/Unimake.DFe.Test.csproj --no-restore -c INTEROP_Release -v:q
dotnet "source/Unimake.DFe.Test/bin/INTEROP_Release/net10.0/Unimake.DFe.Test.dll" -trait "DFe=AACBS" -noLogo
```

Todos exit 0. Runner Debug: `Total: 879, Errors: 0, Failed: 0, Skipped: 0, Not Run: 0`. Runner INTEROP: `Total: 889, Errors: 0, Failed: 0, Skipped: 0, Not Run: 0`. São execuções da família afetada, sem rodar a suíte completa do repositório. Os 44 casos de `AACBSAmbientesTest` já haviam passado isoladamente e estão incluídos nesses totais.

As teorias verificam os oito métodos/URLs exatos em Produção e PRR, emissor comum, ausência de fallback na falta do endereço selecionado, cache separado e cota compartilhada, troca de ambiente antes da execução e durante OAuth, reinicialização e GET da URL assinada sem Bearer. A suíte conserva regressões dos DARFs assíncronos, NI 8/14, pedidos com raiz de oito dígitos, parser, XML e XSD. O teste de configuração ausente exercita diretamente o seletor privado por reflexão; não altera o recurso embutido de produção para simular corrupção.

## Aplicativos de exemplo

```powershell
$msbuild = 'C:\Program Files\Microsoft Visual Studio\18\Insiders\MSBuild\Current\Bin\MSBuild.exe'
& $msbuild Exemplos/CSharp/TreinamentoDLL.sln /t:Build /p:Configuration=Debug '/p:Platform=Any CPU' /v:minimal /nologo /m:1
powershell.exe -NoProfile -STA -ExecutionPolicy Bypass -File Exemplos/CSharp/AACBS/Testes/Testar-InterfaceOffline.ps1
& $msbuild Exemplos/CSharp/TreinamentoDLL.sln /t:Build /p:Configuration=Release '/p:Platform=Any CPU' /v:minimal /nologo /m:1
powershell.exe -NoProfile -ExecutionPolicy Bypass -File Exemplos/ObjectPascal/Testes/Testar-AACBSOffline.ps1
powershell.exe -NoProfile -ExecutionPolicy Bypass -File Exemplos/ObjectPascal/Testes/Testar-AACBSInterfaceOffline.ps1
powershell.exe -NoProfile -ExecutionPolicy Bypass -File Exemplos/VFP/TreinamentoUnimake/Testes/Testar-AACBSOffline.ps1
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "Exemplos/VB6/Aplicativo de exemplo 1/Testes/Testar-AACBSOffline.ps1"
powershell.exe -NoProfile -ExecutionPolicy Bypass -File Exemplos/xharbour/Unimake.DFe/Testes/Testar-AACBSOffline.ps1
pwsh -NoProfile -File docsplan/aacbs/scripts/Executar-AACBS003.ps1 -Offline
```

| Verificação | Resultado final |
| --- | --- |
| TreinamentoDLL C# Debug e Release | Compilação concluída, exit 0 em ambos |
| Interface WinForms | 129 verificações; 0 falhas |
| Lazarus, helper | 488 verificações; 0 falhas, FPC 3.2.2 x64 |
| Lazarus, interface | 263 verificações; 0 falhas, escala 144 PPI e tamanhos normal/mínimo |
| Visual FoxPro | 933 verificações; 0 falhas, execução nativa com classes simuladas |
| VB6 | Compilação nativa concluída; 1.964 verificações; 0 falhas |
| xHarbour | Compilação nativa concluída; 948 verificações; 0 falhas |
| Roteiro PowerShell | Verificações sintéticas concluídas; nenhum acesso local real importado |

O primeiro runner VFP falhou com erro 1734 num contexto legado sem a propriedade nova. A correção e as regressões passaram na execução final acima. Os demais fontes de código não foram alterados após seus checks finais. Artefatos gerados ficaram nas pastas locais já ignoradas dos runners; nenhum binário foi versionado. Não se somam verificações de interfaces aos casos xUnit como se fossem a mesma unidade de teste.

O build WinForms mantém o pacote oficial anterior; verifica a compilação e a interface, não a nova implementação PRR em runtime. O teste do helper C# incluído nos 879/889 casos usa seu fonte ligado ao projeto da DLL modificada, com transporte controlado. Nos quatro exemplos COM foram usados objetos simulados; a nova DLL/instalador ainda será necessária para uso real.

## Integridade e revisão

Comparação automática de `AN.xml` com HEAD: dez serviços, 30 comparações dos campos de produção/login/método sem divergência e versão `1.00` em todos. Sem alteração de modelos ou schemas XML AACBS. Checkpoint registra 27 fontes/testes/scripts modificados ou novos por SHA-256 e bytes. Não inclui credenciais ou arquivos privados.

Manifestos oficiais: 40 fontes locais conferidas (23 de 24/11, oito de 09/12, nove de 12/12), sem divergência de SHA-256/tamanho e sem alteração dos snapshots antigos. Revisão independente por leitura da base, configuração, testes e cinco exemplos: sem achado material. Precisões documentais foram incorporadas. Validação final: 352 links locais em 23 documentos, zero destinos ausentes.

Ao preparar o commit, `git diff --cached --check` identificou espaços no fim de linhas que já vieram nos HTMLs oficiais. As nove capturas foram preservadas integralmente. Foi acrescentado `.gitattributes` somente na pasta da captura de 12/12, com `*.html -text`, para impedir conversão LF/CRLF no checkout. SHA-256/tamanhos do índice e do conteúdo filtrado com `core.autocrlf=true` foram conferidos contra o manifesto, sem divergência. A checagem de whitespace dos demais arquivos passou com `git diff --cached --check -- . ':(exclude)docsplan/aacbs/fontes/2026-12-12/*.html'`. Nenhum fonte da biblioteca, exemplo ou teste mudou nesta conferência.

Não foi executado `Pack-DFe.ps1 -DryRun`: o fluxo oficial consulta serviços de pacotes/release notes, incompatíveis com a validação estritamente offline desta tarefa. Não foi criado fluxo alternativo nem alterado o UniNFe. Pacote novo, consumidor e habilitação real continuam pendentes.
