# Encerramento da adoção do pacote e da instalação INTEROP — 14/12/2026

O DEV informou que atualizou a DLL no exemplo C#, instalou a nova INTEROP e atualizou o UniNFe, com os commits já realizados, e determinou conferir, atualizar o plano e encerrar essas pendências. A conferência abaixo foi somente de leitura, sem restore, build, execução de testes, ativação COM ou chamada real. O [PDCA](../../PDCA.md) registra a atualização posterior à [consolidação inicial](ENTREGA.md).

## Itens encerrados e evidências locais

| Item | Resultado conferido |
|---|---|
| Publicação/disponibilização pelo DEV | Commit `d03ea1cb7` no repositório da DLL registra a publicação do pacote e a atualização do artefato oficial. O DEV confirmou a disponibilização. Esta conferência não consultou nuget.org nem publicou pacote |
| Exemplo C# — referências | `packages.config`, referência da DLL e os dois HintPaths usam `20261214.1700.25`, com `AssemblyVersion=2026.12.14.1700`. Atualização já versionada pelo DEV em `6c79c6f53` |
| Exemplo C# — pacote e Debug | A DLL do pacote local e a da saída Debug coincidem em versão, ProductVersion e SHA-256. Seus XSDs embutidos contêm os domínios atuais de débitos e créditos |
| Instalação INTEROP | Os dez serviços AACBS e seus dez modelos de envio estão registrados nas visões COM 32 e 64 bits: 20 registros por visão, sem ausências ou referências divergentes. Todos apontam para `C:\Program Files (x86)\Unimake\Unimake.DFe\Unimake.Business.DFe.DLL`, Assembly/FileVersion `2026.12.14.1700`; arquivo presente e schemas atualizados. Não foi instanciado um objeto COM |
| UniNFe — adoção permanente | Commit `f549a26e` atualiza os 21 arquivos de referência: dez projetos clássicos com seus `packages.config` e o `UniNFe.Test.csproj`, todos em `20261214.1700.25`. A DLL do pacote e as saídas consultadas do teste Debug e do aplicativo Release coincidem com a DLL .NET do exemplo C# |
| UniNFe — testes e documentação de domínios | Commit `bd0a8ca5` adiciona os testes de compatibilidade do pacote e de integração/retomada, com atributo auxiliar para os casos de domínio; commit `aaae1b71` registra a documentação correspondente. A tarefa de adoção/domínios preparada no prompt foi implementada e versionada. Não foi encontrada nova contagem de execução nos registros consultados; testes não foram reexecutados nesta conferência |

Identidade da DLL .NET do pacote, do C# Debug e das saídas do UniNFe consultadas:

- FileVersion/AssemblyVersion: `2026.12.14.1700`.
- ProductVersion: `20261214.1700.25+d0d4b904275773b9b643e6d7d01b4e6079408794`.
- SHA-256: `9BF386697F52AD2F3A6E2D9FFB90D8CF67548438E895BB5AB8CA477B02217FE8`.

Identidade da DLL INTEROP instalada, distinta do binário .NET por sua compilação COM:

- FileVersion/AssemblyVersion: `2026.12.14.1700`.
- ProductVersion: `1.0.0+d03ea1cb741a42f09be00a251f78ca22bf87ee6d`.
- SHA-256: `21C7DB67091FB7EB0C9D36D1447A9F3FA29A8ACDCBB2AAD2AE936198D202D316`.

As duas DLLs contêm as 23 origens de débito, cinco origens de crédito e 13 documentos atuais por família. A inspeção leu os XSDs embutidos, sem executar parser, transporte ou serviço fiscal. A conferência do registro comprova a associação dos ProgIDs ao arquivo instalado; não equivale a teste de execução de cada aplicativo COM.

## Limites e pendências que permanecem

A saída local **Release do exemplo C# ainda contém `20261211.1140.10`**, artefato de compilação anterior. O projeto e a saída Debug já estão atualizados. Esta conferência não recompilou o Release e esse binário antigo não deve ser usado para validar ou distribuir a correção; a geração de uma próxima saída Release deve usar o pacote já referenciado. Esse resíduo não reabre a atualização das referências concluída pelo DEV.

Não houve nova execução das suítes ou dos builds nesta conferência. As provas anteriores de 292 casos focados da DLL, 506 testes do consumidor e três builds continuam vinculadas ao pacote offline e aos checkpoints originais; não são reapresentadas como execução do pacote oficial `20261214.1700.25`.

Continuam abertas a [adaptação funcional PRR do UniNFe e do roteiro](../../PENDENCIA-PRR-UNINFE.md), a pausa dos testes reais, RAD-01 indeterminada, PCONT HTTP 403 sem recibo, pagamentos/recolhimentos HTTP 404/502, débitos com itens reais e as demais [condições de retomada](../PAUSA-TESTES-REAIS-2026-12-11/REGISTRO.md). Os READMEs e a cobertura opcional dos exemplos COM com XMLs preenchidos podem ser melhorados futuramente.

Os commits informados já existiam e não foram refeitos. Os checkouts estavam limpos ao iniciar esta conferência; nenhum fonte, referência, binário, instalador, credencial ou journal foi alterado. Somente os documentos do plano recebem este encerramento.

Verificação documental deste complemento: oito Markdown em UTF-8, 198 destinos de links locais existentes e `git diff --check` aprovado. Revisão independente do agente `encerrar_adocao_uninfe`, com modelo/esforço herdados da sessão, sem falhas concretas. A conferência manteve o UniNFe sem alterações locais e preservou os checkpoints e o JSON de verificação da consolidação inicial.
