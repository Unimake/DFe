# Pendência PRR do consumidor UniNFe — 12/12/2026

O incremento PRR adapta somente a DLL, os cinco exemplos e a documentação neste checkout. O DEV excluiu a implementação no UniNFe desta tarefa. Este registro prepara uma tarefa separada e não autoriza editar `C:\projetos\github\UniNFe`, alterar suas referências ou executar o consumidor. A [evidência PRR](evidencias/PRR-2026-12-12/ENTREGA.md) distingue essa pendência da validação offline da DLL.

## AACBS-UNINFE-PRR — configuração, retomada e validação

Responsável futuro: equipe do UniNFe, em tarefa explicitamente autorizada naquele repositório. Antes da alteração, conferir o estado real da integração e as instruções locais; a existência dos prompts anteriores não comprova que tenham sido executados.

| Área | Trabalho concreto e critério de aceite futuro |
| --- | --- |
| Aba AACBS | Disponibilizar seleção explícita e independente para Produção e Produção Restrita; conferir carregamento, edição e gravação de `Empresa.AACBSAmbiente`. Não derivar esse valor da aba NF-e, de `Empresa.AmbienteCodigo`, do tipo principal da empresa ou do build Beta/Debug/Release. |
| Persistência e leitura | `AACBSAmbiente=1` significa produção e `AACBSAmbiente=2` significa PRR. Validar ausente, zero e valores fora de `1/2` conforme a política de migração definida para o consumidor. Não converter silenciosamente `2` em `1`. Conferir a configuração existente antes de definir qualquer valor padrão ou migração. |
| Montagem da configuração DLL | Mapear `1` para `TipoAmbiente.Producao` e `2` para `TipoAmbiente.Homologacao`, em cada tarefa AACBS. Inicializar o serviço depois de definir o ambiente. Se a empresa mudar de ambiente durante o fluxo, reconstruir/reinicializar o serviço e aplicar a verificação do contexto persistido antes de transportar. |
| Tíquetes e retomada | Persistir ambiente original junto de família, contribuinte, credencial/contexto e tíquete. Validar esse contexto ao retomar situação, link e download, inclusive após reinício. Um registro de produção não se torna PRR pela alteração da configuração da empresa; tíquetes opacos e URLs assinadas não permitem inferir o ambiente. Tratar registros legados sem ambiente de modo explícito, sem fallback. |
| Modelos e documentação | Atualizar modelos de configuração, exemplos por arquivos e documentação do fluxo AACBS para os valores `1/2`, ambiente independente da NF-e, ausência de fallback e preservação do ambiente original. Os XMLs fiscais continuam na versão Unimake `1.00`. |
| Testes offline do consumidor | Cobrir persistência dos dois valores, rejeição/migração explícita dos demais, mapeamento de todas as tarefas, configuração NF-e diferente da AACBS, mudança após inicialização e retomada de tíquete/link após troca de ambiente. Contar requests e provar ausência de chamadas ao ambiente alternativo. |
| Pacote e execução | Quando a tarefa do consumidor for executada, gerar um pacote offline novo da DLL pelo fluxo oficial `source/packDFeOffline.bat`, restaurar exatamente essa versão no UniNFe e executar os testes/builds relevantes. Conferir que o pacote contém apenas `lib/netstandard2.0`, com a DLL principal e `GeradorCIOTShared.dll` validada pelo fluxo oficial. Não introduzir `ProjectReference` nem montar pacote paralelo. A referência local não deve ser commitada no UniNFe enquanto a versão não existir no nuget.org. |

O pacote instalado anteriormente no consumidor ou no exemplo C# não demonstra a implementação PRR deste checkout. Seus builds podem provar compatibilidade da superfície pública usada, mas a validação do incremento no consumidor exige o pacote novo efetivamente restaurado. Não se exige nesta tarefa um teste do UniNFe com pacote antigo como substituto dessa prova.

O fluxo oficial de empacotamento, incluindo `-DryRun`, consulta fontes NuGet/GitHub e pode restaurar dependências; ele não foi executado neste incremento limitado a verificações offline. A validação e o consumo do pacote permanecem pendentes na tarefa separada, sem publicação.

## AROTEIRO-PRR — suporte real legado, antes de eventual retomada

Responsável futuro: equipe AACBS, após liberação explícita do DEV. Esta pendência não libera testes reais e não exige modificar metadados privados agora.

O módulo [AACBS-RoteiroLocal.psm1](scripts/AACBS-RoteiroLocal.psm1) pertence ao roteiro histórico: `Assert-RealEnvironment` bloqueia PRR e `New-AACBSConfiguracao` fixa produção no caminho real atualmente permitido. A adaptação offline da DLL não altera esse mapeamento nem torna o estado privado anterior executável em PRR.

Antes de usar esse roteiro em PRR, adaptar e validar offline a seleção `ProducaoRestrita` → `TipoAmbiente.Homologacao=2`, preservando `ProducaoBeta` → `TipoAmbiente.Producao=1`. Rever conjuntamente o loader, gates de liberação, orçamentos por operação, journal, cache/cota de tokens e retomada com ambiente persistido. Separar os contratos e checkpoints históricos dos novos: não reinterpretar os registros legados de DARF síncrono como entradas do contrato assíncrono ou remover os bloqueios de resultado indeterminado. Conferir como tratar registros privados sem ambiente, sem migrá-los silenciosamente.

O cache continua isolando o token por ambiente, enquanto o limite conservador de duas emissões/hora permanece coordenado por emissor e ClientID. A revisão deve provar offline que mudar ambiente, reiniciar o roteiro ou ler metadados antigos não gera login ou abertura extra. Qualquer cenário real exige empresa, credencial/habilitação, ambiente, operações e orçamento novamente liberados pelo DEV, além da reconciliação aplicável. A pausa de 11/12, o PCONT HTTP 403 e a RAD-01 permanecem íntegros.
