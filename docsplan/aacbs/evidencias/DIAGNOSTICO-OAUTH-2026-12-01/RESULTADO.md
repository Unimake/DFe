# Diagnóstico pontual OAuth AACBS — 01/12/2026

## Autorização e escopo

O DEV informou que o par antigo deixou de aparecer no portal da Receita, gerou outro par e confirmou a mudança de ambos os valores. Após receber o comando oficial `Configurar-AcessoLocal.ps1 -AtualizarCredenciais`, confirmou a regravação e a verificação offline. Autorizou uma única execução real de `Unimake.Business.DFe.Servicos.AACBS.Autenticar`, sem cache de outra execução, retentativa ou consulta fiscal.

O acesso foi lido por `Read-LocalAccess` do mecanismo oficial, com validação explícita de Produção Beta. Durante essa execução pontual de autenticação direta, nenhuma configuração do UniNFe foi lida ou alterada. Não foram registrados ClientID, ClientSecret, Authorization, token, corpo remoto, descrição OAuth ou cabeçalhos remotos.

## Resultado observado

| Campo | Valor |
|---|---|
| Início em Brasília | 01/12/2026 09:49:29.943 (UTC−03) |
| Início UTC | 2026-12-01T12:49:29.9434554Z |
| Fim UTC | 2026-12-01T12:49:30.5957115Z |
| Ambiente local | ProducaoBeta; TipoAmbiente.Producao na DLL |
| Operação | Autenticar explícito |
| Método e endpoint | POST https://api.receitafederal.gov.br/token |
| HTTP recebido | 200 |
| Código OAuth de erro | Ausente |
| Emissão de token | Sim; valor não exibido nem persistido pelo diagnóstico |
| Entradas de transporte observadas | 1 |
| Consulta fiscal | Nenhuma |
| Cache persistido | Não lido nem utilizado |
| Retentativa | Nenhuma |
| PowerShell | 7.6.9, processo novo PID 38772 |
| AssemblyVersion / FileVersion | 2026.11.30.1712 |
| DLL carregada | source/Unimake.DFe/Compilacao/Release/netstandard2.0/Unimake.Business.DFe.dll |
| SHA-256 da DLL | 7E906DDC43F515D65ADB7BC93B56CD705816C4D75E0823E2D4C0BCDED353B88E |

A DLL foi recompilada deste checkout em Release com `--no-restore` antes da execução, preservando a versão externa já presente no projeto. Um processo separado validou o carregamento e a construção do serviço com valores sintéticos, sem chamada remota, antes da execução real. O processo real utilizou somente o leitor de acesso e o carregador de assembly oficiais; não executou `Invoke-AACBSLocal`, `Get-ExecutionToken` ou fluxos fiscais. O HTTP e a quantidade de entradas foram acompanhados pelo canal de observação existente.

## Histórico e comparação local

- Prova verificada: [real-creditos.log](../AACBS-004/tentativa-0001/real-creditos.log), primeira linha, registra Autenticar com HTTP 200 em 2026-11-25T00:58:09.2864736Z, equivalente a 24/11/2026 21:58:09 em Brasília.
- Relato do DEV, não reexecutado aqui: em 30/11/2026 15:28:23, Autenticar direto no PowerShell 7 com o par então lido do UniNFe retornou HTTP 400 e invalid_client.
- Relato do DEV, não reexecutado aqui: em 01/12/2026 09:37:20, o pedido creditos-0006 recebeu HTTP 400 e invalid_client na autenticação auxiliar, antes do POST fiscal.

O [checkpoint final da AACBS-004](../AACBS-004/tentativa-0001/CHECKPOINT-FINAL.csv) permite vincular o código usado na prova ao conteúdo preservado no commit `9c15eb82ad2125f5830fd7d03446d12120eae820`: os hashes de Servicos/AACBS/ServicoBase.cs e Servicos/Config/AACBS/AN.xml coincidem com o manifesto. A entrega citava uma base Git anterior com alterações da etapa ainda pendentes; por isso a comparação usou os arquivos conferidos pelo checkpoint.

A comparação com o código atual confirmou a mesma montagem de requisição: form-encoding separado de ClientID e ClientSecret, junção com dois-pontos, UTF-8/Base64 para Basic, formulário grant_type=client_credentials, POST /token e Accept application/json. Endpoint, opções de redirecionamento/cookies/certificado e implementação do executor HTTP também permanecem iguais. A alteração posterior em ServicoBase acrescenta a propagação segura da falha auxiliar depois de receber e validar o retorno; não muda a requisição de token.

## Conclusão e limites

O erro invalid_client não se reproduziu nesta execução com o par recém-gravado no acesso local da DLL. Isso comprova a emissão de token nessa tentativa; não identifica a causa das rejeições anteriores nem comprova igualdade entre os valores locais e os atualmente carregados pelo UniNFe. Também não comprova habilitação para consultar créditos ou outros recursos fiscais, que não foram chamados.

Nenhuma nova tentativa automática deve ser feita para confirmar este sucesso. O plano AACBS permanece encerrado com suas ressalvas anteriores; esta evidência não libera DARF, retomada fiscal ou chamadas adicionais.

## Conferência posterior do UniNFe — somente leitura

Após o DEV pedir a investigação do consumidor, foi identificado o processo UniNFe PID 42252, iniciado em 01/12/2026 às 09:35:55. A consulta de leitura do caminho do executável confirmou `C:\projetos\github\UniNFe\source\uninfe\bin\Release\UniNFe.exe`. Nenhuma memória do processo foi lida ou modificada.

Foi comparado o cadastro principal dessa instalação com o acesso local da DLL, usando o leitor oficial da DLL e o método de desproteção do próprio NFe.Settings para obter o segredo apenas em memória. A saída continha somente resultados de igualdade e metadados operacionais, sem valores, trechos ou hashes das credenciais.

| Verificação do cadastro principal | Resultado |
|---|---|
| AACBS habilitado | Sim |
| Ambiente | 1, Produção Beta |
| Matriz igual à configuração local da DLL | Sim |
| ClientID igual ao que autenticou na DLL | **Não** |
| ClientSecret desprotegido corretamente | Sim |
| ClientSecret igual ao que autenticou na DLL | **Sim** |
| ClientID igual ignorando maiúsculas/minúsculas | Não |
| IDs com o mesmo comprimento | Sim |
| ID salvo é prefixo do ID que autenticou | Não |
| Espaços nas extremidades dos campos salvos | Não |
| Última gravação do cadastro principal | 30/11/2026 15:16:11.7198815, Brasília |
| Pasta de envio do cadastro | D:\testenfe\ENVIO |

O arquivo `D:\testenfe\Retorno\creditos-0006-ret-ped-aacbs-consultar-creditos.err` foi conferido sem reproduzir seu conteúdo integral: gravação em 01/12/2026 às 09:37:20.4842971, Brasília; categoria Autenticação; HTTP 400; código permitido invalid_client.

O código do consumidor copia os campos da aba para Empresa e daí para uma nova Configuracao da DLL, sem transformar o identificador ou implementar outro Basic. Não foi encontrada, neste fluxo, uma regra que explique a alteração do ClientID. A tela também não impõe um limite curto que explique a divergência: os IDs comparados têm o mesmo tamanho, abaixo do limite herdado do controle. O segredo protegido foi recuperado corretamente. As referências e cópias locais de Unimake.DFe no UniNFe apontam para o pacote 20261130.1712.53, com AssemblyVersion 2026.11.30.1712.

A divergência demonstrada é de configuração: o cadastro principal contém o segredo do par que autenticou, acompanhado de outro identificador. Falta alinhar o ClientID desse cadastro ao par válido e salvar pela aba AACBS, permitindo a recarga normal ao sair das configurações. Não foi alterado o cadastro nem iniciada chamada remota durante esta conferência. A igualdade depois dessa correção pode ser verificada offline; o comportamento remoto do UniNFe após a correção ainda não foi testado.

O cadastro CIOT possui configurações AACBS próprias que também divergem do acesso local válido, reforçando que as credenciais são por cadastro. Ele não é o proprietário do pedido creditos-0006 da pasta principal. Além disso, o UniNFe pode reapresentar um erro já registrado para o mesmo identificador sem nova autenticação; o pedido anterior não deve ser repetido como forma de validar a atualização.

## Regravação confirmada e conferência offline

Após o DEV atualizar o cadastro principal do UniNFe, a comparação foi repetida em 01/12/2026 às 10:16:33.3850593, Brasília. A última gravação do arquivo passou a ser 01/12/2026 às 10:04:48.0685341, Brasília.

ClientID e ClientSecret agora coincidem exatamente, com comparação ordinal, com o par local da DLL que obteve HTTP 200 às 09:49. O segredo protegido foi recuperado corretamente; AACBS continua habilitado, com Produção Beta e a mesma matriz. Esta conferência foi somente de leitura do cadastro salvo, sem exposição de valores, alteração do UniNFe ou chamada remota. O funcionamento remoto do consumidor após a atualização permanece sem novo teste nesta investigação.
