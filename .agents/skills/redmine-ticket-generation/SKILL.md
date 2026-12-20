---
name: redmine-ticket-generation
description: Cadastra tickets de Bug e Funcionalidade no projeto UniNFe do Redmine pelo navegador e retorna o link confirmado. Use quando o DEV pedir para abrir, criar ou registrar um ticket, ou pedir explicitamente um rascunho.
---

## Preparação

- Leia as [regras de redação dos tickets](../../rules/redmine-issues-rules.md). Use o contexto e as evidências disponíveis para preparar o título, a descrição e os critérios de validação em pt-BR.
- Use **Bug** para defeito ou regressão em comportamento existente e **Funcionalidade** para capacidade nova. Respeite o tipo indicado pelo DEV. Se o tipo ficar ambíguo após a leitura do contexto, esclareça apenas esse ponto.
- Crie uma tarefa por demanda independente solicitada. Um pedido de ticket autoriza o cadastro direto. Se o DEV pedir explicitamente um rascunho, entregue apenas o texto.

## Cadastro no Redmine

1. Abra [Nova tarefa no projeto UniNFe](http://redmine.unimake.com.br/projects/uninfe/issues/new) em uma nova aba no navegador com a sessão autenticada do DEV. Se a sessão tiver expirado, encaminhe o login ao DEV pelo fluxo de controle manual do navegador e retome na mesma aba.
2. Confirme o projeto **UniNFe** e selecione **Tipo** pelo nome exibido, **Bug** ou **Funcionalidade**. Aguarde a atualização dos campos e leia novamente o formulário antes de preencher. Use os rótulos atuais da tela para localizar os controles.
3. Preencha **Título** e **Descrição** separadamente. Insira o Textile diretamente na descrição. Para **Funcionalidade**, selecione ou confirme **Tamanho = 0** e preencha **Critério de validação** com os critérios verificáveis da descrição. Para **Bug**, coloque a reprodução e a validação na descrição e ignore **Tamanho**, que fica ausente. Se **Tipo do BUG** estiver disponível, use a classificação informada pelo DEV ou mantenha **--A Definir--**. Preserve o valor padrão de **Tamanho Anterior**.
4. Nos dois tipos, selecione sempre a opção **backlog** em **Sprint**. Se **Banco de Dados** estiver disponível no formulário, preencha com `não se aplica`. Para os demais campos, use os valores informados pelo DEV ou os padrões do formulário. Se faltar uma informação indispensável que não possa ser resolvida com essas regras, peça apenas o dado faltante.
5. Confira projeto, tipo, título, descrição e campos obrigatórios. Clique em **Criar** e verifique o retorno. Se houver erro de validação, corrija os campos pertinentes e envie novamente. Se o resultado do envio for incerto, procure a tarefa no projeto pelo título e confira o tipo e o conteúdo. Reenvie somente se confirmar que o primeiro envio falhou. Quando não for possível determinar se a gravação ocorreu, informe a incerteza.
6. Confirme a criação pelo número e pelo título da tarefa na página resultante ou no link exibido pelo Redmine. Deixe a página da tarefa disponível ao DEV e responda com um link clicável no formato **#número — título**, usando a URL confirmada pelo navegador.
