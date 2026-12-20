---
name: redmine-issues-rules
description: Regras de redação em Textile para tickets de Bug e Funcionalidade do Redmine.
---

Use estas regras quando o DEV solicitar um ticket. Achados de revisão continuam no próprio parecer até que o DEV solicite um cadastro separado.

## Regras comuns

- Escreva em pt-BR e preserve termos técnicos em inglês quando necessário.
- Crie um título curto que identifique o componente afetado e a mudança ou o sintoma. O título vai no campo **Título**, separado da descrição.
- Redija a descrição em Textile, com cabeçalhos como `h3. Contexto técnico`, seguidos de uma linha em branco. Use `*` para listas e `#` para passos numerados, sempre a partir da primeira coluna. Preserve as linhas completas.
- Use detalhes do pedido ou de evidências verificáveis. Quando uma etapa de reprodução essencial for desconhecida, indique o último cenário observado e o que falta confirmar. Formule critérios com resultados observáveis.

## Funcionalidade

Abra a descrição com a história **Como / Quero / Para que**, identificando quem precisa da mudança, a ação desejada e o resultado. Em `h3. Contexto técnico`, registre os componentes, regras e limites relevantes. Em `h3. Critérios de aceitação`, descreva cenários verificáveis. Repita esses critérios no campo **Critério de validação** do formulário.

## Bug

Descreva o defeito em seções de Textile, mantendo o fluxo da reprodução até a validação.

- `h3. Descrição do problema` com o sintoma, o impacto e, quando conhecidos, ambiente, versão, dados relevantes e mensagem de erro.
- `h3. Como reproduzir` com pré-condições, dados necessários e passos numerados.
- `h3. Resultado atual` e `h3. Resultado esperado` com o efeito observado e o comportamento correto.
- `h3. O que corrigir` com a área afetada e o comportamento a restaurar. Registre a causa somente quando confirmada.
- `h3. Como validar a correção` com o resultado que deve ser observado ao repetir a reprodução e os cenários de regressão pertinentes.
