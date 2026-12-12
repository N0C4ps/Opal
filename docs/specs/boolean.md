# Tipo booleano

**Status:** valores, separação de tipos e representação em memória definidos; operadores e controle de fluxo ainda serão especificados.

## Valores e tipagem

Opal terá o tipo primitivo `bool`, cujos únicos valores são `true` e `false`.

`bool` é um tipo lógico distinto de todos os tipos inteiros. Não há conversão implícita entre booleanos e números: `1` não significa `true`, `0` não significa `false`, e expressões como `true + 1` são inválidas. Quando `if` for introduzido, sua condição deverá ter tipo `bool`; `if 1` será erro de tipo.

Qualquer conversão entre `bool` e outro tipo, caso venha a ser permitida, terá de ser explícita e especificada. A linguagem não herdará as conversões numéricas usadas por C ou C++.

## Representação em memória

Um `bool` ocupa exatamente um byte (8 bits) na memória:

- `false` é representado pelo byte `0`.
- `true` é representado pelo byte `1`.

Armazenamentos, campos e elementos de array booleanos deverão respeitar essa representação. O backend pode usar predicados ou valores menores em registradores e na IR interna, desde que carregamentos, gravações, layout e ABI observáveis preservem a representação de um byte e os únicos valores válidos sejam `0` e `1`.

Código Opal seguro deve sempre produzir booleanos válidos. Se uma futura operação de memória de baixo nível puder ler bytes arbitrários como `bool`, a regra para valores diferentes de `0` e `1` deverá ser definida junto com essa operação; eles não podem ser silenciosamente interpretados como `true`.

## Decisões futuras

- Operadores de igualdade, comparação, negação e lógica.
- Se os operadores lógicos usam avaliação de curto-circuito.
- Sintaxe e regras de fluxo de `if` e outras construções condicionais.
- Regras de ABI para `bool` ao cruzar limites com código externo.

## Estado da implementação

O lexer/parser, a análise semântica, a AST tipada, a IR e o backend atual reconhecem `bool`, `true` e `false`. A IR/backend representam valores escalares como predicados LLVM. Layout de armazenamento, arrays, operações booleanas e controle de fluxo aguardam as etapas correspondentes.
