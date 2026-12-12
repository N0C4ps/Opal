# Tipo de caractere

**Status:** significado Unicode, escapes básicos e representação definidos; conversões ainda serão especificadas.

## Tipo `char`

`char` representa exatamente um Unicode Scalar Value válido, não um byte ASCII disfarçado. Exemplos incluem `'A'`, `'ç'` e `'🚀'`.

O domínio é o conjunto de valores escalares Unicode: de `U+0000` a `U+D7FF` e de `U+E000` a `U+10FFFF`. Os valores surrogate `U+D800` a `U+DFFF` não são valores escalares e nunca podem existir em um `char` válido. Valores acima de `U+10FFFF` também são inválidos.

## Representação física e invariantes

Um `char` ocupa 32 bits (4 bytes), com o valor escalar representado como um `u32`. Isso oferece armazenamento de tamanho fixo e acesso ao valor em O(1), sem decodificação UTF-8 variável para obter o escalar já armazenado.

A criação ou conversão para `char` deve validar que o valor está no domínio Unicode Scalar Value. A representação interna não pode permitir surrogates ou valores fora do limite Unicode. Operações futuras de memória de baixo nível terão de preservar ou validar esse invariante.

## `char` não é texto UTF-8

- Para manipular bytes ASCII, bytes de UTF-8 ou texto bruto na memória, use `u8` ou mecanismos de texto que serão definidos futuramente.
- Para representar um único valor escalar Unicode com validade semântica, use `char`.

`char` não representa necessariamente um grafema completo (o que uma pessoa percebe como um caractere visual). Uma letra seguida de marca combinante, ou um emoji composto por emoji base, modificador e joiner, pode conter vários valores escalares e, portanto, vários `char`. O modelo de strings poderá fornecer operações de grapheme cluster depois, caso seja desejado.

## Literais

A forma de um literal de caractere é `'A'`, com um único valor escalar. As sequências de escape definidas para caracteres estão em [escape-sequences.md](escape-sequences.md); `\xHH` não é permitido em `char`, e `\u{...}` representa valores Unicode por código. O lexer atual decodifica UTF-8 e rejeita sequências inválidas ou valores que não sejam escalares Unicode.

## Estado da implementação

O lexer/parser, a análise semântica, a AST tipada, a IR e o backend atual reconhecem literais `char` como escalares Unicode e os representam como `i32` na IR LLVM. Strings e grapheme clusters continuam fora desta etapa.
