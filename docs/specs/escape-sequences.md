# Sequências de escape

**Status:** escapes básicos, validação, escapes Unicode e uso em `char` implementados; strings e escapes de byte em strings ficam para etapa futura.

## Escapes básicos

| Escape | Valor |
| --- | --- |
| `\n` | quebra de linha, `0x0A` |
| `\r` | retorno de carro, `0x0D` |
| `\t` | tabulação horizontal, `0x09` |
| `\0` | caractere nulo, `0x00` |
| `\\` | barra invertida literal, `0x5C` |
| `\'` | aspas simples literal, `0x27` |
| `\"` | aspas duplas literal, `0x22` |

`\0` é intencionalmente explícito e legível para buffers, código de baixo nível e interoperabilidade com C.

## Escape de byte

`\xHH` representa exatamente um byte, de `0x00` a `0xFF`, em que `H` é um dígito hexadecimal ASCII. São exigidos exatamente dois dígitos hexadecimais depois de `\x`; maiúsculas e minúsculas são aceitas nos dígitos.

O comportamento de `\xHH` em strings ainda depende da representação que Opal escolher para strings e bytes. Ele não deve silenciosamente produzir uma sequência UTF-8 inválida se strings forem definidas como texto Unicode.

## Escape Unicode

`\u{H..}` representa um Unicode Scalar Value usando de 1 a 6 dígitos hexadecimais ASCII dentro de chaves obrigatórias. Por exemplo, `\u{1F680}` representa `🚀`.

O compilador rejeita chaves ausentes, zero dígitos, mais de seis dígitos, caracteres não hexadecimais, valores acima de `U+10FFFF` e surrogates entre `U+D800` e `U+DFFF`. Esse escape produz um escalar Unicode, não uma sequência de bytes UTF-8.

## Erros e formas proibidas

Escape desconhecido é erro de compilação. `\q` e `\a`, por exemplo, não removem a barra invertida nem são interpretados silenciosamente.

Escapes octais como `\077` e escapes legados `\v`, `\f`, `\b` e `\a` não fazem parte da linguagem.

## Literais `char`

Um literal `char` entre aspas simples deve representar exatamente um Unicode Scalar Value: um caractere de origem válido ou uma sequência de escape que produza um único valor escalar. Aspas vazias e conteúdo com mais de um escalar são erros.

`\u{...}` sempre produz um único escalar e pode representar qualquer valor válido do domínio de `char`. Os escapes de controle como `\n`, `\r`, `\t` e `\0`, além dos escapes de aspas, também representam um único valor.

`\xHH` não é permitido em literais `char`: ele representa um byte, não um valor escalar Unicode. Para representar um caractere por seu valor numérico, use `\u{...}`. O escape de byte poderá ser usado em futuros contextos de bytes, conforme a representação de strings e buffers for especificada.

## Raw strings futuras

Quando strings forem introduzidas, a forma recomendada para strings brutas é `r"..."`. Nela, a barra invertida não inicia escapes, facilitando expressões regulares, caminhos Windows e texto com muitas barras. Por exemplo:

```opal
r"C:\pasta\arquivo"
```

Essa proposta não define ainda como incluir aspas duplas no conteúdo, strings multilinha, delimitadores alternativos nem a codificação e o tipo das strings. Raw strings são uma decisão para a futura sintaxe de strings, não uma construção implementada agora.

## Estado da implementação

O lexer/parser atual valida e decodifica escapes de `char`, incluindo UTF-8 de origem e `\u{...}`. `\xHH` é rejeitado em `char`; seu uso em strings ou buffers aguarda a definição desses tipos. Strings Opal continuam sem suporte.

