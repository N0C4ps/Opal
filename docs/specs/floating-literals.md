# Literais flutuantes

**Status:** regras de literais decimais e hexadecimais e constantes especiais implementadas.

## Literais decimais

Um literal flutuante decimal deve ser distinguível de um literal inteiro por conter ponto decimal ou expoente decimal (`e`/`E`). Exemplos válidos incluem `3.14`, `1.5e10`, `2.5e-4` e `1e6`.

Quando houver ponto decimal, deve haver pelo menos um dígito decimal dos dois lados. Portanto, `3.14` é válido; `.5` e `5.` são erros de compilação. A forma científica pode omitir o ponto decimal, desde que tenha expoente, como `1e6`.

O expoente decimal usa `e` ou `E`, seguido opcionalmente de `+` ou `-` e obrigatoriamente de um ou mais dígitos: `1e10`, `1E+10` e `1e-10`. Expoente sem dígitos é inválido.

## Separadores visuais

O separador é `_`, com a mesma regra dos literais inteiros: somente entre dois dígitos válidos da sequência numérica correspondente. Ele pode separar grupos no significando e no expoente.

Não pode aparecer no início ou fim de uma sequência de dígitos, duplicado, junto ao ponto decimal, junto ao marcador de expoente ou entre o marcador/sinal do expoente e seus dígitos. Exemplos inválidos: `3_.14`, `3._14`, `3.14_`, `1_e6`, `1e_6`, `1e+_6` e `1__000.0`.

## Tipagem e inferência

Literais flutuantes sem contexto inferem `f64`. Um contexto que exige `f32` adapta o literal diretamente a `f32`, com arredondamento para esse formato. Isso não autoriza conversão implícita entre valores já tipados `f32` e `f64`; as conversões entre valores tipados serão explícitas.

Literais não têm sufixos de tipo. A faixa, arredondamento e avaliação de constantes seguem a especificação de [floating-point.md](floating-point.md).

## Literais hexadecimais

Literais flutuantes hexadecimais fazem parte da primeira implementação. Usam prefixo `0x`, dígitos hexadecimais e expoente binário marcado obrigatoriamente por `p` ou `P`, com expoente decimal opcionalmente sinalizado. Exemplo: `0x1.fp3` representa uma significanda hexadecimal multiplicada por uma potência de dois.

O ponto hexadecimal, quando presente, exige ao menos um dígito hexadecimal antes e depois dele. Assim, `0x1.fp3` é válido; `0x.1p3` e `0x1.p3` são inválidos. Sem ponto, o expoente binário continua tornando a forma explicitamente flutuante, por exemplo `0x1p3`.

Separadores `_` seguem a regra de cada sequência de dígitos: só entre dígitos hexadecimais no significando e entre dígitos decimais no expoente. Nunca ficam junto ao prefixo, ponto, `p`/`P` ou sinal do expoente.

## NaN e infinito

NaN e infinito não são literais mágicos soltos. Os valores especiais são acessados explicitamente pelo tipo e pela precisão desejada, com os nomes `f32.NAN`, `f32.INFINITY`, `f64.NAN` e `f64.INFINITY`.

Palavras soltas como `NaN`, `Inf` ou `Infinity` não são formas de literal flutuante. As constantes tipadas não têm sufixo e deixam explícito se o valor é `f32` ou `f64`.

## Estado da implementação

O lexer/parser, a análise semântica, a AST tipada, a IR e o backend atuais reconhecem estes literais e as constantes `f32.NAN`, `f32.INFINITY`, `f64.NAN` e `f64.INFINITY`. Strings e escapes de byte não são implementados nesta etapa.
