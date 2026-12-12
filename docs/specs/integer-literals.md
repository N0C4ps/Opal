# Literais inteiros

**Status:** bases, separadores, tipagem contextual e negação de literais implementados.

## Bases suportadas

Opal aceita quatro bases para literais inteiros:

| Base | Prefixo | Dígitos | Exemplo |
| --- | --- | --- | --- |
| Decimal | nenhum | `0`–`9` | `42`, `1_000` |
| Hexadecimal | `0x` | `0`–`9`, `a`–`f`, `A`–`F` | `0xFF`, `0x1A_2B` |
| Binária | `0b` | `0`, `1` | `0b1010_0101` |
| Octal | `0o` | `0`–`7` | `0o755` |

Os prefixos são escritos em minúsculas (`0x`, `0b`, `0o`). Dígitos hexadecimais aceitam letras maiúsculas ou minúsculas.

## Zeros à esquerda

Um literal decimal não pode ter zeros à esquerda: `0755` e `010` são erros de compilação, não octal nem decimal alternativo. O zero decimal é escrito como `0`; para octal, use o prefixo explícito, como `0o10`.

Separadores não podem ser usados para contornar a regra de zeros à esquerda: um literal decimal iniciado por zero seguido de outros dígitos continua inválido.

## Separadores visuais

O sublinhado (`_`) pode separar grupos de dígitos para facilitar a leitura. Ele só pode aparecer entre dois dígitos válidos para a base daquele literal.

São erros: sublinhado logo após o prefixo (`0x_FF`), no início ou fim do corpo numérico, duplicado (`1__000`) ou adjacente a um dígito inválido para a base. Assim, `0b102`, `0o8` e `0xG1` também são literais inválidos.

## Sem sufixos e inteiro abstrato

Literais inteiros não têm sufixos de tipo: formas como `100u32` e `255u8` não são aceitas. Durante a compilação, o literal representa um inteiro abstrato de precisão suficiente para analisar seu valor sem overflow intermediário causado pelo tipo de armazenamento da implementação do compilador.

O tipo concreto é escolhido pelo contexto ou pela inferência. Não existe wrap ou saturação implícita ao adaptar o valor a um tipo.

### Com contexto

Se o contexto exige um tipo inteiro, o literal é interpretado diretamente nesse tipo e sua faixa é verificada. Por exemplo, um valor `256` em um contexto `u8` é erro de compilação; não é truncado para `0` nem saturado para `255`.

O contexto pode vir de uma anotação de tipo, do parâmetro de uma função chamada ou de outra restrição global de inferência. Um contexto que exija `f32` ou `f64` não transforma um literal inteiro em literal decimal: as regras de conversão entre inteiros e floats serão definidas separadamente.

### Sem contexto

Quando nenhum contexto determina o tipo, o compilador escolhe o menor tipo inteiro disponível que comporta o valor, nesta ordem:

- Para valores não negativos: `i32`, `i64`, `i128` e `u128`.
- Para valores negativos: `i32`, `i64` e `i128`.

Por exemplo, `42` infere `i32`; `5_000_000_000` infere `i64`. Se nenhum tipo disponível comportar o valor, há erro de compilação.

## Negação unária

O sinal `-` não faz parte do token do literal: é o operador de negação unária aplicado ao valor inteiro abstrato. A análise de faixa verifica o resultado final junto ao tipo contextual ou inferido. Portanto, `-128` cabe em `i8`, embora `128` positivo não caiba em `i8`; `-1` não cabe em `u8`.

A implementação deve preservar precisão suficiente para avaliar a negação antes de validar a faixa, inclusive nos menores valores assinados. O operador unário e os literais são nós distintos na representação sintática, mesmo quando o compilador consegue simplificar a expressão durante a avaliação constante.

## Implementação e cobertura

O lexer reconhece os numerais completos e o parser converte inteiros de todas as bases para magnitude decimal arbitrária. O sinal é representado como negação unária na AST, e a análise semântica valida a faixa do resultado final. Nesta etapa, a negação de valores inteiros conhecidos somente em execução é rejeitada até a semântica de overflow aritmético em tempo de execução ser definida; negação de valores float em execução não tem esse problema de faixa inteira.

Os testes devem cobrir limites e dígitos válidos/inválidos de cada base, zeros à esquerda, todas as posições de `_`, inferência por contexto e sem contexto, sufixos rejeitados e limites assinados após negação.
