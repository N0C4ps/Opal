# Tipos inteiros e overflow

**Status:** regras de overflow em tempo de compilação definidas; semântica das conversões em tempo de execução ainda em discussão.

## Tipos inteiros iniciais

A primeira etapa do sistema de tipos da Opal inclui inteiros assinados e sem sinal de 8, 16, 32, 64 e 128 bits:

- Assinados: `i8`, `i16`, `i32`, `i64`, `i128`.
- Sem sinal: `u8`, `u16`, `u32`, `u64`, `u128`.

O domínio de um tipo determina quais valores ele pode representar. Por exemplo, `u8` representa de 0 a 255; `i8` representa de -128 a 127.

Quando um literal inteiro não recebe um tipo de contexto nem participa de uma restrição que determine seu tipo, a inferência usa `i32` se o valor couber. Se não couber, escolhe o menor tipo disponível nesta ordem que comporte o valor: `i64`, `i128` e, para valores positivos que ultrapassem `i128`, `u128`. `main` é contextualizado como `u8` e não usa esse padrão quando sua anotação é omitida.

## Overflow conhecido durante a compilação

Se o compilador consegue determinar em tempo de compilação que um valor não cabe no tipo inteiro exigido, o programa tem um **erro de compilação**. Não há truncamento ou wrap implícito de valores conhecidos.

Essa regra vale para todo o programa e não é especial de `main`. Ela se aplica a inicializadores de variáveis, retornos, argumentos, campos e qualquer outro contexto que exija um tipo inteiro. Também se aplica a expressões constantes que o compilador consiga avaliar.

Exemplos em `u8`:

- `255` é representável.
- `256` é overflow conhecido e deve ser rejeitado na compilação.
- Uma expressão constante que resulta em valor maior que `255` também deve ser rejeitada.

O retorno `256` em `main(): u8` é, portanto, erro de compilação pela mesma regra geral.

## Valor conhecido apenas em execução

Quando o valor só é conhecido durante a execução, a conversão para um tipo menor deve explicitar o que fazer se o valor não couber. Truncar ou fazer wrap acidentalmente não é aceitável.

Operações como `.wrap()` e `.saturate()` foram citadas como exemplos de políticas explícitas para o futuro. Ainda será necessário definir a sintaxe, os tipos de origem e destino, os limites assinados, e o comportamento exato de cada política. Essas operações ainda não estão implementadas.

Uma conversão explícita entre larguras, por exemplo de `i32` para `i8`, não deve ser confundida com wrap automático. A regra geral de conversões e a relação entre conversão explícita, valores constantes fora de faixa e métodos de overflow precisam de especificação própria. Até essa especificação, o compilador não deve inventar uma conversão silenciosa.

## Verificação de limites

Para cada tipo inteiro, os limites válidos devem ser verificados pelo compilador sempre que o valor puder ser conhecido estaticamente. Valores exatamente nos limites são válidos; valores fora deles são erros.

## Regras ainda em aberto

- O comportamento de uma operação aritmética normal cujo overflow só pode ser descoberto em execução (por exemplo, ao somar valores lidos em tempo de execução).
- A semântica de uma conversão explícita quando o compilador já sabe que o valor de origem não cabe no tipo destino.
- A sintaxe e a semântica finais de `wrap()` e `saturate()`.
