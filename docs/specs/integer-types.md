# Tipos inteiros e overflow

**Status:** regras de overflow em tempo de compilação definidas; semântica das conversões em tempo de execução ainda em discussão.

A sintaxe de bases, separadores e tipagem de literais está especificada em [integer-literals.md](integer-literals.md).

## Tipos inteiros de tamanho fixo

Inteiros têm largura fixa em bits para que o domínio de valores não dependa da arquitetura. Os tipos inteiros definidos para a Opal são:

- Com sinal: `i8`, `i16`, `i32`, `i64` e `i128`.
- Sem sinal: `u8`, `u16`, `u32`, `u64` e `u128`.

`u8` também é o tipo usado para representar um byte bruto; não há um apelido separado para byte. O domínio de cada tipo determina quais valores ele pode representar. Por exemplo, `u8` representa de 0 a 255; `i8` representa de -128 a 127.

## Inteiros dependentes da arquitetura

Opal também define `isize` e `usize` (sem aliases `int` ou `uint`). Sua largura acompanha a largura de ponteiro do **alvo de compilação**: 32 bits em alvos de 32 bits e 64 bits em alvos de 64 bits. A escolha depende do alvo selecionado, não da máquina que executa o compilador.

`isize` é o tipo com sinal e `usize` o tipo sem sinal dessa largura. Seus limites e operações devem acompanhar a largura efetiva no alvo, mantendo a verificação de overflow conhecida em compilação definida para os demais inteiros.

### Regra de uso

Quando os recursos correspondentes forem implementados, índices de arrays, resultados de `sizeof` e diferenças entre endereços usam `usize` ou `isize`, conforme o sentido do valor. Para os demais dados e cálculos, a recomendação é escolher uma largura fixa (`i32`, `u64` etc.), evitando que o tipo mude com a arquitetura.

Arrays, `sizeof` e endereços ainda não fazem parte da sintaxe implementada; esta regra registra os tipos que esses recursos deverão usar.

O frontend e o backend atual reconhecem `isize` e `usize`, resolvendo sua largura pelo alvo de compilação. Indexação de arrays, `sizeof` e diferenças entre endereços continuam aguardando as construções correspondentes.

### Inferência de literais

Um literal inteiro sem contexto usa `i32` como tipo padrão quando o valor cabe. Se não couber em `i32`, o compilador infere o menor tipo disponível que comporte o valor: `i64`, depois `i128` e, para valores não negativos que ultrapassem `i128`, `u128`. Um contexto que exija outro tipo prevalece sobre essa escolha, sujeito à verificação de faixa. Os detalhes estão em [integer-literals.md](integer-literals.md).

Um contexto pode vir de uma anotação de tipo, de um parâmetro chamado ou do retorno esperado pela função. Por exemplo, `fn get(): i64 { return 2147483648 }` contextualiza o literal como `i64`; sem esse contexto, o mesmo literal também infere `i64` porque não cabe em `i32`.

`main` continua sendo contextualizada como `u8`; seu retorno inferido não usa o padrão `i32`.

### Larguras de 128 bits

`i128` e `u128` fazem parte do conjunto de tipos da linguagem. Eles dão um domínio fixo útil para valores largos, criptografia e interoperabilidade. Sua disponibilidade semântica não promete instruções nativas nem custo uniforme: a velocidade depende da arquitetura e das operações usadas. O backend pode precisar decompor operações largas em operações menores. O compilador deve preservar a semântica e não alegar desempenho nativo quando o alvo não o oferece.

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
