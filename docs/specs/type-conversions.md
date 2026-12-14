# Conversões de tipos e overflow

**Status:** `to`, `wrap to`, `saturate to` e `bits to` estão implementados. `try to` tem sintaxe reservada e aguarda o tipo de resultado e o sistema de erros/opcionais.

## Conversão segura com `to`

Usa-se `expressão to Tipo` para converter o resultado de uma expressão tipada. O operando pode ser apenas um valor (`x to i64`) ou uma expressão composta (`(x + 5) to i64`). As operações antes de `to` seguem integralmente as regras normais da Opal: precedência, agrupamento, tipagem e validação não mudam por causa da conversão posterior. Não há conversão implícita entre valores tipados.

```opal
val x: i16 = 400
val y = x to i64

var x = x to i64 // nova definição por shadowing; o x da direita é o antigo
```

O compilador só aceita `to` quando consegue provar que a conversão preserva o valor matemático, sem truncamento nem perda de informação. A prova pode vir da relação entre os tipos ou de uma expressão constante cujo valor exato seja conhecido na compilação.

Exemplos de conversões seguras por tipo:

- `u8 to u16`, `u8 to i16`, `i32 to i64` e `i64 to i128`.
- `f32 to f64` e `i32 to f64`.
- `char to u32`, preservando o Unicode Scalar Value, e `bool to u8` (`false`/`true` mapeados para `0`/`1`).

Uma conversão que só é segura para alguns valores pode ser aceita quando o compilador prova o valor constante:

```opal
val a: i32 = 100
val b = a to u8 // aceito se o compilador provar que a vale 100
```

Se o valor vier de runtime e o tipo de origem permitir valores que não cabem no destino, `to` é erro de compilação. Por exemplo, um `i64` arbitrário não pode ser convertido para `u8` com `to`; o diagnóstico deve orientar a escolha explícita de uma política de fronteira, como `wrap`, `saturate` ou `try`.

`to` nunca significa wrap, saturação ou truncamento. Quando uma conversão não puder ser provada segura, ela é rejeitada; o programador escolhe uma política explícita abaixo. A conversão padrão não deve esconder overflow nem perda de informação.

## Wrap modular

`valor wrap to Tipo` converte entre quaisquer pares de tipos inteiros, mantendo deterministicamente os bits menos significativos que cabem no destino. Os bits excedentes são descartados.

```opal
val b = n wrap to u8
```

É uma operação modular: para destino com largura `N`, o resultado corresponde ao valor reduzido módulo `2^N`, interpretado de acordo com o tipo destino. A mesma sintaxe serve para larguras com e sem sinal. Não se aplica a floats.

## Saturação

`valor saturate to Tipo` converte por valor numérico e limita o resultado aos extremos representáveis pelo destino:

```opal
val b = n saturate to u8 // limita entre 0 e 255
```

Foi definida para conversões entre inteiros e floats, incluindo exemplos como `f64 to u8` e `i32 to i16`. Valores abaixo do mínimo viram o mínimo do destino; valores acima do máximo viram o máximo. A conversão não faz wrap. Ao converter float para inteiro, a parte fracionária é truncada em direção a zero: `3.9 saturate to i32` resulta em `3`, e `-3.9 saturate to i32` resulta em `-3`.

Quando o resultado de uma conversão saturada para float é finito e não exatamente representável, ele usa arredondamento IEEE 754 para o mais próximo, empate para o par (`roundTiesToEven`), igual à conversão de literais para `f32`/`f64`.

Casos IEEE 754 especiais têm resultados definidos:

- `+Infinity saturate to Tipo` resulta no maior valor representável pelo destino.
- `-Infinity saturate to Tipo` resulta no menor valor representável pelo destino.
- `NaN saturate to Tipo` resulta em zero.

Essas regras fazem parte da semântica da Opal e devem ser iguais em todos os alvos. A implementação pode usar instruções de saturação do hardware quando disponíveis, mas deve preservar exatamente esses resultados.

## Reinterpretação de bits

`valor bits to Tipo` copia os bits sem conversão matemática. Origem e destino precisam ter exatamente a mesma largura:

```opal
val raw = f bits to u32 // f: f32
```

`bits to` só aceita tipos numéricos: inteiros com e sem sinal, `isize`, `usize`, `f32` e `f64`. Origem e destino precisam ter exatamente a mesma largura em bits. Exemplos incluem `f32` ↔ `u32`, `f64` ↔ `u64` e `i128` ↔ `u128`. A operação é reinterpretação da representação binária; ela não converte o valor numérico.

## Conversão checada em runtime

`valor try to Tipo` tenta uma conversão que pode falhar, sem truncar nem saturar:

```opal
val resultado = n try to u8
```

É indicada quando o valor vem de runtime e pode não ser representável no destino, por exemplo `i64` para `u8`, `f64` para `i32` ou `u32` para `char` quando o valor não for um Unicode Scalar Value válido. Casos como NaN, infinito, overflow e valores inválidos resultam em falha explícita, nunca em panic ou exceção oculta.

**Recomendação de arquitetura aprovada:** `try to` deve produzir o tipo de resultado falível da Opal, carregando o valor convertido no sucesso e a falha no erro. O chamador deverá tratar esse resultado ou propagá-lo. Como Opal ainda não definiu seus tipos opcionais/de resultado e o sistema de erros, não vamos implementar `try to` com um substituto temporário como `bool`, valor sentinela ou trap. Seu tipo de retorno e a propagação serão definidos junto com esses recursos. Se a falha da conversão já puder ser comprovada em compilação, o programa tem erro de compilação.

## Pontos ainda por especificar

- Como o compilador prova e propaga valores constantes através de chamadas puras com conversões.
- Tipo concreto retornado por `try to`, representação das falhas e forma de tratar/propagar o erro.
- Regra de `try to` para conversões de float que perdem a parte fracionária, mesmo quando o valor está dentro da faixa.
- `try to` ainda aguarda o tipo concreto de resultado, a representação das falhas e a forma de tratar/propagar o erro.
- Conversões para/de `void` não foram definidas.

## Relação com as regras de overflow

Overflow de valores e expressões constantes continua sendo erro de compilação, inclusive em inicializadores, retornos e argumentos. `to` não cria uma exceção: a conversão só compila quando o valor destino é representável exatamente. O comportamento de overflow aritmético conhecido apenas durante a execução permanece descrito em [integer-types.md](integer-types.md).
