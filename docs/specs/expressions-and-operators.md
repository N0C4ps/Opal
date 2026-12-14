# Expressões e operadores

**Status:** sintaxe, tipagem, avaliação de constantes, IR, emissão LLVM e checks de runtime implementados para o recorte descrito. `examples/operators.op` foi executado nos seis perfis bare metal; os jobs da matriz Linux/Windows e macOS também passaram com a suíte de regressão.

Esta especificação registra as decisões da etapa de expressões e operadores. A cobertura de implementação e suas lacunas estão listadas ao final.

## Tabela global de precedência e associatividade

Os níveis estão listados da maior para a menor precedência. Alguns operadores abaixo são reservados para etapas futuras.

| Nível | Categoria | Operadores | Associatividade | Regra especial de clareza |
| --- | --- | --- | --- | --- |
| 1 | Pós-fixos e acesso | `()` chamada, `[]` índice, `.` campo/método | esquerda para direita | Avaliação estrita da esquerda para a direita. `[]` e `.` ainda não estão implementados. |
| 2 | Unários | `-`, `~`, `not` | direita para esquerda | Aplicam-se imediatamente ao operando à direita. `+` unário não existe. |
| 3 | Conversão | `to`, `wrap to`, `saturate to`, `bits to`, `try to` | esquerda para direita | A conversão tem precedência menor que unários e maior que multiplicativos. |
| 4 | Multiplicativos | `*`, `/`, `%` | esquerda para direita | `%` é proibido para `f32` e `f64`. |
| 5 | Aditivos | `+`, `-` binários | esquerda para direita | Os operandos precisam ter o mesmo tipo. Misturar aritmética e bit a bit exige parênteses. |
| 6 | Deslocamento | `<<`, `>>` | esquerda para direita | A quantidade deve ser unsigned (`u*`, `usize`) ou literal inteiro não negativo; não precisa ter a largura do valor deslocado. Misturar aritmética e bit a bit exige parênteses. |
| 7 | Bit a bit | `&`, `^`, `|` | esquerda para direita | Misturar operadores diferentes entre `&`, `^` e `|` exige parênteses. Misturar aritmética e bit a bit também exige parênteses. |
| 8 | Relacionais | `==`, `!=`, `<`, `<=`, `>`, `>=` | não associativos | Encadeamento como `a < b < c` é erro de compilação. |
| 9 | AND lógico | `and` | esquerda para direita | Exige `bool`; curto-circuito garantido. |
| 10 | OR lógico | `or` | esquerda para direita | Exige `bool`; curto-circuito garantido; misturar com `and` exige parênteses. |

Parênteses explícitos são permitidos para agrupar expressões. Como `not` está no nível unário, `not a < b` aplica `not` imediatamente a `a` e não nega a comparação; para isso, escreva `not (a < b)`.

Os operadores de conversão ficam abaixo dos unários e acima dos multiplicativos. Assim, uma expressão como `x * y to i64` aplica a conversão a `y` antes da multiplicação; para converter o produto inteiro, escreva `(x * y) to i64`. Do mesmo modo, unários são aplicados antes da conversão: `-x to i64` converte o resultado de `-x`.

## Operadores relacionais

O conjunto fechado de operadores de comparação é `==`, `!=`, `<`, `<=`, `>` e `>=`.

Toda comparação retorna obrigatoriamente `bool`. Os dois operandos devem ter exatamente o mesmo tipo; não há conversões implícitas. Por exemplo, `i32 == i64` e `u8 < i32` são erros de compilação. Literais abstratos podem se adaptar ao tipo do outro operando quando seu valor couber nele.

Comparações não podem ser encadeadas como em Python. `a < b < c` é erro de tipo: a primeira comparação produz `bool`, que não pode ser comparado com `c` como uma segunda comparação. A forma pretendida é explícita, por exemplo `a < b and b < c`; `and` será especificado junto aos operadores lógicos.

`==` e `!=` são permitidos para `f32` e `f64`, apesar das particularidades de igualdade de ponto flutuante. As regras específicas de NaN, zeros com sinal e warnings de precisão estão nas seções abaixo.

### Matriz fechada de tipos comparáveis

| Tipo | `==`, `!=` | `<`, `<=`, `>`, `>=` |
| --- | --- | --- |
| Inteiros (`i*`, `u*`, `isize`, `usize`) | sim | sim |
| `f32`, `f64` | sim, com semântica IEEE 754 | sim, com semântica IEEE 754 |
| `bool` | sim | não |
| `char` | sim | sim, pela ordem numérica do Unicode Scalar Value |
| `void` | não | não |

### Comparações de ponto flutuante

As comparações de `f32` e `f64` seguem as comparações ordenadas/não ordenadas do IEEE 754, sem alterar o resultado em runtime:

- `==`, `<`, `<=`, `>`, `>=` resultam em `false` se qualquer operando for NaN.
- `!=` resulta em `true` se qualquer operando for NaN.
- `+0.0 == -0.0` resulta em `true`.

### Warning de igualdade float

O warning de precisão é restrito a comparações float com `==` ou `!=` e só aparece quando houver um dos riscos definidos:

1. Pelo menos um operando é um literal decimal não zero, ou uma expressão constante decimal não zero, cujo valor não tem representação exata em base 2. Exemplo: `x == 0.1`.
2. Pelo menos um operando é resultado direto de aritmética float. Exemplo: `(a + b) == c`.

No máximo um warning é emitido por comparação, mesmo quando os dois operandos satisfazem um ou ambos os critérios. Comparações com `<`, `<=`, `>` ou `>=` não geram esse warning. Literais decimais exatamente representáveis em base 2, como `0.5`, comparações sem esses riscos e comparações de tipos não float também não geram o warning. O warning não proíbe a comparação; ele só aponta o risco de precisão.

## Operadores lógicos

Opal usa as palavras `and`, `or` e `not` para as operações lógicas, em vez de `&&`, `||` e `!`. Essa escolha mantém a diferença visual em relação a futuros operadores bit a bit e evita conflitar com `!`, que marca permissão geral para efeitos em `fn!`.

Os três operadores aceitam exclusivamente operandos `bool` e sempre retornam `bool`. Não há conversão implícita de inteiros ou outros tipos para booleanos: `contador and ativo` é erro se `contador` tiver tipo inteiro.

`and` e `or` avaliam da esquerda para a direita e usam curto-circuito garantido:

- Em `A and B`, se `A` for `false`, `B` não é avaliado.
- Em `A or B`, se `A` for `true`, `B` não é avaliado.

Isso define também se chamadas com efeitos no operando direito serão executadas. A ordem e a omissão da avaliação não dependem de otimizações.

### Mistura de `and` e `or`

Misturar `and` e `or` na mesma expressão sem parênteses é erro de compilação, mesmo que a precedência determine o agrupamento. A intenção deve ser escrita explicitamente como `a or (b and c)` ou `(a or b) and c`.

## Operadores bit a bit

Opal usa o conjunto fechado de seis operadores bit a bit: `~` (complemento unário), `&` (AND), `|` (OR), `^` (XOR), `<<` (deslocamento à esquerda) e `>>` (deslocamento à direita). `and`, `or` e `not` continuam exclusivos da lógica booleana; os símbolos bit a bit não operam sobre `bool`.

### Tipos e largura

Os operadores bit a bit aceitam todos os tipos inteiros de Opal: `i8`–`i128`, `u8`–`u128`, `isize` e `usize`. Não aceitam `f32`, `f64`, `bool` ou `char`. Para inspecionar bits de um float, será necessária uma conversão explícita de bits, especificada posteriormente.

Para `&`, `|` e `^`, os dois operandos precisam ter exatamente o mesmo tipo. `~` recebe um operando inteiro e retorna o mesmo tipo, complementando cada bit. Em inteiros com sinal, essas operações tratam o valor como sua representação de complemento de dois.

### Deslocamentos

O tipo do valor deslocado determina a largura e a regra de preenchimento. Em `u*` e `usize`, `>>` é lógico e preenche com zeros. Em `i*` e `isize`, `>>` é aritmético e preserva o bit de sinal. Para obter deslocamento lógico de um padrão de bits com sinal, o programa converte explicitamente o valor para o tipo unsigned correspondente e aplica `>>`.

`<<` opera estritamente na largura fixa do tipo (`8`, `16`, `32`, `64` ou `128` bits), com e sem sinal. Os bits que passam do bit mais significativo são descartados; os bits que entram pela direita são preenchidos com zero. Esse comportamento é definido como manipulação do padrão de bits e não é overflow aritmético.

O operando da direita é a quantidade de bits. Ele pode ser qualquer tipo inteiro sem sinal ou um literal inteiro não negativo; não precisa ter a mesma largura do operando esquerdo. Tipos inteiros com sinal para essa quantidade são rejeitados, evitando deslocamentos negativos.

Se uma quantidade de deslocamento constante for maior ou igual à largura do tipo deslocado, há erro de compilação. Para uma quantidade conhecida apenas em runtime, builds de depuração/verificação devem falhar de forma controlada se ela for maior ou igual à largura.

Com `--no-runtime-checks`, shifts fora da largura têm resultados definidos pela linguagem, independentes das instruções ou da arquitetura:

- `<<` e `>>` lógico resultam em zero.
- `>>` aritmético em um inteiro com sinal resulta em zero se o valor for não negativo e em `-1` (todos os bits em `1`) se for negativo, preservando a extensão do sinal.

Esses resultados se aplicam a quantidades conhecidas apenas em runtime. Um literal ou valor constante maior ou igual à largura continua sendo erro de compilação.

### Precedência e agrupamento

Operadores bit a bit têm precedência maior que operadores relacionais. Portanto, `flags & MASK == 0` agrupa como `(flags & MASK) == 0`.

Misturar `&`, `|` e `^` na mesma expressão sem parênteses é erro de compilação. Por exemplo, `a | b & c` exige agrupamento explícito: `a | (b & c)` ou `(a | b) & c`.

Também é erro misturar aritmética e operadores bit a bit sem parênteses. A precedência aritmética continua valendo dentro de uma subexpressão puramente aritmética, mas não decide silenciosamente como essa subexpressão se combina com operações de bits. Por exemplo, `(1 << 4) + 1` e `1 << (4 + 1)` são válidos; `1 << 4 + 1` e `x & 0xFF + 1` são erros de compilação.

A tabela global define a precedência dos deslocamentos acima de `&`, `^` e `|`. Esses três operadores compartilham um nível; misturar operadores diferentes ainda exige parênteses.

Não é necessário haver `if` para testar comparações: funções que retornam `bool` poderão servir como provas. Por exemplo, depois de implementadas as expressões:

```opal
fn is_positive(value: i32): bool {
    return value > 0
}
```

### Categorias de tipos comparáveis

A matriz acima fecha quais tipos aceitam cada operador. Em particular, `char` usa ordenação pelo valor numérico do escalar Unicode, não por regras linguísticas de ordenação; `void` não aceita comparações.

## Operadores aritméticos

### Unários

- `-` nega um valor de tipo com sinal (`i8`–`i128`, `isize`) ou de ponto flutuante (`f32`, `f64`).
- `+` unário não faz parte da linguagem.
- `++` e `--`, em forma prefixa ou pós-fixa, não fazem parte da linguagem. Incrementos futuros serão expressos com atribuição composta, como `i += 1`.

O sinal de um literal inteiro continua fazendo parte da expressão unária: a faixa deve ser verificada sobre o valor final e contra o tipo contextual. Assim, `-1` em contexto `u8` é erro de compilação.

### Binários

Os operadores aritméticos binários iniciais são:

| Operador | Operação |
| --- | --- |
| `+` | adição |
| `-` | subtração |
| `*` | multiplicação |
| `/` | divisão |
| `%` | resto da divisão inteira |

`+`, `-`, `*` e `/` operam sobre valores inteiros ou flutuantes compatíveis. `%` é exclusivo de inteiros; seu uso com `f32` ou `f64` é erro de compilação. Um futuro resto flutuante poderá ser fornecido por uma função da biblioteca matemática.

## Tipagem dos operandos

Não há conversão implícita entre valores tipados. Os operandos de uma operação binária precisam ter exatamente o mesmo tipo: por exemplo, `i32 + i32` e `f64 * f64` são compatíveis; `i32 + i64` e `i32 + f32` são erros de compilação.

Literais numéricos sem tipo explícito são abstratos durante a análise e se adaptam ao contexto já tipado. Portanto, uma expressão como `x + 5` pode usar o tipo de `x` para tipar o literal `5`, desde que o valor caiba nesse tipo. A regra também vale para literais flutuantes nos contextos `f32` e `f64` definidos em [floating-point.md](floating-point.md).

O tipo final da expressão é o tipo comum já exigido pelos operandos; operadores não promovem implicitamente `i32` para `i64`, nem `f32` para `f64`. Conversões explícitas serão especificadas em etapa posterior.

## Divisão inteira e resto

Para operandos inteiros, `/` trunca o quociente em direção a zero. Exemplos:

- `7 / 2` resulta em `3`.
- `-7 / 2` resulta em `-3`.

`%` produz o resto correspondente à divisão truncada, satisfazendo `a == (a / b) * b + (a % b)` quando o divisor é diferente de zero. O sinal do resto segue o sinal do dividendo, conforme essa relação.

O operador `%` não é definido para valores flutuantes.

## Overflow e divisão por zero

Se o compilador conseguir avaliar uma expressão inteira constante e determinar que o resultado não cabe no tipo, a compilação deve falhar. Por exemplo, `200 + 100` em contexto `u8` é erro; não há wrap ou saturação implícitos. A regra geral de overflow conhecido está em [integer-types.md](integer-types.md).

Divisão inteira ou resto por zero detectáveis durante a compilação também são erros. A verificação inclui divisores zero explícitos, como em `x / 0`, e valores inteiros cujo resultado zero possa ser provado estaticamente.

Por padrão, o backend gera checks de runtime: overflow inteiro, divisão ou resto inteiro por zero e shift cuja quantidade seja maior ou igual à largura do operando produzem uma falha controlada. A flag `--no-runtime-checks` remove esses checks para builds que priorizam velocidade. Os níveis `-O0`–`-O3` controlam apenas otimização LLVM e são independentes dessa escolha.

O menor inteiro com sinal dividido ou reduzido por `-1` é overflow e dá erro de compilação quando os operandos são constantes; em runtime, gera falha controlada com checks e fica fora das precondições do modo sem checks.

Para floats, a divisão por qualquer divisor que o compilador consiga avaliar como zero é erro de compilação. Isso inclui literais (`x / 0.0`), expressões constantes (`x / (1.0 - 1.0)`) e constantes nomeadas cujo valor seja zero. A checagem considera o valor após avaliação em compilação, incluindo zero com sinal.

Se o divisor só resultar em zero durante a execução, a divisão flutuante segue IEEE 754 em todos os modos de build: divisão por `+0.0` ou `-0.0` produz o resultado IEEE correspondente (`Inf`, `-Inf` ou `NaN`), sem trap de depuração. Overflow flutuante também segue IEEE 754, podendo produzir infinito.

Operações flutuantes não são contraídas automaticamente em FMA. Assim, `a * b + c` arredonda primeiro a multiplicação e depois a adição, preservando dois resultados IEEE observáveis. O backend não marca essas instruções com permissões de fast-math ou `contract`.

Sem checks, overflow e divisão inteira por zero violam as precondições de execução da operação; a implementação não promete wrap, saturação ou outro resultado observável. Shifts fora da largura são exceção e conservam os resultados determinísticos listados acima.

## Wrap e saturação

Os operadores aritméticos comuns não fazem wrap nem saturação silenciosos. Opções explícitas para aritmética modular ou saturada poderão ser oferecidas por métodos dos tipos numéricos no futuro. Elas não fazem parte desta etapa.

## Pontos ainda a discutir

- A semântica IEEE 754 detalhada de operações flutuantes, incluindo interação com arredondamento e contração em FMA, registrada em [floating-point.md](floating-point.md).

## Estado da implementação

- Lexer, parser e AST reconhecem todos os operadores definidos nesta etapa, preservam agrupamentos e spans, e rejeitam encadeamento relacional, mistura sem parênteses de aritmética/bit a bit, mistura `and`/`or`, mistura entre `&`/`^`/`|`, `+` unário, `++`/`--` e `&&`/`||`/`!`.
- A análise semântica valida compatibilidade e categorias de tipos, dobra expressões inteiras constantes para detectar overflow e shifts fora da largura, detecta divisores constantes zero também em expressões, e emite o warning de igualdade float nos casos previstos.
- A IR própria contém operadores tipados; LLVM recebe aritmética, comparações IEEE, bitwise, shifts definidos entre larguras e curto-circuito de `and`/`or` via blocos e `phi`.
- O modo padrão e `--no-runtime-checks` emitem e removem traps para overflow inteiro, divisão/remainder inteiro por zero e shift runtime fora da largura. `-O0`–`-O3` são independentes dos checks.
- A avaliação de constantes conhece os nomes internos já existentes `f32.NAN`, `f32.INFINITY`, `f64.NAN` e `f64.INFINITY`. Constantes nomeadas definidas pelo usuário dependem da futura sintaxe de declaração de constantes.

Os testes atuais cobrem parser, diagnósticos semânticos, geração LLVM, curto-circuito estrutural, checks de overflow e divisão por zero em execução, desativação dos checks e execução nativa de uma prova aritmética. A matriz Linux/Windows, macOS Intel/arm64 e os seis perfis bare metal passou localmente ou no GitHub Actions.
