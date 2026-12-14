# Estruturas de dados fundamentais e coleções iniciais

**Status:** rascunho aberto. Só o escopo da seção 1 está decidido; nada está implementado e as demais seções ainda são perguntas; este documento existe para registrar as decisões sobre as primeiras coleções antes de qualquer código. As especificações detalhadas de cada coleção serão acrescentadas pelo autor.

## Ponto de partida

Hoje a Opal tem apenas tipos escalares (`i8`..`i128`, `u8`..`u128`, `isize`, `usize`, `f32`, `f64`, `bool`, `char`, `void`), funções, laços e condicionais. Não há agregados: não existe como agrupar valores, indexar nem iterar sobre dados.

Restrições já estabelecidas que a especificação deve respeitar:

- O modelo de memória (propriedade, empréstimo, alocação dinâmica) só chega na v0.18. As coleções iniciais, portanto, não podem depender de heap.
- Os `[]` de índice e o `.` de acesso a campo ou método estão reservados na gramática para este momento.
- `try to` é rejeitado (`T0020`) até existirem tipos de resultado.
- Os critérios de [FILOSOFIA.md](../../FILOSOFIA.md) valem para qualquer escolha: ortogonalidade, explicitude equilibrada, padronização, segurança (sem buffer overflow nem ausência de valor silenciosa), abstração sem custo e previsibilidade.
- Os seis perfis bare metal não têm alocador: toda coleção inicial precisa funcionar sem ele.

## Decisões

### 1. Quais coleções entram agora

**Decisão:** as coleções iniciais são exatamente quatro, todas de valor, sem alocação dinâmica:

- **Tuplas.**
- **Arrays de tamanho fixo.**
- **Slices (visões contíguas).**
- **Bitsets estáticos.**

Cada uma terá sua própria seção de especificação detalhada, escrita pelo autor, abaixo. A ordem de implementação será definida depois que as quatro estiverem especificadas.

**Fora do escopo desta etapa:** listas dinâmicas, `Vec`, mapas de hash e demais coleções que dependem de alocação. Elas pertencem à biblioteca padrão, que virá depois, já com alocação e o modelo de memória. `struct` e `enum` também não fazem parte desta lista.

### 2. Sintaxe

Para cada coleção escolhida, definir:

- Declaração do tipo (onde pode aparecer, como se nomeia, se é anônimo ou nomeado).
- Construção de um valor (literal, e se campos/elementos podem ser omitidos ou ter padrão).
- Acesso a elementos ou campos (`.campo`, `.0`, `[i]`).
- Atribuição a um elemento ou campo, e a forma de `mut` em variáveis, parâmetros e argumentos (`mut x` na chamada, como em [function-reinforcement.md](function-reinforcement.md)).
- Como aparece em assinaturas de função, retornos e `const`.

### 3. Semântica de valor

- Cópia ou movimento ao atribuir e passar como argumento. Sem heap e sem propriedade ainda, a hipótese é tipo de valor com cópia explícita ou implícita; decidir qual.
- Igualdade (`==`) e ordenação entre agregados: derivadas, proibidas ou explícitas.
- Inicialização: um agregado pode ser definido parcialmente? Como a análise de atribuição definida trata campos e elementos.
- Mutabilidade: o agregado inteiro é `val`/`var`, ou cada campo tem mutabilidade própria.

### 4. Segurança e checagens

- Índice fora dos limites: trap em runtime, com `--no-runtime-checks` removendo-o, como os demais checks de inteiros?
- Índice constante fora dos limites: erro de compilação.
- Quando o compilador pode eliminar um check provado (por exemplo, `for i in 0..N` sobre um array de tamanho `N`).
- Tamanho `N`: literal, `const`, ou expressão constante avaliada em compilação; limite máximo.

### 5. Iteração

- `for item in colecao`: forma, se `item` é cópia ou referência, e como `mut` se aplica.
- Interação com rótulos, `continue` e `break give` já existentes em [loops.md](loops.md).

### 6. Tamanho, alinhamento e ABI

- Layout de campos (ordem declarada, ou livre para o compilador reordenar).
- Passagem e retorno por valor nas convenções de cada alvo; limite acima do qual o compilador passa por endereço.
- Tipos de tamanho zero (`void` em campos e elementos): garantia de não ocupar bytes, conforme [unit-type.md](unit-type.md).
- Comportamento em bare metal, sem alocador e com pilha pequena (16 KiB nos perfis atuais): limite de tamanho de um valor na pilha e diagnóstico quando excedido.

### 7. `debug_print` e conversões

- Formatação de agregados em `debug_print` (suportar, ou rejeitar como hoje com `S0034`).
- Conversões entre coleções (por exemplo, array para fatia) e se alguma é implícita.

## Plano de implementação (a preencher depois das decisões)

Seguindo o padrão das etapas anteriores:

1. Lexer, parser e AST.
2. Análise semântica: tipos, mutabilidade, atribuição definida, fluxo.
3. IR própria e verificador.
4. Backend LLVM, incluindo bare metal.
5. Diagnósticos com códigos e golden tests.
6. Exemplos `.op` e provas nos seis perfis bare metal, Linux, Windows e macOS.

**Critério de saída:** a preencher junto com as decisões, no formato das outras especificações.

## Especificação por coleção

Cada coleção abaixo será detalhada pelo autor e deve responder às seções 2 a 7 para o seu caso.

### Tuplas

**Status:** especificação do autor registrada e confirmada; nada implementado.

#### Tipo e construção

- **Tipo:** `(T1, T2, ...)`, lista ordenada de **dois ou mais** tipos separados por vírgula. Exemplos: `(i32, bool)`, `(f64, f64, u8)`.
- **Valor:** `(expr1, expr2, ...)`. As expressões são avaliadas estritamente da esquerda para a direita e seguem as mesmas regras de qualquer expressão da linguagem.
- **Sem tupla de 0 elementos:** `()` não é uma tupla. O tipo unitário da Opal já é `void`; a sintaxe não cria um segundo.
- **Sem tupla de 1 elemento:** `(x)` é sempre agrupamento aritmético ou lógico. Não existe a forma `(x,)`. Toda tupla tem no mínimo 2 elementos.
- **Aninhamento:** livre, por exemplo `(i32, (bool, u8))`.

#### Acesso por índice constante

- Sintaxe: `tupla.0`, `tupla.1`, `tupla.2`. O índice é um literal inteiro que começa em 0.
- Índice fora do tamanho da tupla é erro de compilação: `par.2` em `(i32, bool)`.
- Índices dinâmicos (`par.i` com `i` variável) são proibidos, porque cada posição pode ter um tipo diferente e isso quebraria a tipagem estática.
- **Mutação pontual:** se a tupla foi declarada com `var`, cada elemento pode ser reatribuído individualmente, respeitando o tipo daquela posição. Se `.0` é `bool`, `ponto.0 = 15` é erro de tipo.

#### Desestruturação (unpacking)

Extrai os elementos diretamente para variáveis locais, ou os descarta explicitamente.

- Na definição com `val` ou `var`, inferindo cada tipo: `val (quociente, resto) = dividir(10, 3)`.
- Com tipos explícitos: `val (q, r): (i32, i32) = dividir(10, 3)`.
- Com mutabilidade: `var (x, y) = (0, 0)`. Ambas, `x` e `y`, nascem `var`.
- Com descarte explícito `_`: `val (primeiro, _) = obter_par()`. O segundo valor é ignorado e não gera warning de variável não usada.
- **Reatribuição** de `var` existentes, com troca sem variável temporária: `(a, b) = (b, a)`. O lado direito é avaliado por completo antes de qualquer gravação no lado esquerdo.

#### Operações, layout e desempenho

- **Comparação** `==` e `!=`: permitida entre duas tuplas de exatamente a mesma assinatura de tipos, desde que todos os tipos internos suportem igualdade. A comparação é elemento a elemento, da esquerda para a direita, com curto-circuito.
- **Ordenação** (`<`, `>`, `<=`, `>=`): proibida, por falta de semântica universal.
- **Abstração sem custo:** o compilador pode reordenar os campos da tupla na pilha para eliminar padding e pode passar ou retornar os elementos diretamente em registradores.

#### Exemplo

```opal
fn dividir_com_resto(dividendo: i32, divisor: i32) : (i32, i32) {
    return (dividendo / divisor, dividendo % divisor)
}

fn! main() : u8 {
    val resultado = dividir_com_resto(17, 5)
    val q = resultado.0                         // acesso por índice: 3

    val (_, r) = dividir_com_resto(17, 5)       // desestruturação com descarte: 2

    var (a, b) = (q, r)
    (a, b) = (b, a)                             // troca limpa: a = 2, b = 3

    if a == 2 and b == 3 {
        return 0
    }
    return 1
}
```

#### Desestruturação aninhada e nomes

- O aninhamento é permitido e recursivo. Como os tipos da tupla se alinham de forma ortogonal, os padrões de desestruturação aninham da mesma forma: `val (a, (b, c)) = ...`.
- `_` descarta em qualquer profundidade.
- Repetir o mesmo nome no mesmo padrão é erro de compilação: `val (x, x) = ...`.

#### Reatribuição

- Os alvos do lado esquerdo podem ser qualquer lugar mutável: variáveis `var`, elementos de tupla `var` (`v.0`) e `_`.
- Alvos duplicados são erro de compilação: `(x, x) = (1, 2)` e `(v.0, v.0) = (1, 2)`.
- O lado direito é avaliado por completo antes de qualquer gravação.

#### Tuplas como argumento `mut`

- Tupla inteira: `fn alterar(mut t: (i32, bool))` exige que o argumento seja `var` e seja passado explicitamente como `alterar(mut t)`. Dentro de `alterar`, `t.0` e `t.1` podem ser modificados.
- Elemento individual: `fn dobrar(mut x: i32)`. Se `t` é `var`, passar um único elemento, `dobrar(mut t.0)`, é permitido.
- **Aliasing:** `mut t.0` e `mut t.1` na mesma chamada são permitidos, porque são elementos distintos. `mut t` junto com `t.0` (ou `mut t.0`), ou `mut t.0` duas vezes na mesma chamada, é erro de compilação.

#### `const` e parâmetros

- Tuplas em `const` são permitidas desde que todos os elementos sejam expressões constantes.
- Desestruturação na assinatura de parâmetros é proibida: `fn foo((a, b): (i32, i32))` é erro de compilação. O parâmetro é uma tupla única e é desestruturado no corpo, com `val (a, b) = t`.

#### Elementos de tamanho zero

- `void` é elemento válido de tupla: `(i32, void)`.
- No layout físico, `void` acrescenta 0 bytes: `sizeof((i32, void)) == sizeof(i32)`. O operador `sizeof` ainda não existe; a garantia fica registrada para quando existir.
- Construção: o elemento é uma expressão que resulta em `void`, por exemplo uma chamada a função `void`. Acesso: `t.1` devolve o valor unitário de tipo `void`. O valor é eliminado na IR do compilador.

#### Decisões complementares derivadas da linguagem

Estas decisões foram derivadas dos critérios de [FILOSOFIA.md](../../FILOSOFIA.md) e das regras já em vigor, e o autor as confirmou. Valem até serem alteradas.

- **Aridade:** número de nomes diferente do número de elementos na desestruturação é erro de compilação. Não há desestruturação parcial; o descarte é sempre explícito com `_` (explicitude, consistência).
- **`val` e mutação:** reatribuir uma tupla `val`, ou um de seus elementos, é erro de compilação, como para qualquer `val`. `mut t.0` exige `t` `var`.
- **Inicialização definida:** uma tupla declarada sem inicializador (`val t: (i32, bool)`) só é inicializada por atribuição da tupla inteira. `t.0 = 1` sobre uma tupla não inicializada é erro, pois a análise de atribuição definida trata a tupla como uma unidade.
- **Inferência:** os elementos seguem a regra geral de literais abstratos. `val (x, y): (u8, u8) = (0, 0)` dá `u8` a cada literal; sem anotação, cada literal assume `i32` ou `f64`, como hoje.
- **Sem conversão implícita:** não existe conversão entre tuplas de assinaturas diferentes, nem de largura de elemento. A conversão é explícita, elemento a elemento, com `to`, `wrap to` ou `saturate to`.
- **Unificação de ramos:** os ramos de `if` e os `break give` de um `loop` que produzem tuplas precisam da mesma assinatura exata, como para os demais tipos.
- **Igualdade com floats:** `==` e `!=` em tuplas com `f32`/`f64` seguem a semântica IEEE elemento a elemento, então uma tupla com `NaN` nunca é igual a si mesma. O aviso de igualdade exata de floats (`F0002`) vale para cada elemento comparado.
- **Avisos:** nomes introduzidos em um padrão obedecem aos avisos de variável não usada e de `var` nunca alterada, por nome. Nomes começados por `_` os suprimem, e `_` sozinho nunca declara variável.
- **Pureza e avaliação em compilação:** tuplas são valores. Uma função `fn` pode recebê-las e devolvê-las, e o avaliador de `const` as suporta com o mesmo orçamento de passos. Efeitos continuam determinados só pelas chamadas.
- **Acesso aninhado:** `t.0.1` é válido e acessa o elemento 1 da tupla que está na posição 0. O lexer lê o que vem depois de `.` como índice inteiro, nunca como literal de ponto flutuante: `t.0.1` é tokenizado de forma determinística como `IDENT("t")`, `DOT`, `INT("0")`, `DOT`, `INT("1")`.
- **Limites:** a linguagem não impõe limite de elementos nem de profundidade. Limites de implementação, como o tamanho máximo de um valor na pilha, serão definidos em layout e ABI, e excedê-los gera diagnóstico.
- **`debug_print`:** tuplas não são suportadas por enquanto (`S0034`, como outros tipos não suportados). O programador desestrutura e imprime os elementos. O formato de agregados será definido junto com a formatação de `debug_print`.

### Arrays de tamanho fixo

*A especificar.*

### Slices (visões contíguas)

*A especificar.*

### Bitsets estáticos

*A especificar.*
