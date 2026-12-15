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

**Decisão:** as coleções nativas iniciais são exatamente três, todas de valor, sem alocação dinâmica:

- **Tuplas.**
- **Arrays de tamanho fixo.**
- **Slices (visões contíguas).**

As três estão especificadas abaixo. A ordem de implementação será definida pelo autor.

**Fora do escopo desta etapa:**

- Listas dinâmicas, `Vec`, mapas de hash e demais coleções que dependem de alocação pertencem à biblioteca padrão, que virá depois, já com alocação e o modelo de memória.
- **Bitsets** não são tipo primitivo nem coleção nativa: serão uma estrutura da biblioteca padrão, definida assim que `struct` estiver fechado.
- `struct` e `enum` também não fazem parte desta lista; `struct` é o próximo passo, e bitsets dependem dele.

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

Cada coleção abaixo foi detalhada pelo autor.

### Tuplas

**Status:** implementada (v0.07) e testada em hospedeiro e nos 6 perfis bare-metal. Exemplo: `examples/tuples.op`.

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

**Status:** implementada (v0.07) e testada em hospedeiro e nos 6 perfis bare-metal. Exemplo: `examples/arrays.op`.

**Notas de implementação:**
- Um valor de array é sempre acessado por endereço no backend, nunca como agregado LLVM. Por isso arrays de 1 milhão de bytes compilam em milissegundos em `-O0` e `-O2`. Passagem somente leitura e `mut` usam o endereço sem cópia; o resultado de uma função que retorna array é escrito no armazenamento do chamador.
- O comprimento `[N]T` aceita um literal, um nome `const` ou aritmética sobre eles (`[N * 2 + 1]u8`). `.len` ainda não pode aparecer dentro do comprimento de um tipo.
- Os runtimes bare-metal fornecem `memmove`, `memcpy` e `memset`, que o gerador emite para cópias e preenchimentos.
- O `for item in array` é um açúcar sintático do parser: um laço por índice que liga `item` a `array[indice]`. O corpo não pode alterar o array (`S0068`). Um array calculado (`for x in f()`) é avaliado uma vez.
- A eliminação da checagem de limites por prova ainda não existe; o LLVM remove a maior parte delas em `-O2`.

#### Tipo e tamanho

- **Sintaxe do tipo:** `[N]T`, lida da esquerda para a direita como "array de N elementos do tipo T": `[4]i32`, `[1024]u8`, `[3][3]f64`. A forma `[T; N]` não existe: a linguagem continua sem `;`, e `[N]T` combina com a sintaxe de slices, `T` depois do prefixo.
- **Tamanho `N`:** obrigatoriamente uma expressão constante, resolvida em tempo de compilação, do tipo `usize`. Literais inteiros não negativos se adaptam a `usize`.
- `[0]T` (tamanho zero) é permitido por ortogonalidade e ocupa 0 bytes semânticos.
- Tamanho negativo, ou variável em runtime (`[n]i32` com `n` sendo `val`/`var`), é erro de compilação. Não há arrays de tamanho variável na pilha.

#### Literais e inicialização

Há duas formas explícitas de construir um array:

1. **Lista de elementos:** `val notas = [10, 8, 9]` infere `[3]i32`. Com tipo explícito: `val bytes: [4]u8 = [0xFF, 0x00, 0x10, 0x20]`. Os elementos são avaliados estritamente da esquerda para a direita, todos têm exatamente o mesmo tipo `T`, e a quantidade tem de bater com `N`.
   - `[]` sem anotação de tipo é erro: `val vazio = []`. Com anotação é válido: `val vazio: [0]i32 = []`.
2. **Repetição uniforme:** `[valor repeat N]`.
   - `val zeros = [0 repeat 1024]` infere `[1024]i32`; `var buffer: [256]u8 = [0 repeat 256]`.
   - A expressão `valor` é avaliada **uma única vez** e copiada para as `N` posições, sem repetir efeitos colaterais de uma chamada `fn!`.

#### Indexação, `.len` e limites

- **Acesso:** `arr[i]`. O índice é obrigatoriamente `usize`, ou um literal inteiro não negativo que se adapta a `usize`. Um índice `i32` sem conversão explícita é erro de compilação, o que impede índices negativos silenciosos.
- **Em compilação:** índice constante com `i >= N` é erro (`arr[5]` em `[5]i32`).
- **Em runtime:** verifica `i < N` antes do acesso e, se falhar, dispara falha controlada (trap), o que elimina buffer overflow (critério 9). Quando o compilador prova `i < N`, como em `for i in 0..arr.len`, elimina a checagem (abstração sem custo).
- **`arr.len`:** devolve `N` como constante `usize` em tempo de compilação, com custo zero em runtime.

#### Mutabilidade, passagem e operações

- **Mutabilidade integral:** se o array é `var`, os elementos podem ser alterados (`arr[0] = 42`) ou passados como `mut` (`dobrar(mut arr[0])`). Se é `val`, nenhuma posição muda.
- **Tipo de valor contíguo:** um `[N]T` não decai para ponteiro como em C. Passado para leitura (`fn somar(dados: [100]i32)`), o compilador passa por referência somente leitura, sem cópia. Passado como `mut` (`fn zerar(mut dados: [100]i32)`), modifica o array original no lugar.
- **Comparação:** `==` e `!=` entre dois arrays do mesmo tipo `T` e do mesmo tamanho `N`, desde que `T` suporte igualdade, elemento a elemento da esquerda para a direita. Ordenação (`<`, `>`) é proibida.
- **`for`:** `for item in arr { ... }` percorre os elementos da esquerda para a direita, com `item` imutável (`val`).

#### Exemplo

```opal
const TAMANHO: usize = 4

fn somar_vetor(v: [TAMANHO]i32) : i32 {
    var total: i32 = 0
    for valor in v {
        total += valor
    }
    return total
}

fn! main() : u8 {
    var vetor: [TAMANHO]i32 = [10 repeat TAMANHO]
    vetor[0] = 5
    vetor[3] = 20

    // vetor.len vale 4 (usize em tempo de compilação)
    if vetor.len == 4 and somar_vetor(vetor) == 45 {
        return 0
    }
    return 1
}
```

#### Decisões complementares derivadas da linguagem

Estas decisões foram derivadas dos critérios de [FILOSOFIA.md](../../FILOSOFIA.md) e das regras já em vigor, e o autor as confirmou, inclusive a de manter a checagem de limites sob `--no-runtime-checks`. Valem até serem alteradas.

- **Só `repeat`:** a repetição existe apenas como `[valor repeat N]`. `repeat` passa a ser palavra reservada. `valor` é uma expressão completa (`[a + b repeat 3]`), e `N` é constante `usize`. `N = 0` ainda avalia `valor` uma vez, por determinismo.
- **Tipos dos elementos:** literais abstratos assumem o tipo exigido pelo contexto (a anotação, ou o primeiro elemento tipado). Sem nenhum dos dois, assumem `i32`/`f64`, como hoje. `[1, 2.0]` e `[x, y]` com tipos diferentes são erros; sem conversão implícita.
- **Elementos de qualquer tipo:** tuplas, arrays aninhados e `void` são elementos válidos. `[N]void` ocupa 0 bytes e `.len` continua `N`. `[3][3]f64` é um array de 3 elementos do tipo `[3]f64`; `m[1][2]` e `m[i][j] = x` funcionam, e `mut m[i]` passa uma linha.
- **Inicialização definida:** um array nunca é lido sem ter sido inteiramente inicializado. `val a: [4]i32` sem inicializador só é inicializado pela atribuição do array inteiro; `a[0] = 1` sobre ele é erro. Não existe memória não inicializada observável; `[0 repeat 256]` é a forma de reservar um buffer.
- **Índices:** além de `usize`, tipos que não são `usize` exigem conversão explícita (`i to usize`, `wrap to`, `saturate to`). `to` só serve quando a conversão é sem perda (`u8 to usize`). `try to usize` só existirá com os tipos de resultado. Um literal negativo como índice é erro.
- **A checagem de limites não é removida por `--no-runtime-checks`:** esse flag continua removendo os traps de overflow inteiro, divisão por zero e shift, mas a verificação de `i < N` permanece, salvo quando provada desnecessária. Motivo: sem ela o acesso vira comportamento indefinido e o critério 9 deixa de valer; a eliminação por prova já cobre o caso de desempenho.
- **Ordem de avaliação:** `arr[i]` avalia `arr` e depois `i`, da esquerda para a direita. Em `arr[i] = v`, os operandos do alvo (array e índice) são avaliados primeiro, depois `v`, e só então ocorrem a checagem e a gravação. Em `arr[i] op= v` o alvo é avaliado uma única vez.
- **Aliasing em chamadas:** valem as regras das tuplas e a passagem por referência somente leitura precisa ser invisível. `f(mut a, a)` e `f(mut a, a[0])` são erros. `mut a[i]` e `mut a[j]` na mesma chamada só são permitidos quando os dois índices são constantes e distintos; com índice dinâmico não é possível provar que são elementos diferentes, então é erro.
- **Iteração direta é somente leitura sobre o array:** dentro de `for item in arr`, atribuir a `arr` ou a seus elementos, ou passar `mut` dele, é erro de compilação. Assim a iteração percorre os valores do início ao fim sem cópia nem surpresa. Para modificar, usa-se `for i in 0..arr.len { arr[i] = ... }`.
- **Cópia:** `val b = a` e `b = a` copiam o array (semântica de valor); o compilador pode elidir a cópia quando não há observação. Retornar um array por valor é permitido.
- **`.len`:** é a única propriedade de arrays. O operando é avaliado pelas regras normais, preservando efeitos de chamadas `fn!`, e o resultado é a constante `N`. Pode aparecer em expressões constantes, como `[a.len]i32` e `const N: usize = a.len`.
- **`const`:** arrays são permitidos em `const` quando todos os elementos são expressões constantes. O avaliador em compilação suporta literais, `repeat`, indexação e `.len`, com o mesmo orçamento de passos; um índice fora dos limites durante a avaliação é erro de compilação.
- **`[0]T`:** qualquer índice é fora dos limites: erro de compilação se constante, trap se em runtime. `for x in <[0]T>` não executa nenhuma iteração.
- **Sem desestruturação de arrays:** padrões como `val [a, b] = arr` não existem nesta etapa; só tuplas se desestruturam. Acesso é por índice.
- **Avisos:** escrever em um elemento conta como alteração para o aviso de `var` nunca alterada. `debug_print` não suporta arrays por enquanto (`S0034`).
- **Tamanho e pilha:** `N * tamanho(T)` que estoure `usize` é erro de compilação. Cada alvo define um limite para o tamanho de um valor na pilha; excedê-lo é erro de compilação com diagnóstico. A soma dos quadros de pilha não é verificável estaticamente e fica para o modelo de memória.
- **Layout:** os elementos são contíguos, em ordem de índice, sem reordenação. Cada elemento segue o layout do seu próprio tipo, e uma tupla dentro do array pode reordenar internamente os seus campos. Retorno de arrays grandes é por endereço, e arrays pequenos podem seguir em registradores.
- **Implementação de `repeat`:** a IR representa a repetição de forma compacta; a geração de código não desenrola `N` elementos.

### Slices (visões contíguas)

**Status:** implementada (v0.07) e testada em hospedeiro e nos 6 perfis bare-metal. Exemplo: `examples/slices.op`. Diagnósticos: `S0070`–`S0076`. `for item in s` rejeita (`S0077`) escritas no corpo por qualquer visão da mesma origem, e fatias de constantes (inclusive arrays aninhados e tuplas de escalares) viram dados estáticos e podem ser retornadas. O verificador de regiões é sensível ao fluxo (atribuições totais substituem a região da variável; ramos e laços juntam estados). Funções cujo corpo usa `mut` ou slices rodam sempre em runtime, mesmo quando chamadas numa condição de `if` com argumentos constantes.

**Status:** especificação do autor registrada e confirmada, já com a correção da sintaxe de `mut`; nada implementado.

#### Conceito e representação

Um slice é uma visão leve, não proprietária e contígua sobre memória que já existe: um array `[N]T` ou outro slice.

- **Representação física:** o par `(ponteiro, len: usize)`, duas palavras de máquina (8 bytes em 32 bits, 16 bytes em 64 bits). Não aloca e não copia elementos (abstração sem custo).
- **Leitura e mutação no tipo:**
  - `[]T`: visão somente leitura. Pode apontar para arrays `val` ou `var`; alterar um elemento (`s[0] = 10`) é erro de compilação.
  - `mut []T`: visão de leitura e escrita. Só pode ser criada a partir de um array `var` ou de outro `mut []T`, e permite alterar os elementos subjacentes (`s[0] = 10`).

#### Criação (fatiamento explícito)

Não há conversão implícita de array para slice. Passar um array onde se espera `[]T` é erro de compilação; o fatiamento é sempre escrito:

- `arr[..]`: o array inteiro (de 0 até `arr.len`).
- `arr[inicio..fim]`: de `inicio` até `fim - 1`.
- `arr[inicio..=fim]`: de `inicio` até `fim`, inclusive.
- `arr[..fim]`: atalho de `arr[0..fim]`.
- `arr[inicio..]`: atalho de `arr[inicio..arr.len]`.

Essas formas produzem `[]T`. Para uma visão mutável, `mut` vem antes da expressão: `mut arr[1..4]` e `mut arr[..]` têm tipo `mut []T`.

```opal
val janela: mut []i32 = mut arr[1..4]
```

`val s = mut arr[..]` significa que `s` sempre aponta para essa mesma janela (`s = outro[..]` é erro), mas os elementos dela podem ser alterados (`s[0] = 99`). Para poder redirecionar a janela, `var s = mut arr[..]`.

#### Limites e indexação

- `inicio`, `fim` e o índice `i` em `s[i]` são estritamente `usize`, ou literais não negativos que se adaptam.
- Invariantes do fatiamento: `inicio <= fim` e `fim <= fonte.len`. São verificadas em compilação quando constantes (erro imediato) e em runtime quando dinâmicas (trap em caso de violação). **A checagem de runtime é mantida com `--no-runtime-checks`** (critério 9).
- `arr[..]` nunca falha em runtime, e não há checagem a emitir.
- Slices vazios (`len == 0`, como `arr[2..2]`) são válidos e seguros.
- `s.len` devolve `usize` em tempo constante (o segundo campo do par).
- `s[i]` segue exatamente as regras dos arrays: `i < s.len`, sem buffer overflow.

#### Parâmetros e tipos de `mut`

| Declaração | Significado |
| --- | --- |
| `fn ler(dados: []i32)` | `dados` é imutável e aponta para elementos somente leitura |
| `fn zerar(dados: mut []i32)` | `dados` não pode ser redirecionado, mas os elementos apontados são mutáveis (`dados[0] = 0`) |
| `fn avancar(mut dados: []i32)` | `dados` pode ser reatribuído (`dados = dados[1..]`), apontando para elementos somente leitura |

Na chamada, quem já tem um `val s: mut []i32 = mut numeros[..2]` passa `zerar(s)` sem repetir `mut`, porque `s` já carrega `mut []i32` no tipo. O `mut` na chamada só marca a passagem de um lugar para um parâmetro `mut` (`avancar(mut s)`) ou cria uma visão mutável a partir de um array (`zerar(mut numeros[..2])`).

#### Iteração, aliasing e comparação

- `for item in s { ... }` percorre da esquerda para a direita, com `item` imutável (`val`). Como nos arrays, mutar o slice iterado dentro do corpo é proibido; para alterar usa-se `for i in 0..s.len { s[i] += 1 }`.
- Enquanto um `mut []T` é passado para uma função (`processar(mut arr[..])`), não se pode passar na mesma chamada outro slice mutável que sobreponha o mesmo array.
- `==` e `!=` entre slices do mesmo `T`: compara primeiro `s1.len == s2.len` em tempo constante, depois elemento a elemento da esquerda para a direita, se `T` suporta igualdade.
- **Tempo de vida:** como um slice é uma visão, o compilador garante estaticamente que ele não sobrevive ao array que referencia. Uma função não pode criar um array local e devolver um slice dele: erro de compilação imediato, sem GC e sem verificador de empréstimos complexo.

#### Exemplo

```opal
fn somar_janela(dados: []i32) : i32 {
    var total: i32 = 0
    for valor in dados {
        total += valor
    }
    return total
}

fn zerar_janela(dados: mut []i32) {
    for i in 0..dados.len {
        dados[i] = 0
    }
}

fn! main() : u8 {
    var numeros: [5]i32 = [10, 20, 30, 40, 50]

    // Fatiamento explícito de leitura: [20, 30, 40]
    val meio = numeros[1..4]
    val soma = somar_janela(meio)

    // Fatiamento explícito mutável: altera os 2 primeiros elementos de 'numeros'
    zerar_janela(mut numeros[..2])

    if soma == 90 and numeros[0] == 0 and numeros[1] == 0 {
        return 0
    }
    return 1
}
```

#### Decisões complementares derivadas da linguagem

Estas decisões foram derivadas dos critérios de [FILOSOFIA.md](../../FILOSOFIA.md) e das regras já em vigor. O autor as confirmou, inclusive as duas primeiras, que corrigem pontos do texto acima. Valem até serem alteradas.

- **`mut x: T` em parâmetro continua sendo passagem por referência do original.** Em [function-reinforcement.md](function-reinforcement.md), `mut x: Tipo` altera o argumento do chamador, e a chamada escreve `mut variavel`. Para `avancar(mut dados: []i32)`, `dados = dados[1..]` portanto redireciona o slice `var` do chamador, que precisa ser passado como `avancar(mut janela)`. Não existe uma "variável local" separada; o texto "dados é var local" vale só dentro do corpo da função.
- **Sem `is_empty()`.** O texto original usava `s.is_empty()`, mas a Opal ainda não tem chamada de método (só `.len` e `.0`), e introduzi-la seria uma decisão maior. Fica `s.len == 0`.
- **`mut []T` converte para `[]T` implicitamente.** É só uma redução de permissão, sem perda nem ação perigosa. O inverso, de `[]T` para `mut []T`, nunca existe. Fatiar um slice produz `[]T`, e `mut s[a..b]` produz `mut []T` (só se `s` for `mut []T`, ou um array `var`, ou um parâmetro `mut` de array).
- **Slice inclusivo:** `a..=b` exige `a <= b` e `b < fonte.len`. Logo, um slice inclusivo nunca é vazio, e `fim + 1` nunca estoura `usize`.
- **`mut` com expressão de fatiamento:** `mut` seguido de uma expressão de fatiamento cria uma visão mutável (valor `mut []T`); seguido de um lugar (variável ou elemento), marca a passagem a um parâmetro `mut`. Como um fatiamento não é um lugar, `mut arr[1..3]` passado a um parâmetro `mut dados: []i32` é erro.
- **Regras de tempo de vida, sem anotações:** o compilador atribui a cada valor de slice uma região de origem.
  - Fatiar um array local dá a região do escopo desse array: o slice não pode ser devolvido, atribuído a uma variável declarada em escopo mais externo, nem escapar dentro de uma tupla, de um array ou do retorno de uma função.
  - Fatiar um `const` dá região estática, que pode ser devolvida e guardada em qualquer lugar.
  - Fatiar um parâmetro slice dá a região do chamador: `fn cauda(s: []i32): []i32 { return s[1..] }` é válido. Um parâmetro array é local da função e não pode ser fatiado para fora.
  - O resultado de uma chamada que devolve slice tem a região mais curta entre os argumentos slice da chamada.
  - Um agregado (tupla ou array de slices) tem a região mais restritiva dos slices que contém.
- **Aliasing numa chamada:** valem as regras de arrays. Um argumento `mut` (array, elemento ou slice mutável) não pode compartilhar origem com outro argumento da mesma chamada, seja de leitura ou `mut`: `f(mut a[..], a[..])` e `f(mut a[..], mut a[1..])` são erros. A exceção são fatias constantes e disjuntas: `f(mut a[..2], mut a[2..])`. Dentro da função, portanto, dois parâmetros slice distintos nunca se sobrepõem.
- **Iteração protegida:** dentro de `for item in s`, o corpo não pode escrever em nada que `s` possa enxergar, inclusive o array de origem e outros slices da mesma origem.
- **`const`:** `const T: []i32 = TABELA[..]` é permitido quando `TABELA` é constante. Slices mutáveis de constantes são erros.
- **Elementos:** qualquer tipo, inclusive tuplas, arrays e outros slices. `[]void` é válido, ocupa o par `(ponteiro, len)` e não acessa armazenamento.
- **Ordem de avaliação:** em `arr[a..b]`, avaliam-se `arr`, `a` e `b` da esquerda para a direita, e só depois as checagens.
- **Declaração tardia:** `var s: []i32` sem inicializador só é inicializado pela atribuição do slice inteiro, como tuplas e arrays.
- **Nulos:** não existe slice nulo. Um slice vazio tem ponteiro válido e alinhado.
- **Conversão entre array e slice:** a cópia de slice para array (`[N]T`) exige verificar o tamanho, e fica para quando existirem tipos de resultado (`try to`).
- **`debug_print`:** não suporta slices por enquanto (`S0034`).
