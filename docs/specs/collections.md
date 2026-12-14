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

**Status:** especificação do autor registrada; nada implementado.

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

#### Pontos que a especificação ainda não fecha

1. **Desestruturação aninhada:** `val (a, (b, c)) = ...` é permitida? E `_` no meio de um padrão aninhado?
2. **`_` na reatribuição:** `(a, _) = par` descarta um elemento sem gravar? A troca `(a, b) = (b, a)` exige que todos os alvos do lado esquerdo sejam `var`.
3. **Alvos do lado esquerdo:** só variáveis simples, ou também elementos como `(v.0, v.1) = (v.1, v.0)`?
4. **Aridade na desestruturação:** o número de nomes diferente do número de elementos é erro de compilação (hipótese; confirmar).
5. **`mut` em parâmetros e argumentos:** como uma tupla é passada com `mut x` e se o elemento pode ser passado com `mut t.0`.
6. **`const`:** tuplas como constantes de módulo e desestruturação de `const`.
7. **Desestruturação em parâmetros** de função: permitida ou só em `val`/`var`?
8. **Mutação pontual de tupla `val`:** erro de compilação, como para qualquer `val` (hipótese; confirmar).
9. **Unificação de tipos** entre ramos de `if`/`loop` que produzem tuplas: igualdade exata das assinaturas, como nos demais tipos.
10. **Limites:** número máximo de elementos e profundidade de aninhamento.
11. **`debug_print`** de tuplas.
12. **Tipo de tamanho zero** como elemento (`(i32, void)`).

### Arrays de tamanho fixo

*A especificar.*

### Slices (visões contíguas)

*A especificar.*

### Bitsets estáticos

*A especificar.*
