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

*A especificar.*

### Arrays de tamanho fixo

*A especificar.*

### Slices (visões contíguas)

*A especificar.*

### Bitsets estáticos

*A especificar.*
