# Modelo de memória: pesquisa de linguagens existentes

Notas de pesquisa para a sessão de modelo de memória da Opal. Este documento registra **fatos** sobre Hylo, Mojo, Cyclone, Austral e Zig, com a fonte e o grau de confiança. Não contém decisões da Opal. A seção final lista só o que cada fato implica para os três pilares, e os pontos em aberto para a especificação.

Os três pilares sob análise:

1. Semântica de valor mutável (MVS): valores independentes, mutação local explícita com `mut`.
2. Regiões e arenas lógicas com inferência estática: vida útil agrupada, visões sem custo.
3. Alocação dinâmica e recursos lineares explícitos, acoplados aos efeitos (`fn` vs `fn!`).

## Convenções deste documento

- **[V]** = lido textualmente na fonte primária. **[R]** = resumo de modelo sobre a fonte (menos confiável). **[S]** = fonte secundária. **[?]** = não consegui verificar.
- Citações têm menos de 125 caracteres. O resto é paráfrase.
- Houve contradições internas nas fontes (Austral, Hylo). Estão marcadas onde aparecem.

## Fontes lidas

| Linguagem | Fonte | Cobertura |
|---|---|---|
| Hylo | docs.hylo-lang.org (tour: funções, subscripts, bindings), spec.md no GitHub | tour [V]; spec ~40 de 107 mil caracteres [V], resto [R] |
| Mojo | mojolang.org manual v1.2.0 (ownership, lifetimes, value-semantics, lifecycle/life, death, explicit-destroy, initialization, pointers, using-pointers) | [V] |
| Cyclone | manual Cornell seção 8; paper ISMM 2004 *Experience with Safe Manual Memory-Management in Cyclone* (Hicks, Morrisett, Grossman, Jim); paper *Safe Manual Memory Management in Cyclone* (Swamy et al.); TR *Formal Type Soundness for Cyclone's Region System* | manual [V]; PDFs convertidos com `pdftotext`, lidos parcialmente [V] |
| Austral | austral-lang.org/spec (~160 de 192 mil caracteres), borretti.me (introdução e checker linear) | [V], com trechos [R] |
| Zig | ziglang.org/documentation/master (referência da linguagem), `lib/std/mem/Allocator.zig`, `heap/debug_allocator.zig`, `array_list.zig` do repositório | [V]. Docs da std online não renderizam, por isso li o código-fonte |

Não li: o paper de regiões de 2002 (PLDI) por inteiro, a especificação formal do Hylo além do trecho inicial, os capítulos de concorrência de qualquer linguagem.

---

## 1. Hylo (semântica de valor mutável pura)

Hylo (ex-Val) é a referência de MVS. Não tem tipo referência na linguagem [V]: "bindings não são referências", e o modelo é que um valor mutável é acessível por exatamente um binding por vez.

### 1.1 Convenções de parâmetro [V]

Sintaxe: a convenção vem antes do tipo, `fun f(_ v: let Vector2, by d: inout Vector2)`.

| Convenção | Significado | Regras impostas pelo compilador |
|---|---|---|
| `let` (padrão) | leitura, imutável | o argumento não pode ser modificado durante a chamada; não pode "escapar" (`return v` é erro, usa-se `v.copy()`) |
| `inout` | modificação in-place | argumento deve ser `var` e marcado `&` no chamador; deve ser **único** na chamada (`f(&v, by: v)` é erro); pode desinicializar (`v.deinit()`) desde que reatribua antes de retornar |
| `sink` | transferência de propriedade | o argumento é consumido; pode escapar; o uso posterior é erro ("consumed in the previous line"); único |
| `set` | inicialização | só aceita argumentos **não inicializados** |

Pontos relevantes:

- Cópias são **explícitas** por padrão (`.copy()`). Existe a diretiva escopada `@implicitcopy`.
- Receptores de método seguem as mesmas convenções (`fun f() inout`), e o chamador escreve `&y.f()`.
- *Method bundles* agrupam variantes `let`/`inout`/`sink`; o compilador sintetiza as faltantes (`inout`→`sink`, `let`→`sink`).
- Closures capturam por `let`, `inout` ou `sink` (lista de captura explícita).
- Limitação declarada: "Hylo does not support type-based overloading".

### 1.2 Subscripts e projeções [V]

Um subscript produz uma **projeção** do valor, não uma referência armazenável:

```
subscript min(_ x: Int, _ y: Int): Int {
  yield if x > y { y } else { x }
}
```

- Exatamente um `yield` em cada caminho de execução. O código depois do `yield` roda quando termina o último uso da projeção.
- Variantes `let`, `inout`, `set`, `sink` em um bundle. `set` recebe `new_value` implícito.
- Escape (spec): um binding "escapa" se for lado direito de inicialização/atribuição de binding mutável ou membro, valor de retorno, ou argumento de parâmetro `sink`. Uma projeção `let`/`inout` **não pode ser retornada**.
- Uma projeção pode ser capturada na inicialização de um objeto; é liberada quando o objeto capturador termina [V].
- Projeção `let` torna o objeto imutável durante sua vida; projeção `inout` o torna inacessível [R].

### 1.3 Ciclo de vida [V]/[R]

- `var x: T` pode ser declarado não inicializado e inicializado depois (atribuição ou argumento `set`). Uso de binding não inicializado é erro de compilação.
- Operações consumidoras devem ser o último uso do binding.
- Destrutor: declaração `deinit` no escopo do tipo; introduz um método `sink`. O objeto termina quando um método `sink` retorna ou quando o armazenamento termina [R].
- Uma posição de memória não pode estar ocupada por um objeto vivo ao fim da vida do armazenamento [V] (spec).

### 1.4 Heap, ponteiros, estado compartilhado

- O tour não documenta tipo `Box`, referência, nem construto de estado compartilhado mutável [V]. Só há `Builtin.aligned_alloc`/`dealloc` e `Builtin.Pointer`, usáveis apenas na biblioteca padrão. `unsafe` aparece na gramática sem semântica no trecho lido.
- Tipos recursivos (`indirect`), existenciais (`any`) e `Movable`/`Deinitializable` **não foram cobertos** pelo que consegui ler [?].
- Aviso do próprio tour: partes "may not be fully implemented yet or subject to change".

### 1.5 O que Hylo ensina

- MVS completa funciona sem referências na linguagem de usuário, mas **pagando** com projeções (subscripts com `yield`) para toda visão.
- Exclusividade é imposta por convenção de parâmetro + unicidade dos argumentos da chamada: é um problema local à chamada.
- Cópia explícita é a escolha padrão; propriedade é transferida por `sink`.
- Para recursos (heap, handles) a linguagem lê como incompleta na documentação pública.

---

## 2. Mojo (convenções de argumento, origens, ASAP, destruição explícita)

Mojo manual v1.2.0 [V]. Os nomes mudaram ao longo do tempo: `borrowed`→padrão/`read`, `inout`→`mut`, `owned`→`var`.

### 2.1 Convenções de argumento [V]

| Convenção | Efeito |
|---|---|
| padrão (`read`) | referência imutável; sem sigilo no chamador |
| `mut` | referência mutável; o valor passado deve ser mutável ("Mojo can't form a mutable reference from an immutable reference"); sem valores padrão |
| `var` | assume propriedade: transferência (`x^`), cópia (exige `Copyable`) ou valor novo |
| `ref` | referência de mutabilidade/origem paramétrica |
| `out` | não inicializado na entrada, deve ser inicializado antes de retornar (inicializadores e resultados nomeados) |
| `deinit` | inicializado na entrada, desinicializado ao retornar |

- **Exclusividade**: "Mojo enforces argument exclusivity for mutable references." `append_twice(s, s)` com `mut s, other` é rejeitado. Não é imposta para tipos triviais passados em registrador (`Int`, `Bool`).
- `var` sem `^` **copia** (`take_text(message)` mantém `message`); com `^` consome (uso posterior = "use of uninitialized value").
- "Mojo doesn't enforce value semantics or reference semantics": cada tipo define como é criado, copiado e movido.

### 2.2 Origens [V]

- Uma origem responde: qual variável é dona do valor, e se pode ser mutado por essa referência. São simbólicas.
- "Most of the time, origins are handled automatically by the compiler." O usuário escreve origens só em `ref`, retornos `ref` e tipos parametrizados (`Pointer`, `Span`).
- Formas de obter uma origem: estática (`ImmStaticOrigin`, literais), derivada (`origin_of(x)`, nunca avalia a expressão), inferida, **não rastreada** (`MutUntrackedOrigin`, vinda de `alloc()`), curinga (`*UnsafeAnyOrigin`).
- União: `origin_of(a, b)` estende a vida de todas as origens; é mutável só se todas forem.
- Retorno `ref` exige especificador de origem (`-> ref[self] String`). Atribuir um retorno `ref` a uma variável **copia**.
- Curinga: "desabilita ASAP destruction" e a checagem de exclusividade; uso desencorajado.

### 2.3 Ciclo de vida do valor [V]

- Construtores: todo campo deve ser inicializado no `__init__`, senão erro. Dois níveis de inicialização: por campo e lógica (atribuir todos os campos sem chamar um `__init__` não conta: "used with all fields manually initialized but without calling an `__init__`").
- Cópia: `Copyable`/`ImplicitlyCopyable`; a documentação recomenda `copy()` explícito.
- Move: `x^`; "ownership transfer" não é o mesmo que a operação de move, que pode ser otimizada fora. Tipos só-move são `Movable` e não `Copyable`; `Pinned` é `not Movable`.
- Destrutor: `__deinit__(deinit self)`. Gerado automaticamente para structs com campos destrutíveis.
- **ASAP**: "Mojo destroys values as soon as they're no longer used." Não espera o fim do bloco. O padrão `_ = x` fixa o ponto de destruição.
- A própria documentação admite que ASAP é problema para guardas RAII (locks) e para ponteiros com origem apagada ("can lead to a use-after-free. Neither produces a compiler error").

### 2.4 Destruição explícita (tipos lineares) [V]

- Opt-in na lista de conformidade: `struct S(not Deinitable else "call 'cleanup()'")`.
- Destruidores nomeados: `def cleanup(deinit self)`, chamados como `value^.cleanup()`.
- "Values that require explicit destruction must be consumed by a named deinitializer or transferred out of scope. Otherwise, the compiler reports an error."
- Destruidores nomeados **podem** ser `raises`; o binding é consumido tanto no retorno quanto na exceção. Campos de destruição explícita devem ser descartados antes de levantar.
- `__deinit__()` não pode ser `raises`.
- Limite declarado: código paramétrico "can't destroy values that require explicit destruction except under specific circumstances" (devolver, ou receber um destruidor como argumento).

### 2.5 Ponteiros [V]

- `Pointer(to=x)`: seguro, carrega a origem do valor. Não anulável (usa-se `Optional`).
- `OwnedPointer`: propriedade única (move sim, copia não). `ArcPointer`: contagem de referências; o contador é thread-safe, o conteúdo não.
- `alloc(Layout[T](count=n))` devolve uma `Allocation`, que é **explicitamente destruída**: deve ser passada a `dealloc(a^)`. "Allocation failure terminates the program". `dealloc` não chama destruidores dos valores armazenados.
- Operações com prefixo `unsafe_`: `unsafe_write`, `unsafe_take_pointee`, `unsafe_deinit_pointee`, `unsafe_leak`...
- O compilador sinaliza vazamento potencial quando um erro pode pular o `dealloc`; o padrão documentado é `try`/`except` que desaloca nos dois caminhos.

### 2.6 Lacunas [V]

- Vazamentos de tipos comuns: "Programmers are still responsible for making sure any type that allocates resources also deallocates" no destrutor.
- Memória de `alloc` com origem não rastreada fica por conta do programador.
- Use-after-free possível via origem apagada ou curinga.

---

## 3. Cyclone (regiões, ponteiros únicos, arenas dinâmicas)

Dialeto seguro de C, 2001-2006. É a fonte mais próxima do pilar 2.

### 3.1 Tipos de região [V]

O manual diz "Cyclone has six kinds of region":

1. **Pilha**: locais e parâmetros, tamanho fixo, liberada na saída do bloco. Sem `salloc`.
2. **Lexical**: `region r { ... }`, cresce, liberada no fim da instrução.
3. **Heap `` `H ``**: única, coletada por GC; `new e` equivale a `rnew(heap_region) e`.
4. **Dinâmica**: criada, aberta e liberada em runtime via chave.
5. **Única `` `U ``**: objetos liberados um a um com `ufree`; acesso só por ponteiros únicos.
6. **Com contagem `` `RC ``**: liberação por contagem oculta (`alias_refptr`, `drop_refptr`).

Nomes de região são variáveis de tipo com crase (`` `r ``). Um ponteiro tem a região no tipo: `int *`r`. Handles: `region_t<`r>`. Alocar: `rnew(h) e`, `rmalloc(h, n)`.

### 3.2 Relação "outlives" e polimorfismo [V]

- Atribuição `e1 = e2` exige que a região de `e2` sobreviva à de `e1`.
- Regras: toda região sobrevive a si mesma; `` `U `` sobrevive a `` `H ``; `` `H `` sobrevive a toda região lexical; regiões de blocos internos são sobrevividas pelas dos externos.
- Funções são polimórficas em região quando um parâmetro/retorno usa `` `r ``. Restrições explícitas: `void f(int *`r1 *`r2 x; {`r2} > `r1)`.
- Capacidade: o conjunto de regiões vivas em cada ponto do programa. Desreferenciar ou alocar verifica a região contra a capacidade. `` `H ``, `` `U ``, `` `RC `` sempre estão nela.
- Kinds: `R` (aliasável), `UR` (única), `TR` (topo). Parâmetros de typedef/struct são `TR` por padrão.

### 3.3 Inferência e anotação [V]

Regras de defaults:

- Corpo de função: o compilador **infere** a região pelo uso. Pode ser "excessivamente ansioso" e rejeitar código válido (exemplo do manual: `int *y = new 42; y = &x;` falha porque `y` foi inferido em `` `H ``; conserta-se anotando).
- Parâmetros sem anotação: "assumed to point into any possible region" (polimórficos).
- **Retornos sem anotação: assumidos na heap.** `int *f(int *x){return x;}` falha; `int *`r f(int *`r x)` funciona.
- Typedefs, structs, globais: heap por padrão.

Medições (paper ISMM 2004, tabela 3) [V]: linhas alteradas para portar C para Cyclone: Boa 5%, BetaFTPD 16%, Epic 10%, Kiss-FFT 16%, MediaNet 4%. Passar de GC para ponteiros únicos + arenas dinâmicas no MediaNet exigiu ~4% do código (de ~9000 linhas), com 74 usos de swap e 67 de alias, **67% dos alias inferidos automaticamente**. Do paper anterior (resumo [S]): ~8% das linhas mudaram ao portar C, e ~6% das mudanças eram anotações de região.

### 3.4 Ponteiros únicos [V]

- Um valor de tipo ponteiro único é "the only (usable) reference to an object". Pode ser lido, mas copiá-lo o **consome**: passar a função, guardar em estrutura, atribuir.
- Consumo e "desconsumo" por fluxo: `p.x = x; // consome x`, depois `x = new 2; // desconsome`.
- Argumentos de função são consumidos por padrão; o atributo `noconsume(n)` anula.
- Restrições: sem aritmética de ponteiros, sem endereço de ponteiro único, sem guardá-los em `datatype` (o próprio manual chama isso de limitação da análise de fluxo).
- **Caminhos únicos** (`x`, `u.m`, `u->m`, `*u`): só se lê através de caminho único. Isso proíbe acesso por aliases ocultos.
- **Troca** `a :=: b`: troca atômica de conteúdo; o idioma para tirar um ponteiro único de dentro de uma estrutura compartilhada sem copiar.
- Padrões de `match` não consomem a estrutura, só os campos.

### 3.5 Empréstimo: `alias` [V]

- `let alias <`r> char *@fat`r x = src;` dá um nome de região **fresco** a um ponteiro único durante um escopo. `src` fica consumido dentro e é "desconsumido" no fim.
- "Deep aliasing" só é permitido quando os ponteiros aliasados são imutáveis.
- O compilador insere blocos `alias` quando o argumento único vai para parâmetro polimórfico em região. A inferência é descrita como "fairly primitive".
- Idiomas relacionados: `open` de chave de região dinâmica (a chave fica consumida durante o escopo), igual ao padrão de empréstimo por escopo.

### 3.6 Arenas dinâmicas [V]

- "Dynamic regions combine reference-counted or unique pointers and lexical regions together."
- `new_ukey()`, `free_ukey(k)`; `region h = open(k);` abre a chave até o fim do escopo (a chave fica consumida).
- Uma região dinâmica de chave única **não pode ser aberta recursivamente**; com chave `RC` pode.
- Chaves em armazenamento compartilhado não são destruídas com a região: "up to you... or let the GC eventually collect it". Não há finalizadores (ficou "on our To-do list").

### 3.7 Ponteiros "gordos" e limites [V]/[S]

- `@fat` carrega limites e permite aritmética, com checagem em runtime; `@thin`/`@numelts(n)`, `@notnull`, `@zeroterm`.
- `malloc(n*sizeof(t))` com `n` constante dá `@thin @numelts(n)`; não constante dá `@fat`.

### 3.8 Lições declaradas pelos autores [V]

- Arenas LIFO "are not suited to computations such as server and event loops" → motivação dos ponteiros únicos.
- Ponteiros únicos "interact poorly with other features such as exceptions, garbage collection, type abstraction, the address-of operator, undefined evaluation order".
- A combinação funcionou: o mecanismo de regiões LIFO foi reaproveitado para dar empréstimos a ponteiros únicos.
- Desempenho: tempo de execução semelhante entre GC e manual, exceto MediaNet; o ganho principal foi **pegada de memória**. Boa (C) vs Cyclone: diferença de 2-3% em vazão.
- Todos os idiomas (únicos, contagem, arenas, GC) "have proven useful": os autores defendem oferecer mais de um.
- A inferência de alocação é simples: `ufree` sobre um `malloc` comum é rejeitado; a região única precisa ser anotada.

---

## 4. Austral (linearidade, empréstimo lexical, capacidades)

Linguagem de sistemas com tipos lineares de Fernando Borretti. Objetivo explícito: simplicidade ("Kolmogorov complexity"), sem GC, sem exceções.

### 4.1 Universos e linearidade [V]

- Universos: `Free` e `Linear`. Kinds: `Free`, `Linear`, `Type` (aceita ambos, tratado como linear dentro), `Region`.
- Regra 1: um tipo é linear se contém fisicamente um tipo linear ou é declarado linear. Um tipo estruturalmente linear **não pode** ser declarado `Free`.
- Regras de uso (spec):
  - Variável linear deve ser usada **uma e exatamente uma vez** no escopo onde é definida.
  - Em ramificações: usada uma vez em cada ramo, ou em nenhum.
  - Em laços: não pode aparecer no corpo do laço nem em início/fim/condições (pode ser definida dentro do corpo).
  - "A borrow statement does not count as using the variable."
  - Valores lineares não guardados em variável não podem ser descartados.
  - Não se pode retornar com valores lineares não consumidos.
- O checker (artigo) rastreia por variável: Unconsumed, BorrowedRead, BorrowedWrite, Consumed, mais a profundidade do laço. Heurísticas "espertas" são recusadas de propósito.

### 4.2 Empréstimo e regiões [V]

- `borrow X as X' in R do ... end;` e `borrow! ...` (mutável). Referências: `&[T, R]` leitura, `&![T, R]` escrita.
- Regras: dentro do corpo, `X` não pode ser usada; `X'` só vale no corpo; não se pode consumir `X` enquanto emprestada; empréstimo mutável duplo da mesma variável na mesma expressão é erro.
- **Regiões são lexicais e nomeadas**; o usuário as escreve em funções (`generic [R: Region] function f(r: &[T, R])`). Para o atalho `&x`/`&!x` a região é anônima.
- "Borrow expressions cannot escape the statement where they appear." Não se escreve o tipo de uma referência fora do escopo em que ela é definida.
- Reborrow: não nomeado nas páginas lidas. Um caminho que começa numa referência é uma referência; referência de escrita converte para leitura.
- Comparação do autor com Rust: "Unlike Rust, Austral's borrowing is more restricted"; pega "lock, stock, and barrel from Rust" a ideia de empréstimo.

### 4.3 Capacidades [V]

- "A capability is a value that represents an unforgeable proof of the authority to perform an action." São valores lineares: destruídos por consumo, passados explicitamente, não duplicáveis.
- Raiz: `RootCapability`, recebida pelo ponto de entrada. "If a library doesn't take a Filesystem capability, it has no access to the filesystem." Não há estado global.
- Não existe um sistema de efeitos separado nas páginas lidas: capacidades são parâmetros lineares comuns.
- Módulos `Unsafe_Module` são os únicos que importam `Austral.Memory` ou usam `External_Name`.
- A quarta propriedade ("não adquiríveis do nada") "must be implemented manually by the programmer".

### 4.4 Memória [V], com contradição [V]

- `Austral.Memory` atual: `type Pointer[T: Type]: Free;` "the type of nullable pointers"; `allocate()` (análogo a `calloc`), `allocateBuffer`, `load`, `store`, `deallocate`, `loadRead`/`loadWrite`.
- **Contradição na spec**: o exemplo de racional em "Linear Types" declara `Pointer<T>` como **Linear** com `allocate(T value)` e `deallocate` devolvendo o valor, e diz "even if `T` is `Free`, `Pointer<T>` will be `Linear`". A biblioteca atual declara `Free`. A própria spec admite que "this section is out of date" sobre a sintaxe. O design linear é o que explica a segurança (esquecer `free`, `free` duas vezes e `load` depois de `free` viram erros); a biblioteca real, como lida, deixa isso para módulos unsafe.
- Também inconsistente: `loadRead(&[Pointer[T], R])` exige `Reference[T: Linear, R]`, mas `Pointer` é `Free`.

### 4.5 Limpeza e erros [V]

- "There are no exceptions and no stack unwinding and no destructors." Limpeza é uma função consumidora chamada explicitamente (convenção: `closeFile`).
- Não há `defer` na lista de instruções (skip, let, atribuição, if, case, while, for, borrow, discard, return).
- Racional: "Without exception handling, there's no benefit to an affine type system over a linear one." Exceções são rejeitadas por complexidade semântica e incompatibilidade com linearidade.
- Contra-custo declarado: "Returning tuples from every function and threading linear values through the code is very verbose", e "The linearity rules are very onerous" → o empréstimo existe para aliviar.
- Violação de contrato termina o programa.

---

## 5. Zig (alocadores explícitos, `defer`, segurança por modo de compilação)

### 5.1 Interface `Allocator` [V] (código-fonte `lib/std/mem/Allocator.zig`)

- Estrutura: `ptr: *anyopaque` + `vtable: *const VTable`. Erro único: `error{OutOfMemory}`.
- `VTable` com quatro funções, todas recebendo **alinhamento** e `ret_addr`:
  - `alloc(ctx, len, alignment, ret_addr) ?[*]u8`
  - `resize(ctx, memory, alignment, new_len, ret_addr) bool` (in-place)
  - `remap(ctx, memory, alignment, new_len, ret_addr) ?[*]u8` (pode mover; `null` = faça alloc+copy+free)
  - `free(ctx, memory, alignment, ret_addr) void`
- Requisito: `memory.len` deve ser igual ao tamanho pedido na última chamada bem-sucedida, e o alinhamento o mesmo da alocação original. **O liberador precisa conhecer o tamanho**: não há `free(ptr)` sem comprimento.
- Camada de conveniência: `create(T)`/`destroy(ptr)`, `alloc(T, n)`/`free(slice)`, `realloc`, `dupe`, `alignedAlloc`, `allocSentinel`, `print`. `create` de tipo de tamanho zero não aloca.
- Convenção da referência: "by convention, there is no default allocator in Zig. Instead, functions which need to allocate accept an `Allocator` parameter."
- Racional: "The Zig language performs no memory management on behalf of the programmer"; "Where are the bytes?".
- `error.OutOfMemory`: a referência rejeita a suposição de overcommit (Windows, embarcados e tempo real não têm) e quer código de biblioteca que trate falha.

### 5.2 Guia "Choosing an Allocator" [V]

Bibliotecas aceitam `Allocator` por parâmetro. `c_allocator` com libc. `FixedBufferAllocator` para limite conhecido em compilação. `ArenaAllocator` (sobre `page_allocator`) para programas CLI e trabalho cíclico (frame, requisição). `std.testing.FailingAllocator` testa tratamento de OOM; `std.testing.allocator` detecta vazamentos em testes. `std.heap.DebugAllocator` (antigo `GeneralPurposeAllocator`): "exactly one" na `main`. `std.heap.smp_allocator` para modo rápido.

### 5.3 `defer`/`errdefer` [V]

- `defer` executa na saída do bloco, em ordem reversa; "Inside a defer expression the return statement is not allowed". Um `defer` que nunca é alcançado nunca roda.
- `errdefer` roda na saída do bloco **se e somente se** a função retornar com erro. Padrão: "The deallocation code is always directly following the allocation code".
- Idioma de arena: `var arena = ArenaAllocator.init(page_allocator); defer arena.deinit();`.

### 5.4 Segurança por modo [V]

- Modos: debug (padrão, segurança ligada), safe, fast, small (segurança desligada em fast e small). `@setRuntimeSafety` liga/desliga por escopo.
- "Most Illegal Behavior is safety-checked." Verificados em runtime: índice fora dos limites de slice, overflow inteiro, unwrap de null, `unreachable`, campo de union errado, divisão por zero, alinhamento incorreto, sentinela errado.
- **Não verificado**: uso de ponteiro para a stack após o retorno ("dereferencing them becomes unchecked Illegal Behavior"); ponteiros de muitos itens não têm limites. A referência não descreve detecção de use-after-free/double-free no heap (isso é do `DebugAllocator`).
- `DebugAllocator` (código-fonte): captura stack traces em alloc/free; detecta **double free** (imprime os três traces: primeiro alloc, primeiro free, segundo free); detecta vazamento com traces; **nunca reutiliza endereços** (para a detecção de valores `undefined` pegar ponteiros pendentes); devolve páginas ao sistema logo para causar page fault no uso após free; custo alto (menos de 1% de eficiência em alocações de 1 byte).
- Seção "Lifetime and Ownership": "It is the Zig programmer's responsibility to ensure that a pointer is not accessed" depois de a memória sumir; a documentação da função deve dizer quem é dono ("caller owns the returned memory"). Um slice também é um ponteiro.

### 5.5 Contêineres [V]

- `std.ArrayList` atual **não guarda o alocador** (variante "unmanaged"). A versão com alocador guardado está marcada `Deprecated` (`array_list.Managed`). Isto é, o alocador passa por chamada, não é armazenado.
- A variante gerenciada ainda traz `pointer_stability: debug.SafetyLock`, "used to detect memory safety violations": invalidação de ponteiros para elementos é detectada em modo debug.
- Há `initBuffer` com `appendBounded` para listas de capacidade fixa sem alocador.

### 5.6 O que Zig NÃO garante

Segurança temporal (use-after-free, dangling para stack, leaks) fica a cargo de disciplina + `DebugAllocator`/testes. Zig é a referência de **alocação explícita sem sistema de tipos de propriedade**.

---

## 6. Comparação lado a lado

| Aspecto | Hylo | Mojo | Cyclone | Austral | Zig |
|---|---|---|---|---|---|
| Garantia contra use-after-free | sim (sem refs) | parcial (origens; `unsafe`) | sim (regiões+únicos) | sim (linear+regiões lexicais) | não (modo debug detecta) |
| Vazamentos | n/d na doc | não em geral; sim em `explicit-destroy` | GC como rede de segurança | sim (linearidade) | só em debug/teste |
| Mutação | `inout` + `&` no chamador | `mut`, sem sigilo no chamador | mutação livre; únicos por swap | `&!` / `borrow!` | livre |
| Cópia | explícita (`.copy()`) | explícita recomendada, implícita opt-in | n/a (ponteiros) | n/a | n/a |
| Propriedade | `sink` | `var` + `^` | ponteiro único; consumo | linear | convenção/documentação |
| Regiões | não (projeções) | origens (inferidas, simbólicas) | explícitas, inferência local | lexicais, nomeadas em funções | arenas (alocador), sem tipos |
| Heap | só builtin | `alloc` + `Allocation` explícita | `new`, `malloc`, regiões | `Austral.Memory` | `Allocator` por parâmetro |
| Efeito/capacidade | não | não | não | capacidades lineares | `Allocator` é uma capacidade por convenção |
| Destrutor implícito | sim (`deinit`) | sim (ASAP), opt-out linear | não (manual) | **não** | **não** (`defer`) |
| Falha de alocação | n/d | termina o programa | `NULL`/exceção [?] | n/d | `error.OutOfMemory` |

---

## 7. Fatos que pesam nos três pilares

Só o que decorre diretamente dos fatos acima. Nenhuma decisão.

### Pilar 1: semântica de valor mutável

- Exclusividade como regra **da chamada** (Hylo `inout`/`sink` únicos; Mojo `mut` sem alias com outros argumentos) é a base comum. A Opal já tem a regra equivalente (`mut` por chamada, `S0043`, `S0075`).
- Em MVS pura, toda "visão" vira projeção com `yield` (Hylo). Slices da Opal já cobrem a visão de sequência; o que falta é a visão **de campo/elemento** de tipos definidos pelo usuário (`struct`).
- Hylo e Mojo recomendam cópia **explícita**. Mojo mostra o custo do contrário: `var` sem `^` copia silenciosamente.
- Hylo e Mojo não impõem MVS em estruturas com referências/ponteiros: a garantia só vale enquanto o tipo não contém ponteiros.

### Pilar 2: regiões e arenas

- Cyclone é o único com **regiões como tipos** e medições reais: inferência local em corpo de função funciona; **fronteiras** (parâmetros, retornos, tipos) precisam de defaults ou anotações. O default "retorno = heap" de Cyclone é a escolha que a Opal **não** pode copiar sem um heap com GC.
- Austral: regiões lexicais nomeadas, só em funções e `borrow`; não se armazenam referências além do escopo.
- Mojo: origens simbólicas inferidas; o usuário só as escreve em `ref`/tipos com origem. A Opal já faz algo próximo para slices (rank de região: estático, chamador, local por profundidade).
- Arenas LIFO sozinhas não servem laços de servidor (paper de Cyclone) → arenas de vida dinâmica exigem **propriedade única da chave** da região (Cyclone) ou um recurso linear (Austral/Mojo).
- Ponteiros `alias`/`open` (Cyclone) e `borrow` (Austral) mostram o mesmo padrão: empréstimo por escopo que consome temporariamente o dono.
- Evidência de custo de anotação: 4-16% das linhas mudam em portes (Cyclone), 67% dos `alias` inferidos automaticamente.

### Pilar 3: alocação dinâmica e recursos lineares

- Austral e Mojo (`not Deinitable`) concordam: o tipo linear exige uma função consumidora **nomeada**, e o compilador recusa o abandono. Mojo permite que ela seja `raises`; Austral não tem exceções.
- Zig mostra o modelo de custo mais claro de alocação explícita: o alocador é um valor passado por parâmetro, o liberador conhece o tamanho e o alinhamento, e `OutOfMemory` é um erro de primeira classe. `defer`/`errdefer` ligam o `free` ao ponto de `alloc`.
- Mojo termina o programa na falha de `alloc`; Zig devolve erro; isto é uma escolha de design relevante para um sistema de efeitos (falha de alocação como efeito).
- Capacidades (Austral): permissão de efeito = possuir um valor linear. Zig faz o equivalente por convenção com o `Allocator`. Nenhuma das duas liga isso a **colorir funções** como `fn`/`fn!` da Opal.
- Tanto Zig (`pointer_stability: SafetyLock`, endereços nunca reutilizados) quanto Cyclone (ponteiros únicos) tratam **invalidação por realocação** como problema real: um slice para dentro de um buffer redimensionável deixa de ser válido.
- Tipos genéricos e linearidade: Mojo restringe parâmetros `[T: AnyType]` a passar adiante; Austral tem o kind `Type` que trata como linear. Ambos pagam custo em código paramétrico.

### Riscos que as fontes documentam

1. Linearidade pura é verbosa ("onerous"); todas as linguagens com ela adicionaram empréstimo.
2. Inferência de região em fronteiras é difícil; Cyclone resolveu com defaults que favorecem a heap.
3. Destruição implícita (ASAP/escopo) e guardas (locks) conflitam; Mojo documenta isso.
4. Tipos lineares + exceções/erros conflitam (Austral rejeita exceções; Mojo exige tratar cada caminho).
5. Código paramétrico sobre tipos lineares é um problema aberto nas duas linguagens que o têm.
6. Cyclone: ponteiros únicos não podem ser guardados em `datatype` (união); só tratável por análise de fluxo mais forte.

---

## 8. Pontos em aberto para a especificação da Opal

Pontos que as fontes **não resolvem** e que precisam de decisão. Nenhum foi decidido.

1. **Falha de alocação**: erro de primeira classe (Zig), término do programa (Mojo) ou efeito do sistema `fn`/`fn!`?
2. **Onde o alocador vive**: parâmetro explícito (Zig), capacidade linear (Austral), ou região/arena implícita do chamador?
3. **Escopo da linearidade**: todo tipo com recurso é linear por padrão (Austral), ou opt-in (Mojo `not Deinitable`)? Como convive com tipos copiáveis nos mesmos agregados (tuplas, arrays, slices já existentes)?
4. **Destruição**: nenhum destrutor implícito (Austral/Zig), ASAP (Mojo), ou escopo? Como `defer`/`errdefer` (Zig) se encaixam com `break give` e retorno antecipado?
5. **Função consumidora de um recurso pode falhar?** (Mojo permite `raises`; Austral não tem erro.) Depende do modelo de erros da Opal, ainda inexistente.
6. **Regiões em fronteiras**: parâmetro e retorno com região inferida ou anotada? Qual o equivalente do default de retorno de Cyclone, já que a Opal não tem GC?
7. **Arena de vida dinâmica**: quem é dono da chave, e é possível abrir a mesma arena recursivamente (Cyclone proíbe com chave única)?
8. **Invalidação**: um slice sobre um buffer dinâmico (Vec após a stdlib) deve ser invalidado em tempo de compilação por redimensionamento (empréstimo exclusivo) ou por checagem em debug (Zig)?
9. **`struct` e MVS**: campos com ponteiros/alocações quebram a independência de valor (Hylo e Mojo não impõem MVS nessas estruturas). Qual a regra da Opal para copiar um `struct` que contém um recurso linear?
10. **Código paramétrico**: como funções genéricas lidam com `T` linear (Mojo: só repassar; Austral: kind `Type`)?
11. **Concorrência**: não coberta por nenhuma fonte lida. Os modelos de `Send`/`Sync` equivalentes ficaram fora da pesquisa.

---

## Apêndice: referências

- Hylo: https://docs.hylo-lang.org/language-tour/ ; https://github.com/hylo-lang/specification
- Mojo: https://mojolang.org/docs/manual/values/ownership ; .../values/lifetimes ; .../lifecycle/explicit-destroy ; .../pointers/using-pointers
- Cyclone: https://www.cs.cornell.edu/projects/cyclone/online-manual/main-screen008.html ; Hicks et al., ISMM 2004 (https://www.cs.umd.edu/~mwh/papers/ismm.pdf) ; Grossman et al., PLDI 2002 (https://www.cs.umd.edu/projects/PL/cyclone/scp.pdf) ; Swamy et al., *Safe Manual Memory Management in Cyclone*
- Austral: https://austral-lang.org/spec/spec.html ; https://borretti.me/article/introducing-austral ; https://borretti.me/article/how-australs-linear-type-checker-works
- Zig: https://ziglang.org/documentation/master/ ; código-fonte em `lib/std/mem/Allocator.zig`, `lib/std/heap/debug_allocator.zig`, `lib/std/array_list.zig` (repositório ziglang/zig)
