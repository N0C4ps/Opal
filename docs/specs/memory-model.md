# Modelo de memória da Opal

**Status:** especificação fechada em 7 seções. **Nada disto está implementado**, exceto o que a seção "Estado da implementação" indica. Pesquisa de apoio: [../research/memory-model-prior-art.md](../research/memory-model-prior-art.md).

O modelo é a união de três pilares: semântica de valor mutável (MVS), regiões com inferência estática e alocação dinâmica com recursos lineares acoplada aos efeitos (`fn` e `fn!`). Não há borrow checker com anotações de tempo de vida, GC, RAII implícito nem heap global.

Notação: `[]T` e `mut []T` são slices; `view T` e `mut view T` são visões únicas.

---

## 1. Modelo de memória

### 1.1 Domínios físicos

| Domínio | Conteúdo | Regras |
|---|---|---|
| `.rodata` | `const` e literais imutáveis | vida igual à do programa, protegido contra escrita, custo zero |
| `.data` / `.bss` | só MMIO e estado interno do runtime | variáveis globais mutáveis comuns são proibidas |
| Pilha | `val`, `var` e parâmetros | alocação LIFO em O(1) por quadro, sujeita ao limite do alvo |
| Dinâmica explícita | memória de regiões | só em `fn!`, presa a uma `Region`; sem heap global nem GC |

**Estouro de pilha:** um guard em runtime dispara trap controlado. Ele é eliminado estaticamente quando o compilador prova que a chamada cabe na pilha.

### 1.2 Semântica de valor mutável

- Todo dado (`i32`, tuplas, `[N]T`, etc.) é um valor independente: nenhuma referência compartilhada oculta.
- Valores puros não têm endereço garantido (podem viver em registrador ou ser duplicados). Um endereço estável só existe enquanto há uma visão ativa.
- Parâmetro de leitura `x: T` tem semântica de valor imutável. O compilador escolhe entre registrador (até 2 palavras de máquina) e endereço interno somente leitura. É otimização, sem efeito na semântica.
- Alterar um dado sem copiá-lo exige `mut` na assinatura e na chamada. Passar o mesmo lugar, ou lugares sobrepostos, como `mut` duas vezes, ou junto a uma leitura do mesmo lugar na mesma chamada, é erro (`f(mut x, x)`). Intervalos constantes disjuntos (`f(mut a[..2], mut a[2..])`) são permitidos.

### 1.3 Hardware e segurança

- Memória endereçável por byte (`u8` = 8 bits), com a ordem de bytes nativa do alvo. Conversões de endianness são sempre explícitas.
- Nenhuma leitura de memória não inicializada (análise de inicialização definitiva).
- Nenhum endereço nulo (`0x0`) no código seguro. A invariante vale 100%, inclusive para `void` e slices vazios, que guardam um endereço pendente alinhado (`align_of(T)`).
- Layout e alinhamento determinísticos. `void` ocupa 0 bytes.
- MMIO e ponteiros crus de FFI ficam em tipos próprios (`mmio T`, `raw_ptr T`), nunca vazam para `view T`. Ver seção 8. Não existe `unsafe`.

---

## 2. Referências e acesso indireto

A Opal proíbe ponteiros crus, aritmética de ponteiros e `null` no código seguro. Existem dois mecanismos de visão, ambos não nulos e de custo zero.

| | Visão contígua | Visão única |
|---|---|---|
| Tipos | `[]T`, `mut []T` | `view T`, `mut view T` |
| Forma | par `(ponteiro, len: usize)`, 2 palavras | ponteiro não nulo, 1 palavra |
| Aponta para | 0 ou mais elementos inicializados | exatamente um valor inicializado |
| Limites | checados | não se aplica |

- **Uso idiomático:** parâmetros continuam `x: T` e `mut x: T`. `view T` serve para variáveis locais, campos de estruturas e retorno de apontamento a um elemento interno de uma coleção ou região, sem copiá-lo.
- **Criação:** `val v = view lugar` e `val mv = mut view lugar`. `mut view` exige um lugar `var` ou derivado de `mut view` ou `mut []T`.
- **Subtipagem:** `mut view T` converte para `view T` (e `mut []T` para `[]T`); o inverso é erro. A conversão é um rebaixamento que empresta.
- **Exclusividade lexical (sem borrow checker):** enquanto uma `mut view` ou `mut []T` derivada de `x` estiver ativa, da criação até o último uso, `x` e outras visões de `x` não podem ser lidas nem alteradas diretamente. Várias visões de leitura simultâneas são livres.
- **Erros:** `view T` nunca é nula (ausência de valor usa união marcada opcional); `v + 1` é erro (dados contíguos usam slices); `mut view` de `const` ou de `.rodata` é erro.
- **Origem de retorno:** pode-se retornar `view` ou slice derivado de parâmetro `mut x: T` (região do chamador) e de parâmetro `view T` ou `mut view T`. Parâmetro de leitura `x: T` continua proibido, por não ter endereço estável.

## 3. Acesso indireto: o operador `.*`

Não há desreferência implícita. Todo acesso por uma visão única usa o operador pós-fixo `.*`, no nível 1 de precedência, junto com `.`, `()` e `[]`, associativo à esquerda.

```
v.*        // valor apontado
v.*.0      // elemento de tupla
v.*[i]     // elemento de array ou slice
v.*.len    // comprimento
v.*.*      // view view T
```

- **Sem operadores diretos:** `v == w`, `v + 1` e `v < w` são erro. Escreve-se `v.* == w.*`, `v.* + 1`.
- **Escrita:** `mv.*` é um lugar mutável completo: `mv.* = x`, `mv.* += 1`, `mv.*.0 = 10`, `mv.*[i] = 20`, atribuição de tupla `(mv.*.0, mv.*.1) = (mv.*.1, mv.*.0)`. Escrever por `view T` é erro.
- **Ortogonalidade:** com `view mut []U`, `v.* = outra` é erro (não redireciona), mas `v.*[i] = 10` vale (o conteúdo do slice é mutável).
- **`mut` sobre lugares com desreferência:** `f(mut mv.*)` e `f(mut mv.*.0)` valem, respeitando exclusividade. Sub-visões herdam a região da visão pai.
- **Cópia:** `val s = v.*` copia o valor (array ou tupla independente). A região só é herdada quando o valor copiado já carrega visões.
- **Tipos de tamanho zero:** `v.*` não lê memória.
- **Ordem de avaliação:** em `mv.*[i] = e`: `mv`, depois `i`, depois `e`, e por último a checagem de limites e a gravação.

---

## 4. Alocação dinâmica

### 4.1 Efeitos

Criar, alocar, reiniciar ou liberar memória dinâmica exige `fn!`. Em `fn` ou `const` é erro de compilação.

### 4.2 `Region`

Toda alocação pertence a uma `Region`: arena linear, O(1), sem fragmentação. Não há `malloc`/`free` avulsos.

- `Region` é um tipo linear: `val r2 = r1` é erro; a posse se transfere com `move`.
- `new_region()`: só em alvo hospedado.
- `new_region_with_capacity(bytes: usize)`: reserva capacidade contígua.
- `new_region_from_buffer(mut buf: mut []u8)`: sobre um buffer explícito. Obrigatório em bare-metal.
- `reset_region(mut reg)`: volta o ponteiro da arena em O(1). Exige que nenhuma visão derivada de `reg` esteja ativa.
- `free_region(move reg)`: libera tudo em O(1) e invalida `reg` estaticamente.

### 4.3 Alocação sempre inicializada

A API segura nunca expõe memória não inicializada.

- `alloc(mut reg, valor): mut view T`
- `alloc_slice(mut reg, n, valor): mut []T`: aloca `n * size_of(T)` bytes alinhados e preenche com `valor`. Se `n == 0`, não aloca e devolve slice vazio com endereço pendente alinhado.
- Tipos de tamanho zero consomem 0 bytes e devolvem visão com endereço pendente.
- A inicialização no lugar, no estilo `set`/`out`, fica reservada para construir estruturas grandes campo a campo quando `struct` for especificado.

### 4.4 Falha de memória e restrições da v1

- `alloc` e `alloc_slice` dão trap determinístico se a memória acabar (nunca devolvem `0x0`). `n * size_of(T)` com overflow dá o mesmo trap. `try_alloc` e `try_alloc_slice` ficam reservadas para o sistema de erros.
- **Tipos alocáveis:** só dados puros (escalares, tuplas, arrays fixos e `struct`s compostos só desses). É proibido alocar o que carrega referência ou obrigação linear: `view T`, `mut view T`, `[]T`, `mut []T` e `Region`. Isso fecha o buraco de uma região guardar uma view para outra região liberada antes. Estruturas ligadas usam índices (`usize`, `u32`).
- **Hospedeiro:** a região cresce encadeando blocos, sem mover os antigos (as visões entregues continuam válidas). Alocação maior que um bloco recebe um bloco dedicado.

### 4.5 `in reg`: vínculo de região no retorno

```
fn! criar_lista(mut reg: Region, n: usize): mut []i32 in reg {
    return alloc_slice(mut reg, n, 0)
}
```

O resultado pertence à região de `reg`, mas **não empresta `reg` de forma exclusiva**, então várias alocações na mesma região são livres. O vínculo bloqueia só `free_region(move reg)`, `reset_region(mut reg)` e `move reg` enquanto houver visão ligada a `reg` viva. Funciona igual com `mut reg: Region` e com `view Region`. É mecanismo geral da linguagem, não regra interna das primitivas.

---

## 5. Posse e `move`

### 5.1 Três categorias estáticas

| Categoria | Tipos | Cópia | Saída do `}` |
|---|---|---|---|
| Copy | primitivos, `view T`, `[]T`, e tuplas, `[N]T` e `struct`s só de copiáveis | sim | livre |
| Affine | `mut view T`, `mut []T` e compostos que os contenham | não (exige `move`) | livre, sem destrutor |
| Linear | `Region`, recursos externos e compostos que os contenham | não (exige `move`) | proibido sem consumo |

### 5.2 `move`

- Sintaxe: `val b = move a`, `b = move a`, `consumir(move a)` (a assinatura declara `move r: Region`) e `return move a`.
- Depois de `move a`, `a` fica não inicializada: ler, criar visão ou mover de novo é erro. Uma `var` volta a ser usável por nova atribuição.
- É erro executar `move a` com qualquer visão ativa sobre `a`.
- Não existe move parcial (`move arr[i]`, `move t.0`). Tuplas lineares só se desestruturam por inteiro: `val (x, y) = move t`.
- Em `if`/`else`, se um ramo move e o outro não, a variável fica inválida depois.
- **Laços:** o estado de cada variável no fim da iteração (no `}` e em cada `continue`) tem de ser igual ao estado na entrada do laço. Isso permite "libera e recria dentro do ciclo" e recusa deixar o recurso consumido na volta. Um `break` ou `return` imediato não tem próxima iteração.

Leituras adotadas (não confirmadas por escrito, mas usadas nos exemplos):
- Argumento sem `move` nunca consome: empresta durante a chamada, também para tipos affine e lineares. Só o parâmetro declarado `move` transfere a posse.
- Pode-se mover de um `val` (o binding fica consumido). Não se move de parâmetro sem `move`.
- Um parâmetro `move` vale como variável mutável local.
- Resultados de função e literais não precisam de `move`.

### 5.3 Compartilhamento

Várias visões de leitura apontam para o mesmo dado sem cópia nem contagem de referência. A escrita é exclusiva porque `mut view` e `mut []T` não são copiáveis e bloqueiam o alvo enquanto ativos. Multi-dono e concorrência ficam para a stdlib, com tipos lineares atômicos de clonagem e liberação explícitas. A linguagem base não faz contagem de referência oculta.

---

## 6. Tempo de vida

### 6.1 Quatro regiões estáticas (sem anotações `'a`)

Da mais longa para a mais curta:

1. `static`: `const`, literais em `.rodata`, estados `.data`/`.bss`.
2. `param`: parâmetros `mut x: T`, `Region`, `view T` e slices recebidos do chamador. Retornáveis. Parâmetros de leitura `x: T` não têm região estável.
3. `region(r)`: dados de `alloc` / `alloc_slice`. Válida enquanto `r` existir e não sofrer `reset_region` ou `free_region`. Mover `r` com visão ativa é sempre erro, então não existem visões viajando com uma região movida.
4. `block(B)`: variáveis locais da pilha, da definição até o `}` do bloco.

### 6.2 Escape e composição

- A região do valor atribuído deve durar pelo menos tanto quanto o bloco da variável de destino. Reatribuir uma `var v: view T` com uma visão de bloco interno, ou retornar visão de local ou de região local, é erro.
- O retorno de visão herda a região mais curta entre os argumentos de visão, ou a do parâmetro indicado por `in reg`.
- Uma tupla ou array com visões tem a região mais curta entre seus elementos.

### 6.3 Último uso e laços

- O bloqueio de uma `mut view` ou `mut []T`, e o vínculo `in reg`, terminam no último uso da visão ou de qualquer sub-visão, sem blocos artificiais.
- Uma visão definida fora de um laço e usada dentro dele vive até o `}` do laço (proíbe `free_region` e `reset_region` dentro).
- Em `if`/`else`, uma visão usada só em um ramo termina no fim desse ramo.
- Os operandos de um `defer` contam como uso na saída do escopo.

### 6.4 Saída de escopo (LIFO)

Ao sair de um bloco por fluxo normal, `break`, `continue` ou `return`:

1. Avalia-se a expressão de `return <expr>`.
2. Executam-se os `defer` ativos em ordem inversa.
3. Destroem-se as locais da pilha em ordem inversa.
4. Recurso linear não consumido até o `}` é erro de compilação.

---

## 7. Liberação de recursos

### 7.1 Obrigação linear explícita

Não há RAII implícito nem GC. Todo valor linear é consumido exatamente uma vez antes do fim do escopo, por função destrutora (`free_region(move r)`), transferência (`consumir(move r)`) ou `return move r`. Erros de compilação:

- sair de um bloco com recurso linear ativo;
- descartar recurso linear com `_` (`val _ = new_region()`, `_ = move reg`);
- sobrescrever `var` linear ainda ativa (`reg = new_region()` sem liberar a anterior);
- destruir tupla ou array linear sem desestruturar e consumir cada elemento linear.

### 7.2 Fluxo

- **Condicionais:** todos os ramos que não divergem terminam com o mesmo estado linear.
- **Laços:** vale a regra única da seção 5.2. Um recurso criado dentro do laço é consumido antes de qualquer saída da iteração.

### 7.3 `defer`

`defer <stmt>` (ou `defer { ... }`) executa ao sair do bloco por qualquer caminho normal (`}`, `return`, `break`, `continue`), em ordem LIFO, depois de avaliar o `return <expr>`.

- `defer free_region(move reg)` satisfaz a obrigação linear de `reg` em todas as saídas do bloco e bloqueia qualquer `move` ou liberação manual posterior. `reg` continua utilizável até a saída.
- Deve estar no mesmo bloco da criação ou recebimento do recurso (proibido dentro de `if` para recurso externo).
- Não pode conter `return`, `break` ou `continue` que escapem dele. Não roda em trap.
- `fn` só aceita `defer` puro; `fn!` aceita ambos.
- Um `return` antes da linha do `defer`, com o recurso linear ativo, é erro.

---

## 8. MMIO e FFI

Não existe `unsafe` na Opal. MMIO e FFI são construções normais da linguagem, isoladas do resto por tipos próprios que nunca viram `view T`. Os tipos são prefixos, como `view T` (sem `<T>`, que colidiria com `<` e `>`).

### 8.1 Acoplamento com `fn!`

- Toda operação de MMIO, `memory_fence()` e toda chamada a função `extern` exige função impura `fn!`.
- Usar MMIO ou chamar `extern` dentro de `fn` pura ou de `const` é erro (`E0001` e `V0013`, como qualquer outro efeito).

### 8.2 MMIO: `mmio T` e `mut mmio T`

Registradores de periféricos não passam pela semântica normal de valor: o otimizador não os guarda em cache, não os funde e não os reordena entre si.

- `mmio T` é registrador só de leitura. `mut mmio T` é de leitura e escrita (e também lê, como `mut view` lê). `T` é um inteiro de no máximo uma palavra de máquina: `size_of(T) <= size_of(usize)`. Em alvo de 32 bits, `mmio u64` é `S0096`; o programa mapeia as duas metades.
- Criação por endereço fixo, com `T` vindo da anotação ou do uso:
  - `val flags: mmio u32 = mmio_map(0x101F_1018)`
  - `var dados: mut mmio u32 = mut_mmio_map(0x101F_1000)`
- O endereço é `usize` alinhado a `size_of(T)`. Constante `0` é `S0097`, constante desalinhada também; endereço dinâmico `0` ou desalinhado dá trap. `mmio T` é sempre não nulo.
- `mmio_read(reg)` faz leitura volátil e aceita `mmio T` e `mut mmio T`. `mmio_write(mut reg, valor)` faz escrita volátil, na ordem do código.
- `mmio T` não tem `.*`, aritmética de endereço, comparação, nem conversão para `view T` ou `T`.
- Dois `mut_mmio_map` com o mesmo endereço literal na mesma função são `S0098`. Com endereço calculado, o registrador é compartilhado por natureza e a exclusividade (`S0082`) não se aplica.
- Só alvos bare-metal. Em alvo hospedado, `mmio_map` e `mut_mmio_map` são `S0095` (o endereço físico não existe no espaço do usuário).
- `memory_fence()` emite uma barreira completa de hardware e de compilador. Acessos voláteis só se ordenam entre si; a barreira garante que buffers na RAM estejam visíveis antes do `mmio_write` que dispara um periférico (DMA).
- Portas de E/S do x86 (`in`/`out`) não são memória mapeada: ficam fora do núcleo, no módulo de sistema `arch.x86`, e só existem nos alvos x86 (`S0101` nos outros, inclusive hospedado):
  - `val status: u8 = arch.x86.port_in(0x3FD)` lê da porta (`u16`) com largura `u8`, `u16` ou `u32`, dada pelo tipo do resultado.
  - `arch.x86.port_out(0x80, valor)` escreve `valor` (`u8`, `u16` ou `u32`) na porta. Outra largura é `S0102`, e um literal sem tipo vira `i32`, então o valor precisa ter tipo explícito.
  - Exigem `fn!`, como todo MMIO. São asm inline (`in`/`out`) com `sideeffect`, então nunca são fundidas nem removidas.

### 8.3 FFI: `extern` e `raw_ptr T`

- Declaração: `extern "C" fn! write(fd: i32, buf: raw_ptr u8, count: usize): isize`. O `!` é obrigatório (`P0080`); a função não tem corpo. Parâmetros e retorno são números, `bool`, `char` e `raw_ptr` (`S0099` para o resto, e para `mut`/`move`).
- `raw_ptr T` e `mut raw_ptr T` têm uma palavra de máquina. São os únicos tipos que admitem o endereço `0` (`null_ptr()`, `val nulo: raw_ptr u8 = null_ptr()`), só para APIs C que exigem `NULL`. `view T`, `T` e `mmio T` continuam não nulos. A mutabilidade de `raw_ptr` só documenta a API C: `raw_ptr` e `mut raw_ptr` se unificam.
- Criação: `s.ptr` em um slice ou view devolve `raw_ptr T` (`mut raw_ptr T` se for `mut`). O comprimento vem explícito por `s.len`: `write(fd, buf.ptr, buf.len)`. `.ptr` em outro tipo é `S0100`.
- `raw_ptr T` não pode ser desreferenciado (`.*`), comparado, convertido para inteiro nem voltar a `view T`.
- Vida útil: `.ptr` não prende nem estende a vida do dado. O compilador só garante que o slice ou a view está vivo durante a chamada `extern` síncrona. Reter o ponteiro depois do retorno é contrato da API C (ou da `Region` que o mantém viva).
- Tipos compostos só cruzam `extern` com layout de ABI definido; `@repr_c` fica para o capítulo de `struct`.

```opal
const UART0_DR: usize = 0x101F_1000
const UART0_FR: usize = 0x101F_1018
const UART_TX_FULL: u32 = 1 << 5

extern "C" fn! hardware_yield()

fn! uart_enviar_byte(byte: u8) {
    val flags = mmio_map(UART0_FR)
    var dados = mut_mmio_map(UART0_DR)

    while (mmio_read(flags) & UART_TX_FULL) != 0 {
        hardware_yield()
    }

    mmio_write(mut dados, byte to u32)
}
```

## Exemplos

```
fn! calcular_soma_dinamica(n: usize): i64 {
    var reg = new_region()
    val dados = alloc_slice(mut reg, n, 10)

    var soma: i64 = 0
    for i in 0..dados.len {
        dados[i] += (i wrap to i32)
        soma += (dados[i] to i64)
    }

    free_region(move reg)
    return soma
}
```

```
fn escolher_maior(a: view i32, b: view i32): view i32 {
    if a.* >= b.* {
        return a
    }
    return b
}

fn! main(): u8 {
    var reg = new_region()
    val a: view i32 = alloc(mut reg, 42)
    val b: view i32 = alloc(mut reg, 99)

    val maior = escolher_maior(a, b)
    val resultado = maior.*

    free_region(move reg)      // 'a', 'b' e 'maior' já tiveram o último uso

    if resultado == 99 {
        return 0
    }
    return 1
}
```

```
fn! processar_lote(tamanho: usize, abortar: bool): u8 {
    var reg = new_region()
    defer free_region(move reg)

    val buf = alloc_slice(mut reg, tamanho, 0)
    if buf.len == 0 or abortar {
        return 1               // roda free_region(move reg)
    }

    buf[0] = 7
    val res = buf[0]
    return res                 // avalia 'res' e roda free_region(move reg)
}
```

---

## Estado da implementação

Já existe no compilador (v0.07): slices `[]T` e `mut []T`, ranges, indexação com limites, regiões de slices sensíveis ao fluxo (`S0076`), sobreposição de `mut` (`S0043`, `S0075`), escrita em iteração (`S0068`, `S0077`), tuplas e arrays por valor, análise de inicialização definitiva. **Etapa A (views) implementada:** `view T`, `mut view T`, `view lugar`, `mut view lugar`, `.*` como leitura e como lugar (`=`, `+=`, `.N`, `[i]`, `mut v.*`), diagnósticos `S0078` a `S0081`, região de views no verificador de regiões (parâmetro `mut` pertence ao chamador e pode ser devolvido), `view` de constante vira dado do programa. **Etapa B (exclusividade lexical) implementada:** um `mut view` ou `mut []T` guardado em variável vive da definição ao último uso (com laços e ramos de `if` exclusivos); qualquer outro acesso a armazenamento sobreposto nesse intervalo é `S0082`, salvo por empréstimos derivados dele. Empréstimos só de leitura (`view`, `[]T`) também são detentores: escrever ou criar um `mut` sobre o mesmo armazenamento enquanto eles ainda serão usados é `S0082`. Campos de tupla são distinguidos (`mut view p.0` e `p.1` coexistem); o resultado de uma chamada que devolve empréstimo cobre o argumento `mut` inteiro. **Etapa C (`move`) implementada para o que existe hoje:** `move` em argumento, `val`, `return`, parâmetro `move x: T`; `mut view` e `mut []T` são afins (`S0086` ao copiar sem `move`), uso após `move` é `S0084`, o `if` junta como "movido se movido em algum ramo", a regra de laço é `S0085`, `move` inválido (parâmetro emprestado, valor copiável, parte de valor) é `S0087`, incompatibilidade com o parâmetro é `S0083`. O parâmetro `move` é um local mutável (pode ser reatribuído) e deve ter tipo não copiável (`S0089`). A regra de consumo de valores lineares (`S0088`: consumir exatamente uma vez, em todos os ramos) está implementada e testada com uma categoria injetada; ela passa a valer para tipos reais com `Region`. **Etapa D (`defer`) implementada:** `defer <stmt>` e `defer { ... }`; o bloco é copiado para cada saída do escopo que o declarou (fim do escopo, `return` depois de avaliar o operando num temporário, `break`/`continue` dos escopos internos ao laço), em ordem LIFO, e as passagens de regiões, exclusividade e `move` enxergam o código já expandido (operandos contam como usos na saída). `return`/`break`/`continue` que saem do bloco são `S0090`. Não roda em trap por construção. **Etapa E (`Region`) implementada:** tipo linear `Region`, `new_region`, `new_region_with_capacity` (só hospedado, `S0092`), `new_region_from_buffer`, `reset_region`, `free_region(move r)`, `alloc` e `alloc_slice` (exigem `fn!`), `in reg` no tipo de retorno (`S0094`), só dados simples (`S0093`). Runtime gerado em LLVM: blocos encadeados no hospedado, trap de OOM no bare-metal. A exclusividade (`S0082`) trata alocações da mesma região como compartilhadas. **Etapa F implementada:** guard de pilha (função recursiva, ou cuja pilha estimada passa de 4096 bytes, confere `sp - estimativa` contra o limite e dá trap; as demais são cobertas pelo guard de um chamador ou cabem na folga, o que elimina o guard estaticamente; o limite é `sp` na entrada menos o orçamento do alvo: 12 KB bare-metal, 64 KB UEFI, 6 MB hospedado, 768 KB hospedado no Windows nativo) e slice de array de `void` com endereço alinhado não nulo. **Refinamentos:** uma `Region` criada com `new_region_from_buffer` segura o buffer até o último uso (incluindo o `free_region`): acessar o buffer antes disso é `S0082`. A estimativa do guard de pilha é um limite superior (cada expressão ganha um slot, arrays temporários e argumentos de saída contam), e o orçamento hospedado é escolhido perguntando ao clang pelo alvo (`-dumpmachine`): 768 KB para Windows, 6 MB nos demais. **MMIO e FFI (seção 8) implementados:** `mmio T`, `mut mmio T`, `mmio_map`, `mut_mmio_map`, `mmio_read`, `mmio_write`, `memory_fence`, `arch.x86.port_in` e `arch.x86.port_out`, `extern \"C\" fn!`, `raw_ptr T`, `null_ptr()` e `.ptr`; diagnósticos `S0095` a `S0102` e `P0080`. Acesso volátil no LLVM (`load volatile` e `store volatile`), `extern` vira `declare` com `zeroext`/`signext` para inteiros pequenos. **Todo o resto desta spec é novo.**

Itens de implementação pendentes:

1. ~~Lexer e parser: token `.*`, palavra `view`~~ (feito). Faltam `move`, `defer` e `in` no tipo de retorno.
2. ~~`view T` e `mut view T`: tipos e `.*`~~ (feito). Faltam as regras de sobreposição, que dependem do item 3.
3. ~~Exclusividade lexical de `mut view` e `mut []T`~~ (feito, `S0082`).
4. ~~Verificador de afinidade para `move`~~ (feito). Falta apenas o tipo linear real (`Region`).
5. ~~`defer`~~ (feito, expandido no AST tipado).
6. ~~`Region` e a API de alocação: runtime de arena com blocos encadeados, `new_region_from_buffer` em bare-metal, trap de OOM.~~ (feito)
7. ~~Região `region(r)` e `in reg` no verificador de regiões; relaxar "parâmetro array é local" para parâmetros `mut`, `view` e `mut view`~~ (feito nas etapas A e E).
8. ~~Slice de `void` com endereço pendente não nulo (hoje o ponteiro é `null` nesse caso).~~ (feito)
9. ~~Guard de pilha com eliminação estática~~ (feito; a estimativa de quadro é conservadora e por IR).
10. ~~MMIO e FFI (seção 8)~~ (feito). Falta `@repr_c` (com `struct`).
