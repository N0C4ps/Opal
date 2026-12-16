# Tipos compostos nominais da Opal (v1): `struct`, `enum` e `type`

**Status:** etapas A, B, C, D e E implementadas (ver "Estado da implementação" no fim). Esta é a versão 1 de três:

1. **Structs e enums** (este documento): dados e métodos iniciais.
2. Métodos, polimorfismo e formalização: não anula que os métodos já existem na versão 1.
3. Módulos e arquivos: dá utilidade a `pub`/`priv` além da própria struct.

A inspiração é Zig, com partes próprias: sem `class`, sem herança, sem construtores ocultos, sem destrutores implícitos (RAII/`Drop`) e sem vtables.

## 1. `struct`

```
struct Jogador {
    id: Id,
    priv pontos: i32 = 0,
}
```

- Nomes: `PascalCase` para o tipo; `snake_case` para campos e métodos (o aviso de nomes GEM cobre os dois).
- Uma struct define só campos e métodos, no mesmo bloco.
- Campo: `campo: Tipo` ou `campo: Tipo = expr`. O padrão é avaliado a cada instanciação em que o campo é omitido; deve ser compatível com o contexto de efeitos (um padrão impuro só vale em construção feita em `fn!`).
- Todo campo sem padrão deve ser dado na inicialização: não existe campo não inicializado.
- `priv` em campo ou método restringe o acesso aos métodos da própria struct. Se existir qualquer campo `priv`, a construção literal `Nome { ... }` fora dos métodos da struct é erro (as invariantes passam por funções como `Nome.criar(...)`).

## 2. Métodos

Funções comuns (`fn`/`fn!`) declaradas no corpo da struct ou do enum.

- Com receptor: o primeiro parâmetro é `self` (leitura), `mut self` (mutação no lugar) ou `move self` (consumo linear). O tipo é sempre o da própria struct/enum.
- Sem receptor (função associada): `fn origem(): Ponto`, chamada como `Ponto.origem()`.
- `obj.metodo(a)` é açúcar estático para `Nome.metodo(obj, a)` (com `mut obj` ou `move obj` conforme o receptor): chamada direta, sem indireção, elegível a inline.
- Se `v` é `view Nome` ou `mut view Nome`, `v.metodo()` funciona sem `v.*`.
- Método `mut self` exige `obj` ser `var` (ou `mut view`) e segue as regras de exclusividade lexical. Método `move self` consome `obj` e o invalida no escopo.

## 3. Inicialização, acesso, layout

- Nominal: `val p = Ponto { x: 10, y: 20 }`.
- Atalho: `Ponto { x, y }` quando a variável local tem o nome do campo.
- Inferida: `val p: Ponto = .{ x: 10 }`, quando o tipo é conhecido por anotação, parâmetro, retorno ou campo pai.
- Acesso `p.x`, `obj.interno.campo`. Modificar exige `var`: `p.x = 30`, `p.x += 5`, `zerar(mut p.x)`.
- **Posse:** a struct herda a categoria mais restritiva dos campos (Copy, Affine ou Linear).
- **Igualdade:** `==` e `!=` derivadas, campo a campo na ordem declarada, se todos os campos suportam `==`.
- **Layout:** por padrão o compilador reordena os campos para eliminar padding. `@repr_c struct ...` preserva a ordem e o alinhamento da ABI do alvo (para `extern "C"`).

## 4. `enum`

Uma só palavra-chave para enumeração simples e tipo soma.

```
enum Codigo : u8 { Ok = 0, Falha = 1 }

enum Resposta {
    Sucesso(i32),
    Par(i32, i32),
    Erro { codigo: u8, detalhe: str },
    Vazio,

    fn eh_sucesso(self): bool { ... }
}
```

- `PascalCase` para o enum e as variantes; `snake_case` para campos nomeados e métodos.
- Discriminantes explícitos (`= 0`) só em enum sem dados (compatível com `@repr_c`/FFI); tipo subjacente opcional.
- Construção: `Resposta.Sucesso(42)` sempre com `.`, nunca `::`. Com tipo conhecido pelo contexto, `.Sucesso(42)`.
- Layout: discriminante mínimo mais união alinhada da maior variante; nicho sem custo para `view T` e `bool`.
- Posse: a mais restritiva entre as variantes. Igualdade derivada se os dados de todas as variantes suportam: compara a variante ativa e depois os dados.

## 5. `type`, recursão e desestruturação

- `type Id = u32`, `type Ponto2D = (f64, f64)`: apelido transparente, intercambiável com o original sem conversão.
- Inclusão recursiva por valor (`struct No { prox: No }`) é erro (tamanho infinito). Recursão exige indireção finita: (1) `view No`/`mut view No` numa variante opcional de enum (estrutura temporária na pilha); (2) índices inteiros dentro de uma slice alocada numa `Region`.
- Desestruturação: `val { x, y } = p`, `var { x, y } = p`; renomear `val { x: px, y: py } = p`; descartar `val { x, _ } = p`; aninhar `val { centro: { x, y }, raio } = c`.
  - Fora dos métodos da struct, campo `priv` não pode ser extraído (só ignorado com `_`).
  - Em struct linear a desestruturação é integral (sem `_` sobre campo linear) e transfere a posse dos campos.

## 5b. Lendo um enum: `match` e `is`

`match` é seleção múltipla exaustiva, comando ou expressão com `give`, com as mesmas chaves e o mesmo `give` do `if`:

```
val pontos: i32 = match evento {
    .Pontuou(qtd) => {
        give qtd
    }
    .FimDeJogo => {
        give 0
    }
}
```

- Braço de expressão única: `.Pontuou(qtd) => qtd`, `.FimDeJogo => 0`. Braço de várias linhas usa `{ ... give valor }` (ou `return` divergente).
- Padrões: `.Sucesso(valor)`, `.Par(a, b)`, `.Erro { codigo, detalhe }`, `.Erro { codigo, _ }` e o coringa `_ => 0`, que cobre as variantes restantes.
- Exaustividade obrigatória: variante sem braço e sem `_` é erro de compilação.
- Modos: leitura (`match evento`), mutação (`match mut evento { .Pontuou(mut qtd) => { qtd += 10 } ... }`) e consumo linear (`match move evento { ... }`).

`if expr is .Variante(...)` testa uma variante só, sem `_ => {}`:

```
if evento is .Pontuou(qtd) {
    // qtd é val, visível só neste bloco
}
```

- Combina com `and`: `if evento is .Pontuou(qtd) and qtd > 10 { ... }`; `qtd` já vale logo depois do `is` na mesma condição.
- Mutação: `if mut evento is .Pontuou(mut qtd) { qtd += 5 }`.

## 6. Exemplo

```
type Id = u32

struct Jogador {
    id: Id,
    priv pontos: i32 = 0,

    fn criar(id: Id): Jogador { return Jogador { id } }
    fn adicionar_pontos(mut self, qtd: i32) { if qtd > 0 { self.pontos += qtd } }
    fn obter_pontos(self): i32 { return self.pontos }
}

enum Evento { Pontuou(i32), FimDeJogo }

fn! main(): u8 {
    var j = Jogador.criar(1)
    j.adicionar_pontos(50)
    val { id, _ } = j
    val ev: Evento = .Pontuou(j.obter_pontos())
    if id == 1 and j.obter_pontos() == 50 { return 0 }
    return 1
}
```

## 7. Plano de implementação

A. `type` e `struct` só com dados (declaração, literal nominal/atalho/inferido, acesso, atribuição, igualdade, posse, layout, LLVM nos 6 alvos).
B. Valores padrão e `priv`.
C. Métodos, funções associadas, auto-desreferência em `view`, `mut self`/`move self`.
D. Desestruturação de struct.
E. `enum` simples, depois tipo soma, `.Variante`, igualdade e nicho; `match` e `is`.
F. Recursão válida (`view` em variante, índices em `Region`) e `@repr_c`.

## 8. Abrir um enum: `match` e `is`

**Literal de struct em condição:** dentro da condição de `if`, `else if`, `while` e `for`, o literal exige parênteses: `if a == (Nome { x: 1, y: 2 }) { ... }`. O parser fica sem backtracking.

**`match`** (comando, ou expressão com `give`), exaustivo:

```
val pontos: i32 = match evento {
    .Pontuou(qtd) => { give qtd }
    .FimDeJogo => { give 0 }
}
```

- Braço de uma só expressão pode omitir `{ give ... }`: `.Pontuou(qtd) => qtd`, `.FimDeJogo => 0`. Bloco com várias linhas usa `give valor` (ou `return` divergente).
- Padrões: `.Sucesso(v)`, `.Par(a, b)`, `.Erro { codigo, detalhe }`, `.Erro { codigo, _ }` e `_` (as variantes restantes).
- Faltou variante e não há `_`: erro de compilação.
- Posse: `match e` lê, `match mut e` permite `.Pontuou(mut qtd) => { qtd += 10 }`, `match move e` consome (enum linear).

**`is`** (um caso só): `if evento is .Pontuou(qtd) { ... }`. O nome nasce como `val` dentro do bloco, e também à direita de `and` na mesma condição: `if evento is .Pontuou(qtd) and qtd > 10 { ... }`. Mutação: `if mut evento is .Pontuou(mut qtd) { qtd += 5 }`.

## 9. Dúvidas

- `mut self`: os parâmetros mutáveis atuais são escritos `d: mut []i32`; o receptor usa o prefixo (`mut self`), como na spec. Implemento como está na spec.

## 10. Estado da implementação

**Etapa A (feita):** `type`, `struct` com campos, literal nominal, atalho de campo e `.{ ... }` inferido (o tipo vem de anotação, parâmetro, retorno ou campo pai), `p.x`, `p.a.b`, atribuição e `+=` em campos, igualdade derivada, posse herdada, structs em tuplas, arrays e parâmetros. Literal de struct em condição de `if`/`while`/`for` exige parênteses.

- Internamente a semântica mantém o tipo nominal (`Named`); a AST tipada já o traz expandido para a tupla dos campos, então IR e backend não mudam e funcionam nos 6 alvos.
- Diagnósticos: S0107 (não é struct), S0108 (campo inexistente), S0109 (campo repetido), S0110 (campo faltando), S0111 (`.{}` sem tipo), S0112 (tipo do campo), S0113 (tipo declarado duas vezes), S0114 (tipo desconhecido), S0115 (campo repetido na declaração), S0116 (tipo contém a si mesmo), S0117 (struct sem campos).
**Etapa B (feita):** valores padrão e `priv`.

- O padrão é checado contra o tipo do campo em cada literal que o omite (S0112) e é avaliado ali, sem enxergar variáveis locais; o chamador define o contexto de efeitos. Vale para `Nome { ... }` e para `.{ ... }` (`.{}` usa só padrões).
- `priv`: S0118 (literal de struct com campo `priv` fora dos métodos) e S0119 (ler, escrever ou passar um campo `priv` fora dos métodos). "Dentro dos métodos" é o caminho do chamador começar pela struct, então os métodos da etapa C já funcionam sem mudança; os métodos da etapa C a usam.

**Etapa C (feita):** métodos e funções associadas.

- `fn`/`fn!` (e `priv fn`) no corpo da struct. Internamente o método `m` de `Nome` é a função `Nome.m`; `self` ganha o tipo `Nome`. Receptores: `self`, `mut self`, `move self`; sem `self` é função associada (`Nome.origem()`).
- `obj.m(a)` é resolvido na semântica para a chamada comum `Nome.m(obj, a)` (com `mut obj` ou `move obj` conforme o receptor); `Nome.m(mut obj, a)` também é aceito. Tudo depois da semântica só vê a chamada.
- Um `view`/`mut view` chama o método sem `.*`, e lê/escreve campos sem `.*` (`v.x`, `v.x += 1`).
- Se a struct é linear (guarda uma `Region`), `self` e `mut self` viram `view`/`mut view` do receptor, porque um valor linear não pode ser lido por valor.
- Diagnósticos: S0120 (sem método), S0122 (receptor que não é struct/enum), S0123 (método `priv` fora da struct), S0124 (função associada chamada com receptor). O aviso de nomes GEM olha só o nome do método.
- `move self` numa struct linear só é útil junto da desestruturação (etapa D), pois um campo linear não pode ser movido sozinho.

**Etapa D (feita):** desestruturação de struct em `val`/`var`.

- Padrões: `val { x, y } = p`, `val { x: px, y: py } = p`, aninhado `val { centro: { x, y }, raio } = c`, e `_` solto para ignorar o resto (`val { x, _ } = p`). `campo: _` descarta um campo.
- Sem `_` solto o padrão precisa citar todos os campos (S0125). Os tipos vêm da struct do inicializador; se ele ainda não é conhecido, S0127. Campo repetido ou inexistente reaproveita S0109/S0108.
- Fora dos métodos da struct, um campo `priv` só pode ser ignorado com `_` (S0128).
- Struct linear: o inicializador é `move a`, e todo campo linear tem de ser ligado a um nome (S0126). Isso fecha o `move self` da etapa C: `val { r, n } = move self`.
- A desestruturação de tupla com elementos lineares passou a funcionar também (o temporário oculto não conta como linear).

**Etapa E (feita):** `enum`, `match` e `is`.

- **Declaração:** `enum Nome { ... }` com variantes sem dados, `V(T, U)` ou `V { campo: T }`, métodos no corpo, discriminantes explícitos (`V = 5`) e tipo subjacente (`enum Cor : u8`) só em enum sem dados. Construção `Nome.V(...)` ou `.V(...)` (tipo pelo contexto); `Nome.V` sem dados.
- **Layout:** enum sem dados é só o inteiro do discriminante. Enum com dados é a união sobreposta da etapa F (abaixo).
- **Igualdade:** `==` e `!=` derivadas, campo a campo na ordem declarada, se todos os campos suportam `==`.
- **Layout:** por padrão o compilador reordena os campos para eliminar padding. `@repr_c struct ...` preserva a ordem e o alinhamento da ABI do alvo (para `extern "C"`).

## 4. `enum`

Uma só palavra-chave para enumeração simples e tipo soma.

```
enum Codigo : u8 { Ok = 0, Falha = 1 }

enum Resposta {
    Sucesso(i32),
    Par(i32, i32),
    Erro { codigo: u8, detalhe: str },
    Vazio,

    fn eh_sucesso(self): bool { ... }
}
```

- `PascalCase` para o enum e as variantes; `snake_case` para campos nomeados e métodos.
- Discriminantes explícitos (`= 0`) só em enum sem dados (compatível com `@repr_c`/FFI); tipo subjacente opcional.
- Construção: `Resposta.Sucesso(42)` sempre com `.`, nunca `::`. Com tipo conhecido pelo contexto, `.Sucesso(42)`.
- Layout: discriminante mínimo mais união alinhada da maior variante; nicho sem custo para `view T` e `bool`.
- Posse: a mais restritiva entre as variantes. Igualdade derivada se os dados de todas as variantes suportam: compara a variante ativa e depois os dados.

## 5. `type`, recursão e desestruturação

- `type Id = u32`, `type Ponto2D = (f64, f64)`: apelido transparente, intercambiável com o original sem conversão.
- Inclusão recursiva por valor (`struct No { prox: No }`) é erro (tamanho infinito). Recursão exige indireção finita: (1) `view No`/`mut view No` numa variante opcional de enum (estrutura temporária na pilha); (2) índices inteiros dentro de uma slice alocada numa `Region`.
- Desestruturação: `val { x, y } = p`, `var { x, y } = p`; renomear `val { x: px, y: py } = p`; descartar `val { x, _ } = p`; aninhar `val { centro: { x, y }, raio } = c`.
  - Fora dos métodos da struct, campo `priv` não pode ser extraído (só ignorado com `_`).
  - Em struct linear a desestruturação é integral (sem `_` sobre campo linear) e transfere a posse dos campos.

## 5b. Lendo um enum: `match` e `is`

`match` é seleção múltipla exaustiva, comando ou expressão com `give`, com as mesmas chaves e o mesmo `give` do `if`:

```
val pontos: i32 = match evento {
    .Pontuou(qtd) => {
        give qtd
    }
    .FimDeJogo => {
        give 0
    }
}
```

- Braço de expressão única: `.Pontuou(qtd) => qtd`, `.FimDeJogo => 0`. Braço de várias linhas usa `{ ... give valor }` (ou `return` divergente).
- Padrões: `.Sucesso(valor)`, `.Par(a, b)`, `.Erro { codigo, detalhe }`, `.Erro { codigo, _ }` e o coringa `_ => 0`, que cobre as variantes restantes.
- Exaustividade obrigatória: variante sem braço e sem `_` é erro de compilação.
- Modos: leitura (`match evento`), mutação (`match mut evento { .Pontuou(mut qtd) => { qtd += 10 } ... }`) e consumo linear (`match move evento { ... }`).

`if expr is .Variante(...)` testa uma variante só, sem `_ => {}`:

```
if evento is .Pontuou(qtd) {
    // qtd é val, visível só neste bloco
}
```

- Combina com `and`: `if evento is .Pontuou(qtd) and qtd > 10 { ... }`; `qtd` já vale logo depois do `is` na mesma condição.
- Mutação: `if mut evento is .Pontuou(mut qtd) { qtd += 5 }`.

## 6. Exemplo

```
type Id = u32

struct Jogador {
    id: Id,
    priv pontos: i32 = 0,

    fn criar(id: Id): Jogador { return Jogador { id } }
    fn adicionar_pontos(mut self, qtd: i32) { if qtd > 0 { self.pontos += qtd } }
    fn obter_pontos(self): i32 { return self.pontos }
}

enum Evento { Pontuou(i32), FimDeJogo }

fn! main(): u8 {
    var j = Jogador.criar(1)
    j.adicionar_pontos(50)
    val { id, _ } = j
    val ev: Evento = .Pontuou(j.obter_pontos())
    if id == 1 and j.obter_pontos() == 50 { return 0 }
    return 1
}
```

## 7. Plano de implementação

A. `type` e `struct` só com dados (declaração, literal nominal/atalho/inferido, acesso, atribuição, igualdade, posse, layout, LLVM nos 6 alvos).
B. Valores padrão e `priv`.
C. Métodos, funções associadas, auto-desreferência em `view`, `mut self`/`move self`.
D. Desestruturação de struct.
E. `enum` simples, depois tipo soma, `.Variante`, igualdade e nicho; `match` e `is`.
F. Recursão válida (`view` em variante, índices em `Region`) e `@repr_c`.

## 8. Abrir um enum: `match` e `is`

**Literal de struct em condição:** dentro da condição de `if`, `else if`, `while` e `for`, o literal exige parênteses: `if a == (Nome { x: 1, y: 2 }) { ... }`. O parser fica sem backtracking.

**`match`** (comando, ou expressão com `give`), exaustivo:

```
val pontos: i32 = match evento {
    .Pontuou(qtd) => { give qtd }
    .FimDeJogo => { give 0 }
}
```

- Braço de uma só expressão pode omitir `{ give ... }`: `.Pontuou(qtd) => qtd`, `.FimDeJogo => 0`. Bloco com várias linhas usa `give valor` (ou `return` divergente).
- Padrões: `.Sucesso(v)`, `.Par(a, b)`, `.Erro { codigo, detalhe }`, `.Erro { codigo, _ }` e `_` (as variantes restantes).
- Faltou variante e não há `_`: erro de compilação.
- Posse: `match e` lê, `match mut e` permite `.Pontuou(mut qtd) => { qtd += 10 }`, `match move e` consome (enum linear).

**`is`** (um caso só): `if evento is .Pontuou(qtd) { ... }`. O nome nasce como `val` dentro do bloco, e também à direita de `and` na mesma condição: `if evento is .Pontuou(qtd) and qtd > 10 { ... }`. Mutação: `if mut evento is .Pontuou(mut qtd) { qtd += 5 }`.

## 9. Dúvidas

- `mut self`: os parâmetros mutáveis atuais são escritos `d: mut []i32`; o receptor usa o prefixo (`mut self`), como na spec. Implemento como está na spec.

## 10. Estado da implementação

**Etapa A (feita):** `type`, `struct` com campos, literal nominal, atalho de campo e `.{ ... }` inferido (o tipo vem de anotação, parâmetro, retorno ou campo pai), `p.x`, `p.a.b`, atribuição e `+=` em campos, igualdade derivada, posse herdada, structs em tuplas, arrays e parâmetros. Literal de struct em condição de `if`/`while`/`for` exige parênteses.

- Internamente a semântica mantém o tipo nominal (`Named`); a AST tipada já o traz expandido para a tupla dos campos, então IR e backend não mudam e funcionam nos 6 alvos.
- Diagnósticos: S0107 (não é struct), S0108 (campo inexistente), S0109 (campo repetido), S0110 (campo faltando), S0111 (`.{}` sem tipo), S0112 (tipo do campo), S0113 (tipo declarado duas vezes), S0114 (tipo desconhecido), S0115 (campo repetido na declaração), S0116 (tipo contém a si mesmo), S0117 (struct sem campos).
**Etapa B (feita):** valores padrão e `priv`.

- O padrão é checado contra o tipo do campo em cada literal que o omite (S0112) e é avaliado ali, sem enxergar variáveis locais; o chamador define o contexto de efeitos. Vale para `Nome { ... }` e para `.{ ... }` (`.{}` usa só padrões).
- `priv`: S0118 (literal de struct com campo `priv` fora dos métodos) e S0119 (ler, escrever ou passar um campo `priv` fora dos métodos). "Dentro dos métodos" é o caminho do chamador começar pela struct, então os métodos da etapa C já funcionam sem mudança; os métodos da etapa C a usam.

**Etapa C (feita):** métodos e funções associadas.

- `fn`/`fn!` (e `priv fn`) no corpo da struct. Internamente o método `m` de `Nome` é a função `Nome.m`; `self` ganha o tipo `Nome`. Receptores: `self`, `mut self`, `move self`; sem `self` é função associada (`Nome.origem()`).
- `obj.m(a)` é resolvido na semântica para a chamada comum `Nome.m(obj, a)` (com `mut obj` ou `move obj` conforme o receptor); `Nome.m(mut obj, a)` também é aceito. Tudo depois da semântica só vê a chamada.
- Um `view`/`mut view` chama o método sem `.*`, e lê/escreve campos sem `.*` (`v.x`, `v.x += 1`).
- Se a struct é linear (guarda uma `Region`), `self` e `mut self` viram `view`/`mut view` do receptor, porque um valor linear não pode ser lido por valor.
- Diagnósticos: S0120 (sem método), S0122 (receptor que não é struct/enum), S0123 (método `priv` fora da struct), S0124 (função associada chamada com receptor). O aviso de nomes GEM olha só o nome do método.
- `move self` numa struct linear só é útil junto da desestruturação (etapa D), pois um campo linear não pode ser movido sozinho.

**Etapa D (feita):** desestruturação de struct em `val`/`var`.

- Padrões: `val { x, y } = p`, `val { x: px, y: py } = p`, aninhado `val { centro: { x, y }, raio } = c`, e `_` solto para ignorar o resto (`val { x, _ } = p`). `campo: _` descarta um campo.
- Sem `_` solto o padrão precisa citar todos os campos (S0125). Os tipos vêm da struct do inicializador; se ele ainda não é conhecido, S0127. Campo repetido ou inexistente reaproveita S0109/S0108.
- Fora dos métodos da struct, um campo `priv` só pode ser ignorado com `_` (S0128).
- Struct linear: o inicializador é `move a`, e todo campo linear tem de ser ligado a um nome (S0126). Isso fecha o `move self` da etapa C: `val { r, n } = move self`.
- A desestruturação de tupla com elementos lineares passou a funcionar também (o temporário oculto não conta como linear).

**Etapa E (feita):** `enum`, `match` e `is`.

- **Declaração:** `enum Nome { ... }` com variantes sem dados, `V(T, U)` ou `V { campo: T }`, métodos no corpo, discriminantes explícitos (`V = 5`) e tipo subjacente (`enum Cor : u8`) só em enum sem dados. Construção `Nome.V(...)` ou `.V(...)` (tipo pelo contexto); `Nome.V` sem dados.
- **Layout (diferente da spec):** enum sem dados é só o inteiro do discriminante. Enum com dados é a tupla `(tag, slots...)`: o tag é o índice da variante e cada variante reaproveita os slots de mesmo tipo de variantes anteriores (`Ok(i32)` e `Erro(i32)` dividem um slot); os slots que a variante ativa não usa ficam zerados. Ou seja, **não há união sobreposta nem nicho** por enquanto: o tamanho é a soma dos slots distintos, não a maior variante. O IR e o backend ganharam só o valor `Zero_value`.
- **Igualdade:** `==`/`!=` derivadas: compara o tag e, se iguais, só os campos da variante ativa. A comparação de `str` dentro de tuplas/enums foi consertada no backend.
- **`match`:** exaustivo (S0129), comando ou expressão com `give`, braço `=> expr` ou `=> { ... give v }`, `_` cobre o resto (e tem de ser o último, S0130). Modos `match e`, `match mut e`, `match move e`. A semântica o reescreve numa cadeia de `is` sobre `e` (uma cópia oculta quando `e` não é um lugar, ou com `move`); a cadeia é um condicional `total`, cujo último braço não precisa de teste.
- **`is`:** `e is .V(x)`, `e is .V { campo, _ }`, `mut e is .V(mut x)`. `e` tem de ser um lugar (S0141). Os nomes valem no bloco e à direita de `and` (não sob `or`/`not`). Fora de `mut`, o nome é uma cópia (`val`) definida no começo do bloco; com `mut`, é um apelido que lê e escreve o dado dentro de `e`.
- **Linear:** `match move` num enum com `Region` entrega a região ao braço; um valor linear declarado dentro de um braço tem de ser consumido nele (o verificador de posse agora trata cada braço como escopo).
- **Diagnósticos:** S0129 (match não exaustivo), S0130 (braço depois de `_` ou repetido), S0131 (dados da variante), S0132 (variante inexistente), S0134 (variante repetida), S0136/S0137 (discriminantes), S0138 (tipo subjacente), S0139 (enum sem variantes), S0140 (não é enum), S0141 (`is`/`match` sem lugar), S0142/S0143 (`mut` no padrão), S0145 (não é enum).

**Etapa F (feita):** união sobreposta, recursão por `view`, `@repr_c` e reordenação de campos.

- **União sobreposta:** um enum com dados é `{ tag, blob }`. O blob é um único bloco que as variantes dividem: seu tamanho é o da maior variante (`enum` com `Circulo(i64)`, `Retangulo { w: i32, h: i32 }` e `Rotulo(u8, bool, i16)` ocupa tag + 8 bytes, não a soma). O blob tem o alinhamento do campo mais alinhado; cada variante é vista como um struct dos seus campos, e o LLVM calcula os deslocamentos. No IR é o tipo `Overlay` (tag e, por variante, discriminante e tipos dos campos); o valor é construído num temporário zerado.
- **Nicho:** um enum de duas variantes, uma sem dados e outra com um único campo `view T` ou `bool` (`Algo(view T) | Nada`, `Sim(bool) | Nao`), não guarda tag: um `view` nunca é nulo e um `bool` nunca vale 2, então `null`/`2` representam a variante sem dados. O enum ocupa um ponteiro ou um byte. Outros casos (mais variantes, outros tipos) usam tag + blob.
- **Recursão por `view`:** `enum Lista { No(i32, view Lista), Fim }` e `struct Nodo { v: i32, prox: view Nodo }` valem. O tipo recursivo não é expandido além do `view`: no IR o alvo do view é `Opaque nome`, resolvido pela tabela que o lowering preenche. `is`/`match` aceitam um `view`/`mut view` de enum (lêem e escrevem através dele). Recursão por índices de um slice de `Region` não precisa de suporte: já é código comum.
- **`@repr_c`:** `@repr_c struct ...` mantém os campos na ordem declarada (com o alinhamento do alvo). Sem o atributo o compilador guarda os campos do mais alinhado para o menos alinhado (ordem estável), para sobrar menos padding; os campos são sempre acessados por nome, então isso não aparece no programa; os inicializadores de um literal rodam na ordem declarada, mesmo que os campos fiquem guardados em outra (`Typed_struct`). `@repr_c` num enum é aceito e não muda nada (o layout do enum com dados já é tag + blob). Passar struct por valor através de `extern "C"` **não foi feito**: exige classificar o ABI de cada alvo (SysV, Win64, AAPCS, RISC-V) e o `extern` continua aceitando só escalares e `raw_ptr` (S0099).
- **Diagnósticos:** P0095 (atributo desconhecido), P0096 (atributo fora de `struct`/`enum`).
