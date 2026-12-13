# Variáveis e constantes

**Status:** parser, resolução de nomes/escopos, análise de inicialização e atribuição via CFG, IR e LLVM para variáveis locais estão implementados e cobertos por testes. Constantes locais/globais são avaliadas e substituídas em compilação; o folding tipado cobre operadores inteiros, `f32`/`f64` IEEE, comparações, lógica e bitwise. A etapa ainda aguarda a execução da matriz macOS no GitHub Actions.

## Forma geral de declaração

Declarações seguem um padrão visual único:

```opal
palavra_chave nome: Tipo = expressao
```

A anotação de tipo pode ser omitida quando o compilador consegue inferi-la. Isso é demonstrado pelos exemplos de `const` sem tipo explícito.

Uma **definição** introduz um identificador novo no escopo atual por meio de `const`, `val` ou `var`. Quando inclui `= expressao`, a definição também inicializa imediatamente o identificador.

## Tipo explícito e inferido

A forma completa de uma definição inicializada é `palavra_chave nome: Tipo = valor`; a forma sem anotação é `palavra_chave nome = expressao`. Uma definição `val` ou `var` sem inicializador sempre exige `: Tipo`. `const` não pode adiar a inicialização.

Uma anotação exige que a expressão inicial tenha exatamente o tipo declarado. Literais numéricos abstratos são a exceção contextual: podem assumir o tipo anotado se o valor couber na faixa dele. Não há conversões implícitas entre valores tipados.

Sem anotação, a expressão determina o tipo da definição:

- Um valor vindo de outra variável ou do retorno de uma função conserva exatamente aquele tipo. Por exemplo, se `porta` é `u16`, `val copia = porta` define `copia` como `u16`.
- Um literal inteiro sem contexto infere sempre `i32`. Se o valor não couber em `i32`, é erro de compilação; o compilador não promove automaticamente para `i64` ou outro tipo. Explicite, por exemplo, `val grande: i64 = 5_000_000_000`.
- Um literal decimal infere `f64`; um literal booleano infere `bool`; um literal de caractere infere `char`.
- A inferência é bidirecional para literais abstratos em expressões: se um operando já tem tipo, um literal compatível assume esse tipo. Assim, com `x: u8`, `val y = x + 5` infere `y` como `u8` e tipa `5` como `u8`.

Tipos unsigned (`u8` a `u128`), `usize`, `isize` e `null` não são escolhidos como tipo padrão para literais sem contexto; quando forem necessários, devem vir de uma anotação explícita ou de uma expressão cujo tipo já esteja determinado. `null` e seu tipo de destino ainda dependem da futura especificação de referências/ausência de valor.

Depois de definida, uma variável conserva seu tipo durante toda a vida. Atribuições precisam usar exatamente esse tipo. Para um tipo diferente, é necessária uma nova definição com shadowing ou uma conversão explícita quando essa sintaxe for especificada.

## Constantes de compilação

`const` declara um valor estritamente imutável, resolvido integralmente durante a compilação. A declaração exige um inicializador; não há `const` sem valor inicial.

```opal
const MAX_TENTATIVAS = 3
const PI: f64 = 3.1415926535
```

Uma constante pode ser declarada no nível do arquivo (escopo global do módulo), dentro de uma função ou em um bloco. O valor do inicializador não pode depender de entrada do usuário, relógio ou chamada a função `fn!`.

`const` exige inicialização na própria definição. Não existe reserva de nome para constante sem valor inicial.

Tentar atribuir um novo valor a uma constante depois da declaração é erro de compilação, tanto para uma constante local quanto global. Exemplos inválidos:

```opal
idade = 30
MAX_TENTATIVAS = 5
```

Uma definição `const` não pode fazer shadowing de um nome existente. `val` e `var` podem fazer shadowing, inclusive de identificadores externos; cada declaração dessas palavras-chave sempre cria uma nova definição no escopo atual, nunca uma reatribuição.

## Nomes de constantes

Nomes seguem as regras léxicas de identificadores da Opal: ASCII, começam com letra ou `_`, e podem conter letras, dígitos e `_`. Não podem começar com dígito. O lexer aceita maiúsculas.

O padrão GEMlang recomenda `SCREAMING_SNAKE_CASE` para constantes. Desvios geram warning no modo normal e erro com `--strict`; o lexer aceita letras maiúsculas.

## Variáveis locais

`val` e `var` só podem ser declaradas dentro de funções ou blocos; são proibidas no nível do arquivo. Ambas podem ser declaradas com ou sem valor inicial. Sem valor inicial, a anotação de tipo é obrigatória:

```opal
val idade = 25
val altura_em_cm: u16
altura_em_cm = 38

var saldo = 25
var contador = 0
var resultado: i32
```

Quando o inicializador é fornecido na declaração, o tipo pode ser inferido ou anotado. O valor de uma variável pode vir de uma expressão constante ou ser calculado em tempo de execução.

O padrão GEMlang recomenda `snake_case` para nomes de variáveis e valores (`val` e `var`). Desvios geram warning no modo normal e erro com `--strict`. Um nome iniciado por `_` continua permitido e suprime o warning de variável não utilizada; isso não altera o critério de estilo `snake_case`.

## Escopos e visibilidade

### Escopo de arquivo

No nível do arquivo, `val` e `var` são proibidas; somente declarações `const` e funções podem aparecer. Constantes de arquivo são visíveis em todas as funções do mesmo arquivo, mesmo que apareçam depois do ponto onde são usadas. Funções também podem ser chamadas antes de sua declaração no arquivo. A ordem das declarações globais não muda a resolução dos nomes, e não há declarações de protótipo no estilo C/C++.

### Escopos de bloco

Cada bloco `{ ... }` cria um escopo léxico próprio: corpo de função, ramos `if`/`else`, loops e blocos isolados escritos diretamente pelo programador. `const`, `val` e `var` locais ficam visíveis a partir da linha da definição até o fechamento do bloco que as contém. Ao sair do bloco, seus nomes deixam o escopo.

O armazenamento local de `val` e `var` termina deterministicamente quando o bloco sai de escopo, em ordem LIFO. O compilador pode otimizar o armazenamento quando a semântica observável e a duração da vida forem preservadas. Constantes de compilação não exigem armazenamento de runtime.

### Imutabilidade e atribuição

- Uma declaração sem inicialização imediata, como `val porta: u16` ou `var resultado: i32`, exige tipo explícito e reserva o nome sem permitir leitura até sua atribuição inicial.
- `val` é imutável depois de inicializada. Pode receber o valor na declaração ou por uma atribuição inicial posterior, exatamente uma vez em cada caminho de execução. Se algum caminho atribuir duas vezes ou ler antes da primeira atribuição, é erro de compilação.
- A atribuição inicial de `val` pode ocorrer em ramificações exclusivas: por exemplo, uma vez no ramo `if` e uma vez no ramo `else` conta como uma atribuição em cada caminho. Depois do ponto de junção, a variável está inicializada.
- `var` é mutável. Sua primeira escrita inicializa a variável e libera leituras; as escritas seguintes são reatribuições.
- O tipo de uma mesma variável não muda durante sua vida. Para usar o mesmo nome com outro tipo, é necessário declarar um novo binding por shadowing.
- Uma nova definição `val` ou `var` pode reutilizar um nome já existente no mesmo bloco ou em qualquer bloco externo. A constante não pode fazer shadowing de um nome existente.
- Como shadowing cria um binding novo, o tipo e a mutabilidade do binding interno podem ser diferentes dos do binding ocultado.
- Na inicialização de uma definição que faz shadowing, a expressão à direita é resolvida antes de o novo nome passar a valer. Em `val x = x + 1`, o `x` à direita refere-se ao binding anterior. Se esse binding ainda não foi inicializado, há erro de compilação.
- Ao fechar um bloco interno, o binding criado nele termina; o binding externo ocultado volta a ser visível com seu tipo e estado anteriores.

Uma **atribuição inicial** fornece o primeiro valor a uma definição ainda não inicializada. Uma **reatribuição** substitui o valor de uma variável que já possui valor. A sintaxe simples é `identificador = expressao`:

```opal
val porta: u16
porta = 443

var pontos: i32 = 0
pontos = 1
```

Reatribuição é permitida somente para `var`. Atribuir a um `val` já inicializado ou a um `const` é erro de compilação. A expressão à direita precisa ter exatamente o tipo da variável; não há conversão implícita.

A atribuição é uma instrução, nunca uma expressão. `x = 10` não produz valor: portanto não pode ser usada como condição, e `a = b = c` não é uma atribuição encadeada válida.

### Atribuição composta

São suportadas formas compostas apenas para operadores binários já definidos:

- Aritméticas: `+=`, `-=`, `*=`, `/=`, `%=` (`%=` somente com inteiros).
- Bit a bit e shifts: `&=`, `|=`, `^=`, `<<=`, `>>=`.

`alvo op= expressao` equivale a `alvo = alvo op expressao`, respeitando as mesmas regras de tipos e operadores. O alvo só pode ser um `var` já inicializado; atribuição composta não pode inicializar uma variável e não pode ser usada em `val` ou `const`. O alvo/endereço é avaliado uma única vez.

Operadores compostos também são instruções, não expressões. Não existem `++` ou `--`; o incremento é escrito, por exemplo, como `contador += 1`.

### Atribuição definida e valores não inicializados

Não é obrigatório inicializar `val` ou `var` na declaração, desde que o tipo seja explícito. A análise de atribuição definida deve provar estaticamente que a variável recebeu um valor em todos os caminhos possíveis antes de cada leitura. Ler antes disso é erro de compilação.

Essa verificação é estática: a execução não deve zerar memória automaticamente nem carregar flags extras para detectar inicialização. O compilador não permite leitura de valores indeterminados nem lixo de memória. A análise deve considerar cada caminho de controle e garantir que `val` seja atribuído no máximo uma vez por caminho.

### Warnings de uso e mutabilidade

- Uma `var` que nunca é alterada após a inicialização gera warning educativo sugerindo `val`.
- Uma variável `val` ou `var` que não é usada gera warning de variável não utilizada.
- Um nome iniciado por `_` suprime o warning de variável não utilizada.
- Os warnings seguem o comportamento geral da CLI: aparecem normalmente e `--strict` os promove a erros.

## Avaliação de constantes

Chamadas a funções puras `fn` podem participar do valor de um `const`, desde que a chamada e seu resultado sejam resolvidos integralmente durante a compilação. Isso exige que os argumentos também sejam constantes avaliáveis. Chamadas a `fn!` são sempre proibidas em `const`, pois podem produzir efeitos e depender do estado do mundo externo. As constantes tipadas internas já existentes (`f32.NAN`, `f32.INFINITY`, `f64.NAN`, `f64.INFINITY`) são reconhecidas pelo compilador.

## Pontos ainda em aberto

- As regras da análise de atribuição definida para loops, retornos antecipados e saídas de bloco, quando esses fluxos forem especificados.
- Como diagnosticar ciclos entre constantes de arquivo que referenciem umas às outras.

## Etapas de implementação

A implementação será dividida em cinco etapas incrementais. Cada etapa acrescenta testes de regressão antes da seguinte.

### 1. Lexer, parser e AST de definições e atribuições — implementada

Adicionar as palavras-chave `const`, `val` e `var`, anotações de tipo opcionais/obrigatórias conforme a forma da definição, inicializadores, instrução `identificador = expressao` e operadores compostos (`+=`, `-=`, `*=`, `/=`, `%=`, `&=`, `|=`, `^=`, `<<=`, `>>=`). A AST deve distinguir definição, atribuição simples e atribuição composta; atribuições não entram na AST de expressões como valores.

**Critério de saída:** testes de parse para cada forma válida, declarações sem inicializador e atribuições; rejeitar `const` sem inicializador, `val`/`var` sem tipo e inicializador, atribuições encadeadas e todos os operadores compostos proibidos. Spans apontam para o nome, operador ou anotação relevante.

### 2. Resolução de nomes, escopos e shadowing — implementada para os blocos atuais

Construir uma tabela de símbolos com escopo global de arquivo e escopos léxicos de bloco. `const` e funções de arquivo são resolvidos independentemente da ordem no arquivo; `val` e `var` só podem ser locais e passam a ser visíveis a partir da definição. Implementar shadowing de `val`/`var` no mesmo bloco e em blocos externos, rejeitar shadowing por `const`, resolver o inicializador de shadowing contra o binding anterior e restaurar o binding externo quando o bloco filho termina.

**Critério de saída:** testes de visibilidade antes/depois da declaração, uso de funções e constantes globais declaradas mais abaixo, proibição de `val`/`var` globais, shadowing com mudança de tipo/mutabilidade, inicializadores que leem o binding anterior e restauração após fechar bloco.

### 3. Tipos, inicialização e atribuição definida — motor CFG implementado

Aplicar tipos explícitos e inferidos, checagem exata em inicializadores e atribuições, imutabilidade de tipo, atribuição inicial de `val` uma vez por caminho, escrita inicial de `var`, reatribuição somente de `var` inicializada e erro de leitura antes da inicialização. A inferência contextual deve preservar tipos vindos de variáveis/retornos e adaptar literais abstratos. Atualizar o inteiro sem contexto para sempre inferir `i32`; valor fora da faixa de `i32` exige anotação/contexto tipado e não é promovido automaticamente.

A análise opera sobre um grafo de fluxo e propaga um conjunto finito de estados possíveis por worklist até ponto fixo, sem inserir flags ou zeragem em runtime. A sintaxe de `if`/`else` e loops ainda precisa de especificação própria; não inventar essa gramática nesta etapa. Enquanto isso, o frontend envia seu fluxo sequencial ao mesmo motor e testes unitários constroem merges e ciclos diretamente.

**Critério de saída:** matrizes de tipos por inicializador e atribuição; casos válidos e inválidos de `val` e `var`; leitura antes de escrita; duas escritas de `val` no mesmo caminho; inicialização de `val` em ramos mutuamente exclusivos no teste do motor de fluxo; confirmar ausência de inicialização/checagem de runtime.

### 4. Avaliação de constantes e dependências — implementada para o fluxo atual

Implementar `const` global e local com avaliação integral em compilação usando expressões constantes suportadas, incluindo chamadas `fn` puras quando argumentos, corpo e resultado puderem ser avaliados completamente. Rejeitar dependência de entrada, relógio e chamadas `fn!`; validar tipo e limites do resultado; diagnosticar referências inválidas e ciclos entre constantes de arquivo. Reutilizar a semântica de operadores e literais já implementada.

**Critério de saída:** testes de constantes locais/globais antes e depois do uso, inferência e anotação, valores constantes válidos, overflow, dependências, ciclos, chamadas puras avaliáveis e rejeição de chamadas `fn!`.

### 5. IR, backend, warnings e prova integrada — parcial

Baixar definições e atribuições para a IR própria, preservando mutabilidade, escopos, duração LIFO e avaliação única do alvo em `op=`. Emitir armazenamento/leitura/escrita no backend sem expor LLVM na IR pública. Adicionar warnings para variáveis não usadas (suprimidos por `_`), `var` nunca alterada, `snake_case` em `val`/`var` e `SCREAMING_SNAKE_CASE` em `const`; `--strict` promove todos a erros.

**Critério de saída:** verificador da IR cobre atribuições e tipos; programas `.op` compilam e executam; warnings têm spans e promoção correta; programas de prova passam em Linux, Windows via Wine, macOS e nos seis alvos bare metal. A etapa só está completa quando os testes de atribuição definida cobrem todo controle de fluxo que a Opal tiver implementado.

## Lacunas conhecidas da implementação atual

- O evaluator de `fn` pura segue as construções de fluxo existentes na Opal. Ao adicionar novas construções de controle, elas também precisarão ser interpretáveis em compilação para poderem participar de `const`.
- A análise CFG já testa merges, retorno de fluxo e ciclos; a gramática de controle de fluxo da linguagem ainda não existe e não foi inventada nesta etapa.
- A matriz local passou em Linux ELF, Windows PE/COFF via Wine e nos seis perfis bare metal. O job macOS no GitHub Actions é a verificação remota ainda pendente.
