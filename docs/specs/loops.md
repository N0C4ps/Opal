# Laços de repetição

**Status:** implementado em lexer, parser, AST, semântica, análise de fluxo, IR independente, lowering, backend LLVM, avaliador de constantes, CLI, exemplos e regressões. Os testes cobrem execução nativa `-O0`/`-O2`, falha controlada para `step 0` mesmo com `--no-runtime-checks`, loops dentro de chamadas puras usadas por `const`, rótulos e atribuição definida. A matriz de compatibilidade usa esses constructos nos jobs Linux/Windows, macOS e bare metal.

Esta etapa introduz `loop`, um laço de repetição infinita explícito, `while`, um laço de pré-teste, e `for`, um laço sobre intervalos inteiros. A spec prepara a integração de `break`, `continue`, `return`, valores de expressão e análise de fluxo.

## `for` sobre intervalo

`for` itera sobre um intervalo inteiro. O limite final é exclusivo com `..` e inclusivo com `..=`. O passo e o rótulo são opcionais:

```opal
for item in inicio..fim {
    instruções
}

@nome for item in inicio..=fim step passo {
    instruções
}
```

- Parênteses externos não são obrigatórios; as chaves são obrigatórias.
- `for` é somente uma instrução e não pode ser alvo de `break ... give`.
- Para descartar o item da iteração, escreva `for _ in inicio..fim { ... }`.
- O item é imutável, como um `val`, e existe apenas no escopo do corpo daquela iteração. Tentar alterá-lo é erro de compilação; seu armazenamento termina ao fim da iteração, em ordem LIFO.
- Os limites inicial e final devem ter exatamente o mesmo tipo inteiro: `i8`–`i128`, `u8`–`u128`, `isize` ou `usize`. Literais inteiros sem outro contexto inferem `i32`.
- O tipo de `step` é determinado pelo tipo dos limites: com limites assinados, `step` tem exatamente o mesmo tipo; com limites sem sinal, `step` usa o tipo assinado de mesma largura (`u8` → `i8`, `u16` → `i16`, `u32` → `i32`, `u64` → `i64`, `u128` → `i128`, `usize` → `isize`). Não há conversão implícita entre esses tipos.
- As expressões inicial, final e `step`, quando presente, são avaliadas uma única vez antes do laço começar, estritamente da esquerda para a direita. Mudar dentro do corpo variáveis usadas nesses limites não altera a contagem já estabelecida.
- Sem `step`, o incremento é `+1`.
- `step 0` constante é erro de compilação; `step 0` conhecido apenas em runtime causa falha controlada.
- Passos negativos são permitidos, por exemplo `for i in 10..=0 step -1`. A contagem regressiva deve parar antes de causar underflow em tipos sem sinal.
- Para limites sem sinal, o passo assinado permite contar para trás sem mudar o tipo do item nem fazer wrap; por exemplo, limites `u32` usam `step` do tipo `i32`.
- A direção do passo determina a direção do intervalo. Com passo positivo, início maior que o limite final é vazio; com passo negativo, início menor que o limite final é vazio. Portanto, `1..10 step -1` e `10..1 step 1` executam zero iterações.
- Com passo positivo, os itens avançam enquanto forem menores que o limite `..` ou menores/iguais ao limite `..=`. Com passo negativo, a comparação é invertida: maior que o limite `..` ou maior/igual ao limite `..=`.
- A progressão verifica o limite antes de calcular o próximo item e termina se o passo ultrapassar o limite ou a faixa representável. O controle do laço não pode causar wrap nem overflow.
- `break` sai do `for` alvo, `continue` termina a iteração atual e avança o passo antes de testar o limite novamente, e `return` encerra a função.
- Laços `for` são permitidos em funções puras e na avaliação de `const`, sujeitos às regras de efeitos e ao limite de passos de compilação.

### Inicialização definida e warnings de `for`

Como um intervalo pode não executar nenhuma iteração, atribuições feitas no corpo não inicializam por si só variáveis externas declaradas sem valor. A exceção é quando o compilador prova que o intervalo executa pelo menos uma iteração; mesmo nesse caso, a atribuição precisa ocorrer em todos os caminhos que saem do laço.

- Um intervalo vazio comprovável em compilação, como `10..5` com passo positivo, `1..10 step -1` ou `5..5`, recebe warning de corpo que nunca executa.
- Se o item da iteração for declarado com nome e não for usado, emitir warning sugerindo `_`; `for _ in ...` já expressa o descarte intencional.

Exemplo com passo e rótulo:

```opal
fn somar_impares(limite: i32): i32 {
    var soma: i32 = 0

    @externo for i in 1..=limite step 2 {
        if i == 7 {
            continue @externo
        }
        soma += i
    }

    return soma
}
```

## `while` como instrução

```opal
while condição {
    instruções
}
```

Também pode receber um rótulo: `@nome while condição { ... }`. As regras de nomes e resolução estão na seção [Rótulos e controle de fluxo](#rótulos-e-controle-de-fluxo).

- Parênteses externos na condição são opcionais, conforme as regras de [expressões e operadores](expressions-and-operators.md) e [condicionais](conditionals.md).
- As chaves são obrigatórias.
- A condição deve ser estritamente `bool`; não há conversão implícita de inteiros ou outros tipos.
- `while` é somente uma instrução e não pode ser alvo de `break ... give`.
- É um laço de pré-teste: a condição é avaliada antes de cada iteração. Se começar falsa, o corpo executa zero vezes.
- `break` sai do `while` alvo; `continue` encerra a iteração atual e volta para avaliar a condição desse `while`.
- `break @rotulo` e `continue @rotulo` atuam no laço com aquele rótulo. `return` encerra a função.
- Cada execução do corpo cria e encerra seus bindings locais. Valores e constantes declarados dentro das chaves pertencem ao escopo do corpo e deixam de existir ao fechar o bloco da iteração, com a vida de armazenamento encerrada em ordem LIFO.

### Inicialização definida e fluxo

Como um `while` comum pode executar zero vezes, uma atribuição feita no corpo não inicializa por si só uma variável declarada antes do laço. A condição constante `true` garante ao menos uma iteração, mas a atribuição ainda precisa ocorrer em todos os caminhos que saem do laço: um `break` anterior à escrita não pode deixar a variável ser lida sem inicialização. Se não houver saída alcançável, o código após o laço é inalcançável.

Laços `while` são permitidos em funções puras e na avaliação de `const`, desde que suas condições, corpos e chamadas respeitem as regras de efeitos e de valores constantes. A avaliação em compilação fica sujeita ao limite de passos descrito acima.

### Warnings de condição constante

- `while true` recebe um warning sugerindo `loop`, a forma direta de expressar repetição infinita.
- `while false` recebe um warning de que o corpo nunca executa.
- Assim como no warning de condição literal de `if`, uma condição escrita como referência a `const` booleana nomeada não recebe o warning de estilo apenas por ter valor conhecido. A análise de código inalcançável continua aplicável quando provar que o corpo não pode executar.

Exemplo de um cálculo iterativo com `while`:

```opal
fn calcular_md(a: u32, b: u32): u32 {
    var x = a
    var y = b

    while y != 0 {
        val resto = x % y
        x = y
        y = resto
    }

    return x
}
```

## `loop` como instrução

```opal
loop {
    // repete até sair com break ou return
}
```

- `loop` não recebe condição, cabeçalho ou parênteses. `loop true { ... }` não é sintaxe válida.
- As chaves são obrigatórias.
- O corpo repete até um caminho executar `break` ou encerrar a função com `return`.
- Pode haver um rótulo antes do laço, na forma `@nome loop { ... }`; as regras formais estão na seção [Rótulos e controle de fluxo](#rótulos-e-controle-de-fluxo).

## Rótulos e controle de fluxo

- Um rótulo é escrito como `@identificador` imediatamente antes de `loop`, `while` ou `for`. Rótulos não marcam blocos soltos ou `if`; `goto` não existe.
- O nome segue `snake_case` ASCII estrito: começa com letra minúscula (`a`–`z`), pode conter letras minúsculas, dígitos e `_`, e não termina em `_` nem contém `__`.
- O rótulo só é visível dentro do corpo do laço que marca, incluindo blocos e laços filhos aninhados.
- Não se pode sombrear um rótulo que ainda esteja ativo: redeclarar o mesmo nome dentro de um laço aninhado é erro de compilação. Um rótulo volta a poder ser usado depois que o laço anterior sai de escopo.
- `break` sem rótulo encerra imediatamente o laço mais interno ativo. `break @rotulo` encerra o laço nomeado e todos os blocos e laços internos atravessados, continuando depois do `}` desse alvo.
- `break give expressao` entrega um valor ao laço mais interno ativo; só é válido se esse alvo for um `loop` usado como expressão. `break @rotulo give expressao` faz o mesmo para o `loop` expressão identificado pelo rótulo, inclusive quando há outros laços internos entre o `break` e o alvo.
- Um `break ... give` só pode ter como alvo um `loop` usado como expressão. Usá-lo para sair de `while`, `for` ou `loop` usado como instrução é erro de compilação. Um `break` sem `give` dentro de `loop` expressão também é erro.
- `continue` sem rótulo encerra a iteração do laço mais interno ativo. `continue @rotulo` encerra a iteração do laço nomeado e retoma a próxima iteração daquele alvo.
- Ao continuar, `loop` volta ao início do corpo, `while` reavalia a condição e `for` aplica `step` e testa o limite antes da próxima iteração.
- `continue give ...` é inválido. `return` encerra a função inteira.
- `break` fora de um laço e `break`/`continue` para um rótulo inexistente ou inativo são erros de compilação.
- Antes de um `break` ou `continue` atravessar escopos, os valores locais desses escopos terminam deterministicamente em ordem inversa (LIFO).

```opal
val resultado = @busca loop {
    while ha_proximo_item() {
        if encontrou_resposta() {
            break @busca give resposta_atual()
        }
    }
}
```

O `break` rotulado sai do `while` interno e entrega o resultado diretamente ao `loop` expressão externo.

## `loop` como expressão

Um `loop` pode produzir um valor quando sai por `break give expressao`:

```opal
val resposta = loop {
    if pronto {
        break give calcular_resposta()
    }
}
```

- `break give expressao` entrega o valor da expressão e encerra o laço usado como expressão.
- Todo `break` que sai do `loop` expressão precisa usar `give`; um `break` simples direcionado a ele é erro de compilação.
- `break give` direcionado a um `loop` usado como instrução é erro de compilação.
- Todos os `break give` que saem do mesmo `loop` expressão devem produzir exatamente o mesmo tipo.
- Um caminho que termina com `return` é divergente: não precisa entregar um valor ao laço e não participa da inferência do tipo resultante.

## Fluxo, efeitos e warnings

- Um `loop` sem nenhum `break` alcançável não termina normalmente. O fluxo após ele é inalcançável e recebe warning; por ser divergente, esse caminho não precisa inicializar variáveis que só seriam lidas depois do laço.
- Se todos os caminhos possíveis da primeira iteração saírem imediatamente por `break`, sem possibilidade de repetir, emitir warning de repetição nula.
- Laços são permitidos em funções puras e na avaliação de `const`, desde que não violem as regras de efeitos e dependências de constantes.
- A avaliação de expressões em tempo de compilação tem limite de 1.000.000 de passos do avaliador por avaliação de constante. Cada nó avaliado consome um passo; chamadas puras aninhadas e laços compartilham o orçamento. Excedê-lo gera erro de compilação localizado, informando que a avaliação excedeu o orçamento e que o cálculo deve ser simplificado ou executado em runtime.

## Exemplo

```opal
fn buscar_potencia_acima(limite: i32): i32 {
    var atual = 1

    val resultado = loop {
        if atual > limite {
            break give atual
        }

        atual *= 2
    }

    return resultado
}
```

O `loop` usado como expressão só termina com `break give`; o `var atual` é atualizado em cada iteração, e o valor entregue pelo `break` inicializa `resultado`.

## Critérios cobertos e limites de análise

- A atribuição definida prova intervalos `for` constantes vazios, unitários e múltiplos; para limites de runtime mantém o caminho de zero iterações.
- A análise emite warning de repetição nula quando a primeira iteração termina sem possibilidade de repetição normal.
- `break`, `continue`, rótulos e laços divergentes são preservados no CFG e na IR; saídas rotuladas alcançam diretamente o destino correto.
- A inferência de cardinalidade usa a aritmética decimal arbitrária do compilador e distingue intervalos vazios, unitários e múltiplos até para `i128`/`u128`.

## Plano de implementação e testes

As cinco etapas são incrementais. Cada etapa inclui testes próprios e só termina quando seus critérios passam; erros de ambiente serão investigados e contornados, não usados como motivo para deixar a etapa pela metade.

### 1. Lexer, parser, AST e localizações

Adicionar as formas `loop`, `while`, `for`, `@rotulo`, `break`, `continue`, `step` e `give` à gramática e às representações sintática e tipada. Preservar localizações do laço, rótulo, limites, passo e transferências de controle.

**Testes:** cada forma válida isolada e aninhada; `..` versus `..=`; `step` opcional; `break @rotulo give expr`; rejeitar cabeçalho em `loop`, parênteses/chaves malformados, `break`/`continue` com sintaxe inválida, `continue give`, `break give` malformado, identificadores inválidos de rótulo e `give` fora de contexto. Verificar spans dos diagnósticos.

**Critério de saída:** concluído; a matriz de tokens, sintaxe válida/inválida e spans passa.

### 2. Resolução de rótulos, tipos, efeitos e contexto

Implementar uma pilha de laços ativos para resolução de `break`/`continue`, visibilidade e proibição de rótulos duplicados ativos. Validar o alvo de cada salto, a regra de `break give`, os tipos de condição e intervalo, o item imutável, o tipo correspondente de `step` e `step 0`. Integrar permissões `fn`/`fn!` e as restrições para `const` sem executar efeitos na compilação.

**Testes:** alvo implícito mais interno; alvo rotulado através de blocos, `if` e laços internos; rótulo inexistente, inativo ou sombreado; reutilização depois que o rótulo sai de escopo; `break give` para cada tipo de alvo; divergência de `return`; mismatches de limites e passo; tipo e imutabilidade do item; `step 0` constante e runtime; expressões de limites e passo com efeitos avaliadas uma vez, da esquerda para a direita.

**Critério de saída:** concluído; transferências inválidas são rejeitadas e os destinos de salto ficam explícitos na AST tipada.

### 3. CFG, atribuição definida, escopos e warnings

Representar entradas, retornos, saídas e continuações de cada tipo de laço no CFG. Aplicar limpeza de escopos intermediários em saídas rotuladas, modelar o zero-iteração de `while`/`for` e os caminhos de saída de `loop`, e propagar inicialização somente por caminhos que realmente alcançam a continuação.

**Testes:** leituras antes de atribuição e atribuições em todos os caminhos; `while`/`for` vazio ou possivelmente vazio; `while true` com `break` antes/depois da escrita; `loop` sem saída e pós-laço inalcançável; vários `break` rotulados e caminhos divergentes; bindings novos em cada iteração e restauração de escopos; warnings para `while true`/`false`, intervalos vazios, item não usado e repetição nula, incluindo exceções para `const` nomeada e promoção por `--strict`.

**Critério de saída:** análise de fluxo não aceita leituras possivelmente não inicializadas, não marca como inalcançável um caminho que pode sair do laço, e cada warning tem casos positivos, negativos e localização testados.

### 4. IR independente, verificador e backend

Adicionar nós de IR para os laços e saltos sem depender de tipos ou blocos básicos de LLVM. Verificar estrutura, alvos, tipos, fluxo divergente, caminhos de `break give`, tipos de `step`, intervalos e atribuições. Baixar para LLVM com blocos de condição/corpo/continuação, avanço de `for` seguro e junção dos valores de `loop` expressão.

**Testes:** IR válida e IR malformada para cada regra; comparação de intervalos inclusivos/exclusivos; incrementos e decrementos sem overflow/wrap; `continue` de `for` sempre avança e retesta; `break` rotulado atravessa os escopos corretos; cada `break give` chega à junção com o tipo certo; executáveis nativos verificam resultados e efeitos observáveis. Testar checks de runtime, inclusive `step 0`, em configurações de debug e otimização.

**Critério de saída:** toda IR produzida pelo frontend passa pelo verificador e os testes executáveis demonstram a semântica dos três laços, incluindo rótulos e casos de fronteira.

### 5. Avaliação em compilação, exemplos e matriz de compatibilidade

Executar `loop`, `while` e `for` no avaliador de constantes com orçamento compartilhado de 1.000.000 de passos por avaliação; produzir diagnóstico localizado ao exceder. Confirmar as regras de `fn`/`const`, a ausência de execução de `fn!` durante a compilação e a semântica de todos os warnings. Adicionar exemplos `.op` compiláveis e usá-los como provas de adoção.

**Testes:** loops em `const` e em chamadas puras conhecidas; resultados exatos de contagem e `break give`; orçamento abaixo, no limite e acima do limite; avaliação aninhada compartilhando combustível; funções impuras e dados runtime rejeitados em `const`; testes de execução para os exemplos. Executar `dune build @all`, `dune runtest --force`, regressões do CLI e matriz CI Linux, Windows, macOS e perfis bare metal suportados, sem depender de saída em bare metal.

**Critério de saída:** todos os casos acima passam, os exemplos compilam e executam como documentado, e cada alvo da matriz tem resultado registrado. Falta de ferramenta no ambiente local exige instalar/usar runner equivalente ou validar pelo job de CI apropriado; não encerra esta etapa como parcialmente concluída.
