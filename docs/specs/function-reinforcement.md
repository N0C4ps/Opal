# Reforço do sistema de funções

Este documento registra a etapa de reforço das funções da Opal, com foco em desempenho, funcionamento e semântica. As regras novas serão acrescentadas conforme forem definidas; esta abertura não introduz sintaxe ou comportamento novo por conta própria.

## Base já definida e implementada

- `fn` declara uma função pura. Ela pode ler seus parâmetros e chamar funções puras, mas não pode produzir efeitos nem chamar `fn!`.
- `fn!` concede permissão geral para efeitos. Uma função `fn!` pode chamar funções puras e impuras.
- O retorno pode ter tipo explícito ou inferido; a regra de reforço exige tipo explícito em todos os parâmetros. A inferência de retorno considera o programa globalmente.
- Funções podem ser referenciadas antes da declaração no arquivo; não há protótipos nem sobrecarga de nomes no escopo atual.
- `return` encerra a função. Retornos `void` usam `return` sem expressão.
- `main` é `fn!`, não recebe parâmetros nesta versão e retorna `u8`, explícito ou inferido.

As regras atuais e seus limites de implementação estão detalhados em [functions.md](functions.md) e [main-function.md](main-function.md).

## 1. Declarações e sistema de efeitos

### Efeito declarado na função

Toda função declara desde a primeira palavra-chave se é pura ou se tem permissão para efeitos:

- `fn` declara função pura. Ela não pode fazer I/O, acessar estado global mutável, ler hardware nem chamar uma função `fn!`. Pode ser executada em runtime e pelo avaliador de constantes, quando os argumentos e operações forem computáveis em compilação.
- `fn!` concede permissão geral para interagir com o mundo externo e produzir efeitos.

Esta regra consolida o modelo `fn`/`fn!` já implementado. O acesso a estado global mutável e a hardware ainda depende da implementação desses recursos; quando forem adicionados, devem respeitar esta fronteira.

### Assinatura e retornos

A forma geral é `fn[!] nome(parametros) : TipoRetorno { ... }`. A anotação de retorno pode ser omitida quando a inferência consegue determinar o tipo. Se a função não tiver retorno com expressão, o tipo inferido é `void`.

Todos os `return` de uma função devem concordar: retornos com expressão precisam produzir o mesmo tipo; misturar `return` com expressão e `return` sem expressão é erro de compilação. Uma função inferida como `void` não pode retornar um valor, e uma função não-`void` precisa produzir o valor exigido em todos os caminhos que terminam normalmente.

**Recursão exige retorno explícito.** Se uma função chama a si mesma, direta ou indiretamente por um ciclo de chamadas (por exemplo, `f` chama `g` e `g` chama `f`), cada função recursiva participante deve declarar `: TipoRetorno`. Isso evita depender de uma inferência circular. Regras adicionais de fronteira para módulos ficam fora desta etapa.

### Unicidade e escopos de declaração

Sobrecarga continua proibida: dentro do mesmo escopo ou módulo, cada nome de função corresponde a uma única implementação.

Funções podem ser declaradas no nível do arquivo, em qualquer ordem relativa às suas chamadas, e também aninhadas dentro de outra função. Funções aninhadas não capturam variáveis locais mutáveis do escopo pai. O contexto permitido é uma constante `const`; quaisquer outros valores necessários devem ser passados explicitamente como parâmetros. Não se criam closures ou alocações implícitas por causa desse aninhamento.

**Status de implementação:** implementado. O compilador rejeita ciclos recursivos sem retorno explícito, aceita funções aninhadas e permite captura apenas de `const` visível; parâmetros e variáveis `val`/`var` do escopo pai precisam ser passados explicitamente. A captura de constantes é substituída estaticamente, sem closure em runtime. Tipos de retorno incompatíveis e mistura de retornos com e sem valor são erros.

## 2. Parâmetros tipados e modos de passagem

### Tipos obrigatórios e lista explícita

Cada parâmetro declara seu tipo na assinatura, no formato `nome: Tipo`; a inferência de tipos de retorno não se aplica aos parâmetros. Os parâmetros são separados por vírgula. Valores padrão e parâmetros variádicos são proibidos: cada argumento precisa aparecer explicitamente na chamada.

Um parâmetro intencionalmente não utilizado começa com `_`, por exemplo `_ignorado: i32`; esse nome suprime o warning de não uso.

```opal
fn somar(a: i32, b: i32): i32 {
    return a + b
}

fn registrar(_contexto: u32, codigo: u16): void {
    return
}
```

### Leitura padrão

`x: Tipo` passa o argumento para leitura e o parâmetro é imutável dentro da função, equivalente a um `val`. A implementação escolhe a ABI mais eficiente: pode passar tipos pequenos em registradores e usar referência somente para leitura para valores grandes. Essa escolha não pode mudar a semântica observável nem criar alocação oculta.

### Mutação explícita do argumento

`mut x: Tipo` declara que a função pode alterar o valor original do argumento. A chamada também precisa tornar isso visível, usando `mut` no argumento, por exemplo `incrementar(mut contador)`. Uma função `fn` pode aceitar um parâmetro `mut`: essa mutação é permitida por ser restrita ao argumento explicitamente autorizado, sem liberar acesso geral a estado externo.

Na mesma chamada, é proibido passar o mesmo valor como `mut` mais de uma vez, ou combiná-lo entre um argumento `mut` e outro argumento que o leia. Assim, a chamada não cria aliases conflitantes entre leitura e mutação.

```opal
fn incrementar(mut valor: i32): void {
    valor += 1
    return
}

fn! main(): u8 {
    var contador = 0
    incrementar(mut contador)
    return contador to u8
}
```

**Status de implementação:** implementado para os tipos atualmente disponíveis. Todos os parâmetros exigem tipo; `mut` na declaração e na chamada é verificado; somente uma variável local `var` pode ser passada como mutável. A análise rejeita mutação duplicada e qualquer leitura do mesmo local em outro argumento, inclusive em expressões e chamadas aninhadas. Argumentos são avaliados da esquerda para a direita. O conjunto atual de tipos não inclui agregados grandes, então ainda não há ABI de passagem por referência somente para leitura a exercitar; a decisão de ABI permanece interna ao backend.

## 3. Retorno, `void` e retorno antecipado

### Tipo de retorno e inferência

O tipo de retorno pode ser declarado após os parâmetros (`: Tipo`) ou inferido pelas expressões de `return`. Se todos os caminhos terminam sem `return` com expressão — inclusive uma função sem nenhum `return` — o retorno é `void`; o fechamento natural de `}` encerra essa função implicitamente. `return` sem expressão continua permitido para saída antecipada em funções `void`.

Funções com recursão direta ou mútua/indireta precisam declarar o tipo de retorno explicitamente, conforme o item 1. Todos os retornos com expressão da função devem ter exatamente o mesmo tipo. Não se pode misturar retorno com expressão e retorno vazio.

O backend deve devolver valores pela ABI mais eficiente do alvo, usando registradores ou o espaço de retorno fornecido pelo chamador conforme necessário, sem cópias evitáveis.

### Uso explícito dos resultados

Uma chamada que produz valor não pode descartar esse resultado silenciosamente: o compilador emite warning se a chamada aparecer como instrução sem que seu valor seja usado. Para descarte intencional, escreve-se `val _ = calcular()`. Chamadas cujo retorno é `void` não geram esse warning.

### Retorno antecipado e análise de fluxo

`return valor` e `return` podem aparecer em qualquer ponto válido da função, inclusive dentro de `if`, `loop`, `while` e `for`. Ao sair, os escopos ativos são encerrados em ordem LIFO. Recursos com destruição própria deverão seguir essa mesma ordem quando forem adicionados à linguagem.

Para uma função não-`void`, a análise estática precisa provar que todo caminho que chega ao final da função retornou um valor do tipo correto. Caminhos que divergem por um `loop` sem saída normal também satisfazem a exaustividade; um caminho que alcança `}` sem valor é erro de compilação. A mesma análise deve considerar ramos condicionais, `break`, `continue`, retornos antecipados e laços, sem supor que um laço dinâmico executa ao menos uma vez.

**Status de implementação:** inferência de `void`, retorno antecipado, exaustividade de funções não-`void` e warnings para chamadas não-`void` descartadas estão implementados e cobertos por testes. O IR representa retorno `void` explicitamente. A destruição LIFO de recursos com destrutores só poderá ser validada quando Opal tiver recursos com destruição própria; os escopos e saídas de fluxo já são representados na análise.

## 4. Chamadas de funções

A sintaxe de chamada é `nome_funcao(arg1, mut arg2)`. Os argumentos são avaliados estritamente da esquerda para a direita. Cada argumento precisa corresponder exatamente ao tipo e ao modo do parâmetro na mesma posição: um parâmetro de leitura recebe argumento de leitura; um parâmetro `mut` exige argumento marcado com `mut`. Não há conversões implícitas entre tipos.

A inferência contextual de literais abstratos continua valendo: um literal sem tipo pode assumir o tipo exigido pelo parâmetro. Isso não é conversão implícita de um valor já tipado; expressões com tipo definido precisam coincidir com o tipo do parâmetro.

**Status de implementação:** implementado. A análise verifica aridade, tipos exatos, modo `mut`, aliases e descarte explícito; o backend emite a avaliação de argumentos em ordem esquerda-direita. Os testes de integração verificam essa ordem por meio de argumentos que alteram a mesma variável em chamadas sucessivas, além do comportamento de parâmetros `mut`.

## 5. Recursão direta e indireta

Recursão direta e mútua/indireta são suportadas sem protótipos ou declarações antecipadas. As funções podem ser chamadas antes de suas definições, inclusive quando formam um ciclo. Toda função que participa desse ciclo precisa declarar explicitamente `: TipoRetorno`, conforme o item 1.

A regra de efeitos vale também através do ciclo: uma `fn` só pode chamar outra `fn`. Se qualquer chamada de uma função pura alcançar uma `fn!`, inclusive por um caminho indireto (`f` → `g` → `f`), o programa é inválido. Uma `fn!` pode chamar funções puras ou com efeitos.

Chamadas recursivas puras são permitidas durante a avaliação de `const`. A avaliação é determinística e compartilha entre chamadas um orçamento máximo de `1_000_000` de passos/profundidade do compilador; exceder o limite gera diagnóstico em compilação, sem travar o build.

Chamadas recursivas em posição de cauda, por exemplo `return f(n - 1, acumulado + n)`, são elegíveis à eliminação de chamada de cauda pelo backend, reduzindo a pressão de stack e mantendo o desempenho. A elegibilidade não muda a semântica da função.

```opal
fn fatorial(n: u32, acumulado: u64): u64 {
    if n == 0 {
        return acumulado
    } else {
        return fatorial(n - 1, acumulado * n to u64)
    }
}
```

**Status de implementação:** recursão direta e mútua funciona sem protótipos, e ciclos exigem retorno explícito. Chamadas `fn!` continuam proibidas em caminhos puros, inclusive no grafo recursivo. Recursão pura pode ser avaliada em `const` dentro do orçamento de 1.000.000 de passos. A otimização de cauda foi verificada com chamada recursiva profunda em build otimizado. O limite de avaliação constante é orçamento de trabalho; não promete profundidade de stack fixa para programas próximos ao limite.

### Exemplo integrado da etapa

Este exemplo combina as regras de retorno, recursão, parâmetros `mut`, avaliação constante, descarte explícito e efeitos. Ele é compilado e executado pela suíte de integração.

```opal
const LIMITE_FAT: u64 = 20

// Função pura com recursão direta: o retorno é explícito.
fn fatorial(n: u64): u64 {
    if n <= 1 {
        return 1
    }
    return n * fatorial(n - 1)
}

// Parâmetros mutáveis explícitos; o retorno i32 é inferido.
fn normalizar_e_somar(mut x: i32, mut y: i32) {
    if x < 0 {
        x = 0
    }
    if y < 0 {
        y = 0
    }
    return x + y
}

// Função com efeitos, retorno void inferido e retorno antecipado.
fn! processar_ciclo(ativo: bool) {
    if not ativo {
        return
    }
    val _ = fatorial(5) // descarte explícito
}

fn! main(): u8 {
    val fat_const = fatorial(LIMITE_FAT) // avaliação em tempo de compilação
    var a: i32 = -10
    var b: i32 = 25

    val soma = normalizar_e_somar(mut a, mut b)

    if soma > 0 and fat_const > 0 {
        processar_ciclo(true)
        return 0
    }

    return 1
}
```

## Objetivo desta etapa

Revisar e fortalecer o modelo de funções para melhorar desempenho, comportamento e semântica, preservando os princípios da Opal: previsibilidade, explicitude, produtividade e segurança. Cada decisão nova deve ser anotada aqui e depois ligada à implementação e a testes que comprovem o contrato.

**Status:** etapa implementada e verificada na suíte local. Os limites restantes são os dependentes de recursos futuros da linguagem, como ABI para agregados, destruição de valores com destrutores e execução dos runners remotos de macOS e arquiteturas bare-metal.
