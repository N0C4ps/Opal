# Condicionais

**Status:** sintaxe, semântica, warnings, poda em compilação, IR e backend implementados; suíte automatizada aprovada.

Esta especificação registra a sintaxe e a semântica inicial de `if`, `else if` e `else` na Opal. A condicional deve funcionar como instrução e como expressão, sem uma sintaxe ternária separada.

## Sintaxe

```opal
if condição {
    instruções
} else if outra_condição {
    instruções
} else {
    instruções
}
```

- Parênteses externos em torno da condição não são obrigatórios. `if x > 10 { ... }` é a forma normal.
- Parênteses são permitidos para agrupar subexpressões e cumprir as regras de clareza de [expressions-and-operators.md](expressions-and-operators.md).
- As chaves dos ramos são sempre obrigatórias. A forma sem chaves, inclusive em uma única linha, não faz parte da linguagem.
- O encadeamento usa `else if`; `elif` e `elsif` não são palavras da sintaxe.
- A condição deve ter tipo `bool`. Valores inteiros, como `if 1`, não são convertidos para booleanos.

```opal
if ativo and temperatura_celsius > 40 {
    ligar_alerta()
} else {
    manter_normal()
}
```

As regras que exigem parênteses em expressões mistas continuam valendo dentro das condições. Em particular, misturar `and` e `or` sem agrupamento explícito é erro de compilação.

## Condicional como instrução

Como instrução, `if` pode aparecer sem `else`; os ramos executam instruções e não precisam produzir um valor usado pelo código seguinte.

```opal
if temperatura_celsius > 40 {
    ligar_alerta()
} else {
    manter_normal()
}
```

Cada corpo é um bloco e, conforme a regra geral de escopos, cria seu próprio escopo léxico. A análise de atribuição definida deve considerar os caminhos dos ramos e combinar seus estados depois da condicional.

## Condicional como expressão

Uma condicional usada para produzir um valor precisa de `else`. Cada ramo que produz um valor usa `give expressao` para indicar explicitamente o resultado daquele ramo. `give` não encerra a função: essa continua sendo a função de `return`. O ramo `else` é obrigatório porque a expressão precisa produzir um resultado em todos os caminhos que continuam a execução.

```opal
val status = if temperatura_celsius > 40 {
    val alerta = true
    give 'A'
} else {
    give 'N'
}
```

Todos os ramos que continuam a execução e produzem valor — `if`, cada `else if` e `else` — devem usar `give` e resultar exatamente no mesmo tipo. Um ramo que termina com `return` é divergente: não precisa de `give` e não participa da unificação dos tipos, pois encerra a função em vez de produzir um valor para a expressão. `give` encerra o ramo; não pode haver instruções depois dele naquele bloco. Não há conversão implícita entre os tipos dos ramos; literais abstratos podem assumir um tipo exigido pelo contexto, de acordo com as regras gerais de inferência. `give` só é válido como resultado de um ramo de `if` usado como expressão; fora desse contexto é erro de compilação.

O operador ternário é banido. A mesma construção `if`/`else` cobre seleção de instruções e seleção de valor. Um resultado de `if` expressão não pode ser descartado; para efeitos sem valor, use um `if` como instrução. Uma expressão pode resultar em `void` se todos os ramos que continuam entregarem `void`.

## Efeitos e avaliação em ordem

Uma condicional não altera as permissões de efeito da função que a contém. Condições e corpos de `fn` continuam proibidos de chamar funções `fn!`; `fn!` pode chamar funções puras e impuras. `give` apenas entrega o valor do ramo e não encerra a função.

Em `if c1 { ... } else if c2 { ... } else { ... }`, as condições são avaliadas estritamente de cima para baixo. Cada condição posterior só é avaliada se as anteriores forem falsas; a primeira condição verdadeira seleciona seu ramo. O compilador não pode reordenar condições nem antecipar em runtime a chamada de uma condição `fn!`.

## Eliminação de ramos em compilação

Quando a condição de um ramo puder ser provada em compilação a partir de literais, `const` e chamadas puras `fn` com argumentos conhecidos, o compilador avalia essa condição durante a compilação e remove do código gerado o ramo que não pode ser executado. Uma função `fn!` nunca é executada pelo avaliador de constantes.

Em uma cadeia, a simplificação respeita a ordem de avaliação: um ramo só é descartado se sua condição for conhecida quando aquele ponto da cadeia puder ser alcançado. Uma condição runtime anterior permanece no fluxo; condições e ramos que comprovadamente ficaram inalcançáveis depois de um resultado verdadeiro conhecido podem ser removidos. A otimização não pode executar nem remover efeitos que seriam observáveis no caminho selecionado.

Todos os ramos escritos continuam sujeitos à resolução de nomes e à checagem de tipos, inclusive os que forem provados inalcançáveis. Para verificar pureza e dependências de `const`, porém, só contam os caminhos alcançáveis depois da dobra em compilação. Assim, uma chamada `fn!` ou leitura de valor runtime em um ramo comprovadamente morto não torna a função impura nem impede o cálculo de `const`; ela é verificada estaticamente e depois eliminada. Se a condição não puder ser provada em compilação, o ramo continua alcançável e suas chamadas/valores contam normalmente para as regras de efeitos e `const`.

Para inicializar um `const`, uma expressão condicional precisa ser totalmente avaliável em compilação. Sua condição e o ramo selecionado devem ser constantes ou computáveis por chamadas puras `fn`; a avaliação segue `give` e ramos divergentes conforme estas regras. Chamadas `fn!` não podem ser executadas para calcular o valor de um `const`.

## Fluxo e atribuição definida

A análise de atribuição definida deve modelar cada ramo como um caminho do CFG. Depois da junção, uma variável só pode ser lida se estiver inicializada em todos os caminhos que chegam ao ponto. Caminhos que terminam em `return` são divergentes e não chegam à junção; eles não podem tornar uma variável não inicializada em um caminho alcançável.

Por exemplo, atribuições exclusivas em todos os ramos que continuam satisfazem a inicialização definida:

```opal
val status: u8
if sucesso {
    status = 1
} else {
    status = 0
}
usar_status(status)
```

Se uma variável não for inicializada em algum caminho que continua depois do `if`, sua leitura posterior é erro de compilação. Em uma condicional expressão, cada caminho alcançável deve terminar com `give` de tipo compatível ou divergir com `return`.

## Warnings de código limpo

Os warnings abaixo complementam os erros semânticos. Um warning sozinho não impede a compilação; `--strict` promove todos a erros, conforme a regra geral da CLI.

1. **Código inalcançável (`W0003`).** Avisar sobre instruções após um `return` incondicional e sobre ramos que a análise prova que nunca serão escolhidos, como um `else` depois de uma condição constante verdadeira. Este warning é geral e também vale fora de condicionais. Substitui o antigo erro `S0023`.
2. **Condição booleana literal (`W0004`).** Avisar quando a condição for escrita diretamente como `true` ou `false`, porque ela não depende de dados. Não emitir este warning quando a condição for uma constante nomeada, como `MODO_DEBUG`, ainda que seu valor seja conhecido durante a compilação. A exceção vale só para este warning: se o valor da constante provar que um ramo é inalcançável, `W0003` continua sendo emitido.
3. **Condição duplicada ou sombreada (`W0005`).** Avisar quando uma condição `else if` repetir uma condição anterior da mesma cadeia, ou quando o compilador puder provar que ela é impossível após as condições anteriores falharem. O compilador só emite esse warning se a prova for segura; não tenta adivinhar equivalência lógica geral. Condições que chamam funções `fn!` não são consideradas duplicadas apenas por terem a mesma forma textual, pois cada chamada pode produzir efeitos e resultados diferentes.
4. **Ramos idênticos (`W0006`).** Avisar quando os corpos dos ramos `if` e `else` forem estruturalmente idênticos, desconsiderando apenas localizações do código. Não equiparar expressões diferentes por conjectura de equivalência semântica.
5. **Retorno booleano redundante (`W0007`).** Avisar para `if condição { return true } else { return false }`, sugerindo `return condição`; na forma inversa, sugerir `return not condição`. A condição continua sendo avaliada uma única vez.

Esses avisos não substituem a validação: condições precisam ser `bool`; regras de tipos, efeitos, operadores, `give` e divergência aplicam-se igualmente a todos os ramos, inclusive ramos que depois sejam provados inalcançáveis. Warnings de código inalcançável e eliminação estática são relacionados, mas distintos: o warning explica a situação ao autor; a eliminação retira do código gerado o ramo comprovadamente morto.

`give` elimina a ambiguidade entre o valor do ramo e o retorno da função. Como Opal não usa ponto e vírgula, a palavra-chave também deixa explícito onde termina o corpo de instruções do ramo e começa a produção do valor.

## Cobertura implementada e testada

- Nós distintos ou uma representação equivalente para a condicional como instrução e como expressão preservam spans de condições, ramos e chaves.
- Somente a condição escolhida é executada; condições `else if` são avaliadas em ordem até uma delas ser verdadeira ou chegar ao `else`.
- Testes executáveis com chamadas `fn!` comprovam a ordem observável; chamadas `fn!` nunca são executadas durante dobra em compilação.
- Testes de dobra com literais, constantes e chamadas puras `fn` verificam que apenas o ramo alcançável permanece no LLVM IR.
- Nomes e tipos continuam validados em todos os ramos; efeitos e dependências de `const` em ramos provados mortos são ignorados após a dobra.
- Provar que uma expressão condicional pode inicializar `const` somente quando a condição e o resultado selecionado forem computáveis em compilação.
- Os cinco warnings são testados em casos positivos e negativos; `--strict` promove warnings a erros e `S0023` foi substituído por `W0003`.
- Ramos integrados ao CFG da análise de atribuição definida, incluindo junções de estados e caminhos que retornam da função.
- Condições `bool`, presença do `else` em contexto de valor e igualdade exata dos tipos dos resultados são verificados.
- Testes de ramos divergentes com `return` comprovam que não exigem `give` nem alteram o tipo inferido pelos ramos que continuam.
- Cobrir `if` isolado, encadeamentos, `else` opcional em instruções, erro de condição não booleana, ausência de `else` em expressão, ramos com tipos incompatíveis, inferência contextual de literais, escopos locais e atribuições iniciais em caminhos alternativos.
- Testes hospedados provam a avaliação seletiva com `debug_print`; testes semânticos não dependem de saída em bare metal.

## Plano de implementação

Cada etapa adiciona regressões próprias; não deixamos a validação para o fim.

### 1. Gramática, AST e localizações — concluída

Adicionar `if`, `else if`, `else` e `give` ao parser e à AST. Preservar spans para condições, ramos, `give` e chaves. Cobrir blocos obrigatórios, condições sem parênteses externos, agrupamentos permitidos, encadeamento, `else` opcional em instrução e `else` obrigatório em expressão.

**Critério de saída:** testes de parser aceitam cada forma válida e rejeitam `give` fora de um ramo de `if` expressão, `if` expressão sem `else`, chaves ausentes e condições malformadas, com spans corretos.

### 2. Tipagem, efeitos e fluxo divergente — concluída

Validar condições `bool`, inferência bidirecional do valor do `if`, igualdade exata dos tipos entregues por `give` e posição terminal de `give`. Modelar `return` como caminho divergente que não exige valor de ramo. Aplicar regras `fn`/`fn!` a condições e corpos sem alterar a permissão do escopo externo. Todos os ramos escritos continuam passando por resolução de nomes e checagem de tipos.

**Critério de saída:** matriz de testes de tipos, inferência contextual, `give`, `return` divergente e chamadas puras/impuras em condições e ramos.

### 3. CFG e atribuição definida — concluída

Representar cada ramo como caminho próprio no CFG; unir apenas os caminhos que chegam à continuação. Validar leituras após atribuições em todos os caminhos não divergentes, inclusive inicialização exclusiva dentro de ramos. Migrar código após `return` de erro `S0023` para warning de código inalcançável.

**Critério de saída:** testes de atribuição em cada ramo, ramo ausente, `return` em um ou vários caminhos, leituras não inicializadas e warning localizado para cada instrução inalcançável.

### 4. Avaliação em compilação e poda de ramos — concluída

Dobrar condições que dependam apenas de literais, `const` e chamadas puras `fn` com argumentos conhecidos. Podar ramos mortos respeitando a ordem; nunca executar `fn!` em compilação. Avaliar condicionais dentro de `const` somente quando condição e valor selecionado forem computáveis. Após a dobra, verificar pureza e dependência de `const` apenas nos caminhos alcançáveis, mantendo resolução de nomes e tipos em todos os ramos.

**Critério de saída:** testes do avaliador para condições conhecidas/desconhecidas, cadeias `else if`, `const`, chamadas puras, efeitos em caminhos vivos/mortos e confirmação de que o efeito escolhido ocorre exatamente na ordem definida.

### 5. Warnings de código limpo — concluída

Implementar os cinco warnings desta especificação: código inalcançável, condição booleana literal (com exceção de `const` nomeada), condição duplicada/impossível, ramos estruturalmente idênticos e retorno booleano redundante. Usar provas conservadoras, spans e sugestões úteis; `--strict` promove cada warning a erro.

**Critério de saída:** testes positivos e negativos para cada warning, sem disparos em casos excluídos, além de cobertura de promoção `--strict` e substituição do comportamento antigo de `S0023`.

### 6. IR, LLVM e prova integrada — concluída

Adicionar fluxo condicional e valores de ramo à IR independente, atualizar o verificador e gerar branches/merges LLVM. Garantir que o código podado não chegue à IR final. Executar provas que observem a ordem via `debug_print` em alvos hospedados; verificar bare metal sem depender de saída. Atualizar exemplos e documentação.

**Verificação desta etapa:** `TMPDIR="$PWD/.manual_build/tmp" dune runtest --force` passou, incluindo testes semânticos, CLI, compilação e execução nativa. A matriz de compatibilidade de plataformas é executada na infraestrutura de CI correspondente.
