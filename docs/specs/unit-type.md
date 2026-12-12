# Tipo unitário `void`

**Status:** semântica, representação, retorno sem expressão e chamadas como instruções implementados para o recorte atual.

## Semântica

`void` é um tipo real da Opal, não um marcador especial de “sem tipo de retorno”. Ele pode aparecer em assinaturas e, quando generics forem adicionados, em posições de tipo como qualquer outro tipo válido.

`void` é um tipo unitário: possui exatamente um valor possível. A sintaxe que nomeia esse valor ainda não foi escolhida. Uma função que não retorna dados pode declarar explicitamente o resultado:

```opal
fn! imprimir(): void {
    // efeitos de impressão serão definidos futuramente
    return
}
```

A assinatura continua tendo um tipo de retorno — `void` — embora não carregue dados de resultado.

`return` sem expressão produz o único valor de `void` e só é válido em funções cujo tipo de retorno é `void`. Funções com retorno de dados continuam exigindo `return` com uma expressão compatível. Uma função `void` não pode retornar uma expressão de valor.

## Representação e abstração sem custo

O valor de `void` tem tamanho semântico zero: ocupa 0 bytes como dado e não acrescenta armazenamento por valor em estruturas que o contenham. O compilador deve poder eliminar esse valor na IR e evitar trabalho de execução que exista apenas para carregá-lo, armazená-lo ou passá-lo.

O contrato é sobre a semântica e o armazenamento do valor, não uma promessa impossível de uso literalmente zero de CPU em toda ABI. Convenções de chamada, alinhamento ou requisitos de interoperabilidade podem exigir adaptação no limite do alvo, sem transformar `void` em um objeto Opal com payload.

Por exemplo, um futuro `Map<Chave, void>` não deve alocar um campo de valor para cada entrada. A estrutura ainda pode precisar de memória para chaves, controle, alinhamento e metadados próprios; a garantia é que o valor unitário não acrescenta bytes por entrada.

## Distinção de outras noções

- `void` é um tipo com exatamente um valor, não um tipo sem valores.
- Não é o `void` especial de C que só pode aparecer em certas posições de assinatura.
- Não significa ausência de tipo ou erro de inferência.
- Uma função `: void` não retorna dados, mas sua execução continua obedecendo ao fluxo normal e ao sistema de efeitos da função.

## Decisões de sintaxe pendentes

- Como chamadas `void` serão usadas como instruções e como isso se combina com a gramática de expressões.

Chamadas que retornam `void` podem ser usadas como instruções ou como argumento somente de um parâmetro que também tenha tipo `void`, representando o único valor unitário. Elas não podem ser usadas como operando ou como expressão de retorno; a função deve usar `return` sem expressão. Parâmetros `void` não ocupam espaço na ABI gerada.

## Estado da implementação

O sistema de tipos, a AST, a IR e o backend atuais incluem funções `void`, `return` sem expressão, chamadas como instruções e parâmetros `void` sem slot na ABI gerada. Layout em estruturas genéricas e armazenamento em variáveis dependem das etapas de generics e variáveis.
