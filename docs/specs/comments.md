# Comentários

**Status:** sintaxe de comentários definida para a primeira versão. Associação dos comentários de documentação a declarações e ferramentas de documentação permanecem em discussão.

## Comentário de linha

`//` inicia um comentário de linha. O lexer ignora o marcador e todo o conteúdo até o fim da linha.

## Comentário de bloco

`/*` inicia e `*/` termina um comentário de bloco. Comentários de bloco suportam aninhamento: cada `/*` interno aumenta a profundidade, e cada `*/` a reduz. O comentário termina quando o marcador correspondente ao bloco externo é encontrado.

Se o fim do arquivo chegar antes do fechamento do bloco externo, o lexer emite um erro localizado no comentário não terminado.

## Comentário de documentação

`///` inicia um comentário de documentação de linha. Ele é preservado pelo lexer como token próprio, com sua localização e o texto após o marcador. O parser atual reúne comentários `///` consecutivos e os associa à próxima declaração de função; o texto é mantido sem normalização no AST.

A forma de normalizar esse texto e a política para comentários de documentação sem declaração associada ainda podem ser ajustadas. Comentários de documentação não geram documentação nem alteram a execução do programa por conta própria.

## Ferramentas de documentação, autocomplete e LSP

Minha recomendação é preservar o texto e a localização de `///` desde já, mas adiar geradores de documentação e integração com LSP/autocomplete até existir uma representação estável de declarações no AST. Assim, essas ferramentas poderão consumir a mesma documentação sem duplicar o parser nem congelar prematuramente o formato das declarações.
