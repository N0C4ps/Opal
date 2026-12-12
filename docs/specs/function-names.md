# Nomes de funções

**Status:** regras e guia oficial de nomenclatura; detalhes de diagnóstico do padrão ainda em discussão.

## Padrão GEMlang

O formato recomendado e padronizado para nomes de funções na Opal é `snake_case`. A nomenclatura de funções pertence ao padrão GEMlang, que poderá orientar também outras linguagens criadas no futuro.

Os nomes devem ser claros e previsíveis. A forma do nome ajuda o leitor a entender o papel da função antes de abrir sua implementação.

## Caracteres e forma dos identificadores

Um identificador de função é lexicalmente composto apenas por letras ASCII (`A-Z` e `a-z`), dígitos de `0` a `9` e sublinhados (`_`). O primeiro caractere lexicalmente permitido é uma letra ASCII ou `_`. O lexer aceita letras maiúsculas.

Para estar de acordo com o padrão `snake_case`, o nome:

- usa palavras em minúsculas, separadas por um único `_`;
- não começa nem termina com `_`;
- não contém sublinhados consecutivos (`__`).

Exemplos que seguem o padrão: `calcular_total`, `eh_vazio`, `tem_acesso`, `to_string`.

Maiúsculas, sublinhados no início ou no fim, e sublinhados consecutivos são aceitos pelo lexer, mas violam o padrão de nomenclatura. Esses desvios geram warnings, não erros de compilação por padrão. Caracteres fora do conjunto ASCII permitido não formam um identificador válido.

A CLI oferece `--strict`, que promove warnings a erros. Isso permite que times e sistemas de CI exijam conformidade estrita com o padrão.

## Semântica sugerida pelos nomes

O guia oficial recomenda nomes que comuniquem diretamente a intenção:

- **Ações e operações:** verbo no infinitivo seguido do objeto, como `calcular_total` ou `validar_entrada`.
- **Predicados e perguntas:** funções que retornam `bool` devem formular uma afirmação lógica direta. Prefixos recomendados: `is_`, `have_`, `eh_` e `tem_`, como `is_empty`, `have_access`, `eh_vazio` ou `tem_acesso`.
- **Transformações:** funções que convertem um valor em outro podem usar `to_`/`para_` ou `of_`/`de_`, como `to_string` ou `para_texto`.

Essas formas são orientação semântica para nomes claros; não são requisitos sobre a implementação da função nem regras de análise de tipos.

## Unicidade e sobrecarga

Opal não permite sobrecarga de funções. Não podem existir duas funções com o mesmo nome dentro do mesmo módulo, mesmo que tenham parâmetros ou tipos de retorno diferentes.

Como módulos ainda não existem, todos os nomes de função pertencem por enquanto ao mesmo espaço global de nomes do programa. Portanto, na etapa atual, nomes de funções precisam ser únicos no programa inteiro. Quando módulos forem introduzidos, dois módulos distintos poderão definir funções com o mesmo nome; a qualificação do módulo distinguirá essas funções. A regra contra sobrecarga continuará valendo dentro de cada módulo.

## Decisões fechadas

- Identificadores de função usam apenas ASCII.
- Letras maiúsculas são aceitas lexicalmente e geram warning por não seguirem `snake_case`.
- Desvios do padrão geram warnings por padrão; `--strict` os promove a erros.
