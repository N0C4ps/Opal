# Tipos de ponto flutuante

**Status:** formatos, inferência, conversão de literais e operações aritméticas básicas em binary32/binary64 implementados. Conversões entre valores tipados ainda não estão implementadas; as regras iniciais de `to` estão em [type-conversions.md](type-conversions.md).

A sintaxe de pontos decimais, expoentes, separadores, hex floats e constantes NaN/infinito está descrita em [floating-literals.md](floating-literals.md).

## Tipos iniciais

Opal terá dois tipos binários de ponto flutuante na primeira etapa:

- `f32`: precisão simples, formato IEEE 754 binary32, com 32 bits. É adequado quando menor largura e throughput são importantes, como em gráficos, jogos e dados vetoriais.
- `f64`: precisão dupla, formato IEEE 754 binary64, com 64 bits. É o tipo padrão para cálculos gerais e científicos que precisam de mais precisão.

Como referência, `f32` representa cerca de 7 dígitos decimais significativos e `f64` cerca de 16. A quantidade efetiva de dígitos corretos depende dos valores e operações realizados.

## Inferência de literais

Literais decimais sem contexto inferem `f64`. Quando um literal decimal é usado em um contexto que exige `f32`, o literal pode ser representado diretamente como `f32`, sem primeiro ser tratado como um valor `f64` tipado.

Essa regra contextual para literais não implica conversão implícita entre expressões já tipadas. Misturar um valor `f32` com um `f64` deve exigir uma conversão explícita, cuja sintaxe e semântica serão especificadas junto com as conversões numéricas.

## Precisão decimal e cálculos financeiros

`f64` é comum em cálculos financeiros gerais, mas IEEE 754 binary64 não representa exatamente a maioria das frações decimais, como `0.1`. Portanto, `f64` não deve ser considerado suficiente para valores monetários que exigem aritmética decimal exata. Um tipo decimal ou uma representação inteira escalada poderá ser avaliado quando Opal definir esses usos.

## Tipos adiados

Recomendação atual: deixar `f16` e `f128` fora do conjunto inicial.

- `f16` tem precisão significativamente menor e suporte de operações nativas desigual entre processadores. Pode ser reconsiderado para armazenamento compacto, gráficos, aceleradores e SIMD, com regras claras de promoção e arredondamento.
- `f128` oferece maior precisão, mas aritmética nativa não está disponível na maioria dos alvos comuns e pode exigir rotinas de software. Pode ser reconsiderado quando houver uma necessidade concreta de precisão estendida.

Essa recomendação evita prometer custo uniforme ou desempenho próximo ao hardware para formatos que podem ser emulados. A inclusão posterior deve especificar semântica e custo por alvo.

## Decisões pendentes antes da implementação

- Modos de arredondamento selecionáveis para operações futuras; literais atualmente arredondam para o mais próximo, empate para o par (roundTiesToEven).
- Comportamento e observabilidade de NaN, infinito, zero com sinal e valores subnormais.
- Contração automática em FMA é proibida: operações separadas mantêm arredondamentos IEEE separados. Uma operação explícita de FMA, se necessária, deverá ser especificada separadamente.
- Regras exatas de `to` para as combinações de tipos flutuantes e inteiros, inclusive quando uma conversão depende de prova sobre um valor constante; ver [type-conversions.md](type-conversions.md).
- Precisão exigida da avaliação de constantes em compilação e sua consistência com a execução.
- Relação entre `f32`/`f64` escalares e os futuros tipos/operações SIMD.

## Estado da implementação

O lexer/parser, a análise semântica, a AST tipada, a IR e o backend reconhecem literais decimais, hexadecimais, `f32`, `f64` e constantes tipadas NaN/infinito. A conversão de literais usa arredondamento IEEE roundTiesToEven e o backend emite constantes pelos bits exatos. Soma, subtração, multiplicação, divisão, negação e comparações são implementadas. O backend preserva operações separadas sem contração automática em FMA. Conversões entre valores tipados ainda estão adiadas.
