# Funções — sintaxe da primeira etapa

Este documento descreve o recorte de funções implementado no frontend. A etapa semântica agora verifica tipos, inferência, efeitos, nomes duplicados e o contrato de `main`.

## Declarações

Uma função pode ser pura (`fn`) ou permitir efeitos (`fn!`). Cada parâmetro exige tipo explícito e usa um dos modos `x: Tipo` (leitura imutável) ou `mut x: Tipo` (mutação explícita do argumento). O retorno pode ser anotado depois de `)` com `:`; se omitido, será inferido. Funções `: void` usam `return` sem expressão, e funções sem `return` com valor inferem `void`.

Chamadas que descartam um resultado não-`void` geram warning; use `val _ = chamada()` para declarar o descarte intencional. A análise verifica os caminhos de retorno de funções não-`void`. O sistema completo, incluindo recursão, funções aninhadas, aliases de parâmetros mutáveis e detalhes de fluxo, está em [function-reinforcement.md](function-reinforcement.md).

As funções e constantes de arquivo formam o escopo global do arquivo. Seus nomes podem ser usados antes da posição em que foram declarados; não é necessária declaração de protótipo. Regras de constantes e visibilidade: [variables-and-constants.md](variables-and-constants.md).

```opal
fn identidade(valor: u8): u8 {
    return valor
}

fn! main() {
    return 0
}
```

`main` infere retorno `u8`. Não se usa ponto e vírgula.

## Corpo e escopos

O corpo usa `{ ... }`. Blocos podem ser aninhados e são preservados como escopos no AST. As instruções aceitas são `return` com ou sem expressão (o retorno vazio exige `void`), chamadas a funções `void` e blocos aninhados; declarações locais ainda não estão implementadas. As decisões iniciais para constantes e o trabalho pendente de variáveis estão em [variables-and-constants.md](variables-and-constants.md).

`return` encerra incondicionalmente o fluxo da função. Qualquer instrução posterior, inclusive um bloco aninhado, é código inalcançável e deve gerar warning, promovido a erro com `--strict`; o backend não deve gerá-la no executável. A implementação atual ainda emite o erro `S0023` e será alinhada à regra de warning na etapa de condicionais, junto com a análise de ramos mortos.

## Valores de retorno aceitos pelo parser inicial

O recorte atual aceita:

- literais inteiros decimais, hexadecimais, binários e octais;
- literais decimais e hexadecimais de ponto flutuante;
- literais `true` e `false`;
- literais de caractere Unicode entre aspas simples, incluindo escapes válidos;
- referência a um parâmetro;
- chamada de função com argumentos separados por vírgulas.

Aritmética geral não faz parte desta etapa; a negação unária é aceita para literais numéricos e floats.

## Tipos nos parâmetros e retornos

O parser reconhece `i8`, `i16`, `i32`, `i64`, `i128`, `u8`, `u16`, `u32`, `u64`, `u128`, `isize`, `usize`, `f32`, `f64`, `bool`, `char` e `void`. A análise semântica verifica compatibilidade exata, inferência, largura do alvo, limites inteiros e escalares Unicode. Regras completas: [integer-types.md](integer-types.md), [floating-point.md](floating-point.md), [boolean.md](boolean.md), [characters.md](characters.md) e [unit-type.md](unit-type.md).
