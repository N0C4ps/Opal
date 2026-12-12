# Funções — sintaxe da primeira etapa

Este documento descreve o recorte de funções implementado no frontend. A etapa semântica agora verifica tipos, inferência, efeitos, nomes duplicados e o contrato de `main`.

## Declarações

Uma função pode ser pura (`fn`) ou permitir efeitos (`fn!`). Parâmetros podem ter tipo inteiro explícito após `:` ou ficar sem anotação para a inferência global. O retorno também pode ser anotado depois de `)` com `:`; se omitido, será inferido.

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

O corpo usa `{ ... }`. Blocos podem ser aninhados e são preservados como escopos no AST. Nesta etapa, as instruções aceitas são `return` e blocos aninhados; declarações locais e outras expressões ficam para implementação posterior.

## Valores de retorno aceitos pelo parser inicial

O recorte atual aceita:

- literal inteiro decimal, inclusive negativo;
- referência a um parâmetro;
- chamada de função com argumentos separados por vírgulas.

Aritmética não faz parte desta etapa.

## Tipos nos parâmetros e retornos

O parser reconhece `i8`, `i16`, `i32`, `i64`, `i128`, `u8`, `u16`, `u32`, `u64` e `u128`. A análise semântica verifica compatibilidade exata, inferência global e limites para valores inteiros conhecidos durante a compilação. Literais sem restrição usam `i32` como tipo padrão quando couber; a regra completa está em [integer-types.md](integer-types.md).
