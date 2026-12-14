# I/O de depuração para manutenção

`debug_print` é um intrínseco temporário do compilador para inspecionar valores enquanto a linguagem e o compilador são desenvolvidos. Não faz parte da biblioteca padrão nem define a futura API de I/O da Opal.

```opal
fn! main() {
    val answer = 42
    debug_print("answer = {}, enabled = {}\n", answer, true)
    return 0
}
```

O intrínseco só pode ser chamado em funções `fn!` e só está disponível no alvo hospedado (`host`). Seu retorno é `void`. Em alvos bare metal, o compilador emite erro se o programa tentar usá-lo; esses alvos continuam sem uma interface de saída nesta etapa.

## Formato inicial

- `{}` insere o próximo argumento, na ordem.
- `{{` e `}}` escrevem chaves literais.
- O número de marcadores precisa corresponder ao número de argumentos.
- `%` no texto é literal e não inicia especificadores de formato de C.
- Strings aceitam as sequências de escape já definidas para escapes básicos, `\\xHH` e `\\u{...}`.
- Byte nulo é rejeitado no formato porque encerraria a string passada à libc antes do fim.
- Os valores aceitos são `i8` a `i64`, `u8` a `u64`, `isize`, `usize`, `f32`, `f64`, `bool` e `char`.
- Booleanos aparecem como `true` ou `false`. `char` aparece como seu valor escalar Unicode decimal; isso evita depender da codificação/localidade da libc.
- `i128`, `u128`, `void` e valores string não são formatáveis nesta primeira versão.

O intrínseco é impuro por definição: chamá-lo de uma função `fn` pura é erro de compilação. O compilador o baixa diretamente para o `printf` do runtime C do alvo hospedado; nenhum módulo de I/O da Opal é adicionado.

## Entrada temporária

`debug_read_i32()` lê um token decimal de `stdin` e devolve um `i32`. Ele existe para testar entrada dependente do usuário durante o desenvolvimento, sem definir a futura API de I/O da Opal:

```opal
fn! main() {
    debug_print("Digite um número: ")
    val answer = debug_read_i32()
    debug_print("Você digitou {}\n", answer)
    return 0
}
```

A leitura é um efeito: só pode ocorrer em `fn!` e apenas em alvos hospedados. O token precisa ser um inteiro decimal válido dentro do intervalo de `i32`; EOF, texto inválido e valores fora do intervalo causam uma falha controlada. A leitura usa o runtime C do alvo e não está disponível em bare metal.
