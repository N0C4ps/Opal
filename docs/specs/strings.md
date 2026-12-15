# Strings da Opal (`str`)

Complementa o [modelo de memória](memory-model.md). `str` é uma visão de texto UTF-8: não aloca, não tem dono e segue as mesmas regras de região de `[]u8`.

## 1. Tipo, layout e invariante

- `str` é um tipo de visão copiável (Copy) e imutável.
- Layout: o par `(ptr, len)` de duas palavras de máquina, igual a `[]u8`. Com `len == 0` o endereço é pendente, alinhado a 1 e não nulo.
- Invariante: todo `str` contém UTF-8 válido. Nunca aloca memória oculta e funciona em bare-metal e em `const`.
- Regiões: as mesmas de `[]u8`. Literais têm região `static`. Uma sub-string herda a região da origem. Uma função que devolve `str` alocado numa `Region` declara `in reg`: `fn! f(mut reg: Region): str in reg`.
- Por ser uma visão, `str` não pode ser alocado dentro de uma `Region` (`S0093`, como `view` e `[]T`).

## 2. Literais

- `"..."` fica em `.rodata` (região `static`) e é validado como UTF-8 na compilação.
  - Escapes: `\n`, `\r`, `\t`, `\\`, `\"`, `\0`, `\xHH` (só `0x00..=0x7F`, para manter o UTF-8) e `\u{XXXXXX}` (valor escalar Unicode válido). Outro escape é `S0103`.
- `"""..."""` é bruto: ignora a primeira quebra de linha depois de `"""`, mantém as quebras internas e não processa escapes.
- `debug_print("...")` continua tratando o primeiro argumento literal como formato, não como `str`.
- Concatenação estática: `const_str_concat(A, B)` com literais ou `const str` grava o texto já unido em `.rodata`, sem custo em execução.

## 3. Leitura, fatiamento e iteração

- `s.len` (`usize`, em bytes), `s.bytes` (`[]u8` somente leitura, sem cópia) e `s.ptr` (`raw_ptr u8`, para FFI), todas O(1). O texto não termina em NUL: com C, passe `s.ptr` e `s.len`.
- `s[i]` é erro (`S0105`): o byte é `s.bytes[i]` e o caractere exige iteração.
- Fatiamento `s[a..b]` e `s[a..=b]`: índices em bytes. Em execução, fora dos limites ou fora de uma fronteira de caractere UTF-8 é trap, então toda fatia continua sendo `str` válido.
- `for c in s { }` entrega cada `char` (valor escalar Unicode) sem alocar. `for b in s.bytes { }` entrega cada `u8`.
- `==`, `!=`, `<`, `<=`, `>` e `>=` comparam byte a byte, que é a ordem dos valores escalares Unicode.

## 4. Construção em execução

- `str_concat(mut reg, a, b): str in reg` aloca `a.len + b.len` bytes em `reg` e copia sem revalidar. Exige `fn!`.
- Edição de texto acontece num buffer `mut []u8` antes de virar `str`. A conversão `buf[0..n] try to str` valida o UTF-8 e depende do sistema de erros, que ainda não existe: fica para depois dele.

## 5. Exemplo

```opal
const PREFIXO: str = "Opal v"
const VERSAO: str = "1.0"
const BANNER: str = const_str_concat(PREFIXO, VERSAO)

fn primeira_letra_maiuscula(nome: str): bool {
    if nome.len == 0 {
        return false
    }
    val b = nome.bytes[0]
    return b >= 65 and b <= 90
}

fn! montar_saudacao(mut reg: Region, nome: str): str in reg {
    return str_concat(mut reg, BANNER, nome)
}

fn! main(): u8 {
    var reg = new_region()
    defer free_region(move reg)

    val nome = "Carlos"
    val msg = montar_saudacao(mut reg, nome)

    if primeira_letra_maiuscula(nome) and msg.len > BANNER.len {
        return 0
    }
    return 1
}
```

## 6. Dúvidas

- `try to str` (bytes para `str`) depende do sistema de erros. Até lá não existe forma de construir um `str` a partir de bytes arbitrários, só literais, fatias e `str_concat`.
- `s.ptr` não é uma string C (sem NUL final). Para APIs que exigem `char *` terminada em NUL, falta uma conversão explícita.
- `debug_print` só imprime números: falta um furo `{}` que aceite `str`.
- `const_str_concat` fica restrita a literais e `const str`; fatiar `str` em tempo de compilação não está especificado.
- `[]u8` e `str` não se convertem entre si, exceto `s.bytes`. Falta decidir se a volta (`[]u8` já validado) terá forma própria além do `try to`.

## Estado da implementação

Implementado, exceto `try to str` (depende do sistema de erros).

- Tipo `str` (`{ ptr, len }`, igual a `[]u8`), literais em `.rodata`, literal cru com três aspas, `const_str_concat`.
- `.len`, `.bytes`, `.ptr`; fatiamento por bytes com trap em limite ou fronteira UTF-8 inválida.
- `for c in s` (decodifica `char`) e `for b in s.bytes`; comparações lexicográficas por bytes.
- `str_concat(mut reg, a, b): str in reg`.
- Diagnósticos: S0103 (escape inválido), S0104 (UTF-8 inválido), S0105 (`s[i]`), S0106 (`const_str_concat` com operando não constante), S0073 (fatia `mut` de `str`), S0093 (`str` dentro de região).
- Testes: `examples/strings.op` (hosted e nos 6 alvos bare-metal), goldens S0073, S0093, S0103, S0105, S0106.
