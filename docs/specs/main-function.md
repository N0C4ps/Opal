# Função `main` e efeitos

**Status:** a sintaxe e o contrato de retorno de `main` estão definidos para o recorte atual. A primeira lista de parâmetros é vazia. Há adaptadores hospedados e seis perfis bare metal no QEMU (x86, x86-64 UEFI, RISC-V 32/64, ARMv7 e AArch64); cada perfil é específico do seu alvo.

## Decisões já explicadas

### `fn`: função pura

Uma função declarada com `fn` só pode ler seus parâmetros e produzir um resultado. Ela não pode interagir com o mundo externo, incluindo arquivos, rede, tela ou variáveis globais. Se uma função `fn` tentar produzir efeitos colaterais ou fazer I/O, o compilador deve emitir um erro.

### `fn!`: permissão explícita para efeitos

Uma função declarada com `fn!` tem permissão explícita para interagir com o mundo externo e produzir efeitos colaterais ou fazer I/O. O marcador `!` torna essa permissão visível na declaração, com apenas um caractere adicional.

**Decisão:** `fn!` concede permissão geral para efeitos. A declaração não precisa enumerar categorias individuais de efeito.

### Sistema de efeitos

Opal terá um sistema de efeitos desde o início. A primeira versão pode ser básica, mas a arquitetura deve permitir que o sistema cresça sem ficar desorganizado ou depender de exceções ad hoc.

O objetivo desse modelo é tornar os efeitos explícitos e verificáveis pelo compilador, contribuindo para a segurança e a previsibilidade da linguagem.

## Relação com `main`

`main` é a função de entrada e usa `fn!`, com permissão geral para efeitos. Ela pode precisar interagir com o ambiente do processo, por exemplo para ler argumentos ou produzir saída.

`main` retorna `u8` e não recebe parâmetros na primeira versão. O contrato de entrada varia conforme o alvo.

## Tipos de função e `main`

### Sintaxe de retorno

Uma função pode declarar seu tipo de retorno com `:` seguido do tipo, depois dos parênteses. Se o tipo for omitido, o compilador tenta inferi-lo.

```opal
fn! main(): u8 {
    return 0
}
```

O `;` não faz parte da sintaxe da Opal; o exemplo termina a instrução de retorno sem ponto e vírgula.

### Inferência global

O compilador deve inferir tipos em todo o programa sempre que possível. `main` não é excluída nem recebe uma regra geral de inferência local só por ser especial.

O exemplo sem anotação explícita também deve funcionar:

```opal
fn! main() {
    return 0
}
```

Nesse caso, a inferência conclui `u8` para o retorno de `main`, de acordo com o contrato especial da função de entrada.

### Inteiros iniciais

A primeira etapa do sistema de tipos trata inteiros, com larguras de 8, 16, 32, 64 e 128 bits, assinados e sem sinal:

- `i8`, `i16`, `i32`, `i64`, `i128`, `isize`
- `u8`, `u16`, `u32`, `u64`, `u128`, `usize`

O conjunto de tipos primitivos também inclui `f32`, `f64`, `bool`, `char` e `void`; os contratos estão documentados nas specs de tipos primitivas.

As regras gerais de limites e overflow desses tipos estão em [integer-types.md](integer-types.md) e valem para o programa todo, não apenas para `main`.

### Tipo de retorno de `main`

**Decisão:** `main` retorna `u8`, cujo domínio é de 0 a 255. O objetivo é ter um contrato simples de código de saída, sem um estreitamento silencioso do valor retornado. O backend hospedado adapta esse retorno ao contrato da plataforma sem alterar o valor. Em bare metal, `main` retorna normalmente seu `u8` ao handler definido pelo alvo por meio de um runtime mínimo.

Há uma diferença de contrato entre alvos que precisamos preservar na implementação: no Linux/POSIX, o status observado por `wait`/`waitpid` contém os 8 bits menos significativos do status de saída; no Windows, `GetExitCodeProcess` devolve o status de término do processo por meio de um `DWORD`. Valores de `u8` entre 0 e 255 cabem em ambos, mas a ABI externa não é a mesma. O backend hospedado deve usar um adaptador de entrada que converta o `u8` de Opal para a ABI do alvo, sem mudar o valor.

Em bare metal não há um contrato universal de código de saída de processo: a execução começa pelo mecanismo de reset/entrada definido pelo alvo e pode não ter um sistema operacional que receba um status. A decisão da Opal é que o runtime mínimo do alvo chama `main`, recebe seu `u8` normalmente e o entrega a um handler definido pelo alvo. A forma desse handler é específica do alvo. A afirmação de comportamento idêntico entre Linux, Windows e bare metal não é garantida apenas escolhendo `u8`.

### Matriz inicial bare metal

Os seis perfis abaixo são implementados e executados pelo `opc run`; cada um tem seu próprio triple, startup, stack e handler:

| Perfil | Arquitetura/ABI | Mecanismo do handler no emulador |
| --- | --- | --- |
| `x86-qemu-multiboot` | x86 32-bit, i686 | QEMU `isa-debugcon` + `isa-debug-exit` |
| `x86_64-qemu-uefi` | x86-64 UEFI, PE/COFF | QEMU `isa-debugcon` + `isa-debug-exit` |
| `riscv32-qemu-virt` | RISC-V 32, `ilp32` | SiFive test finisher |
| `riscv64-qemu-virt` | RISC-V 64, `lp64` | SiFive test finisher |
| `armv7-qemu-virt` | ARMv7-A, A32 | ARM semihosting |
| `aarch64-qemu-virt` | AArch64, A64 | ARM semihosting |

Nos perfis RISC-V, `_start` prepara a pilha e chama o adaptador Opal; o handler entrega o status de sucesso e o `u8` ao SiFive test finisher da máquina QEMU `virt` (base `0x100000`), depois entra em `wfi`. [Implementação do dispositivo test finisher no QEMU](https://github.com/qemu/qemu/blob/master/hw/misc/sifive_test.c).

Nos perfis ARM, `_start` também prepara a pilha. O handler reporta o status por semihosting (`SYS_EXIT_EXTENDED`, operação `0x20`) usando o trap definido pela ABI A32 ou A64; QEMU `virt` é iniciado com semihosting habilitado. [Especificação oficial ARM semihosting](https://github.com/ARM-software/abi-aa/blob/main/semihosting/semihosting.rst) e [documentação do QEMU `virt`](https://www.qemu.org/docs/master/system/arm/virt.html).

No perfil x86 de 32 bits, QEMU carrega o ELF pelo protocolo Multiboot. O perfil x86-64 é uma aplicação EFI PE/COFF carregada pelo OVMF; o runtime chama o código Opal sob a ABI UEFI e usa os dispositivos de depuração do QEMU para devolver o `u8` ao teste.

Os startups também deixam o hardware pronto para o código gerado: o perfil x86 de 32 bits habilita SSE2 (`CR0.EM`, `CR0.MP`, `CR4.OSFXSR`, `CR4.OSXMMEXCPT`) e o AArch64 habilita FP/SIMD em `CPACR_EL1`. Como não há compiler-rt em bare metal, cada programa recebe um runtime freestanding (`src/backend/runtime/opal_runtime.c`) com divisão inteira larga, aritmética e comparações de ponto flutuante em software, e conversões entre inteiros de 128 bits e floats. O teste `dune runtest` o compara com a aritmética do host.

`opc run` propaga o código de saída do QEMU. Esses perfis verificam combinações específicas de ISA, ABI e máquina virtual; eles não afirmam compatibilidade com qualquer placa física dessas famílias.

Referências sobre os contratos de alvo: [Linux `wait(2)`](https://man7.org/linux/man-pages/man2/wait.2.html), [Microsoft `GetExitCodeProcess`](https://learn.microsoft.com/en-us/windows/win32/api/processthreadsapi/nf-processthreadsapi-getexitcodeprocess) e [Arm bare-metal programming guide](https://developer.arm.com/community/arm-community-blogs/b/internet-of-things-blog/posts/a-bare-metal-programming-guide).

## Expansão futura do sistema de efeitos

`fn!` concede permissão geral para efeitos, conforme a decisão registrada. Conforme Opal ganhar operações de estado global, alocação, panics, aleatoriedade, relógio, concorrência e `unsafe`, cada operação será integrada ao sistema de efeitos e à análise estática. Essas extensões não são pré-requisitos para o contrato atual de `main`.

## Contrato implementado no recorte atual

O compilador exige `fn! main()` sem parâmetros e com retorno `u8`, inferido ou explícito. Funções puras não podem chamar funções `fn!`; funções `fn!` podem chamar funções puras ou `fn!`. Os adaptadores de entrada são específicos do alvo: os alvos hospedados convertem o retorno para a ABI do processo e o perfil `riscv64-qemu-virt` o entrega ao test finisher do emulador.

Novos alvos bare metal precisam definir seu próprio mecanismo de entrada e handler. O perfil QEMU não determina a ABI de outras máquinas.
