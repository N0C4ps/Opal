# Plano de implementação da Opal v1

Este plano agrupa a primeira versão em cinco etapas. Cada etapa tem objetivos verificáveis e testes próprios; testes não ficam adiados para o fim.

## Escopo considerado para v1

- Funções puras (`fn`) e funções com permissão geral para efeitos (`fn!`).
- Declarações de função, parâmetros, tipo de retorno explícito ou inferido, blocos, escopos e `return`.
- Tipos inteiros fixos `i8`–`i128` e `u8`–`u128`, além de `isize`/`usize` por alvo.
- Tipos primitivos `f32`, `f64`, `bool`, `char` Unicode e `void`.
- Literais inteiros decimais, hexadecimais, binários e octais; literais float decimais/hexadecimais; escapes básicos e Unicode para `char`.
- `main` como função de entrada `fn!`, com retorno `u8`, explícito ou inferido.
- Código de saída no ambiente hospedado e entrega do retorno de `main` ao handler de alvo no bare metal.
- Comentários `//`, comentários de bloco aninháveis `/* ... */` e comentários de documentação `///`.
- Nomes ASCII e padrão GEMlang para nomenclatura, warnings de estilo e `opc --strict`.
- Backend LLVM inicial, IR independente de LLVM e geração/linkagem de executáveis nativos.

Módulos, sobrecarga, strings (incluindo raw strings), operações aritméticas gerais, arrays, memória dinâmica e ferramentas completas de documentação/LSP ficam fora deste recorte.

## Etapa 1 — Implementar o frontend já especificado

**Status:** lexer, parser e AST implementados para funções, chamadas, tipos primitivos, literais e comentários descritos nas specs correspondentes.

Usar as decisões registradas nas especificações como requisitos de implementação, sem reabrir a etapa para pedir que o autor as repita. Implementar lexer, parser e AST para declarações e chamadas de função, parâmetros, `main`, tipos de retorno, `return` sem ponto e vírgula e as regras de comentários já fornecidas. Preservar spans e comentários `///` no AST.

Se um detalhe puramente mecânico do parser exigir uma escolha não registrada, escolher a alternativa mais simples e coerente com os princípios da Opal e documentar a escolha junto da implementação. Só interromper para perguntar quando duas opções mudarem visivelmente o comportamento da linguagem.

**Testes de saída:** casos válidos e inválidos para cada construção descrita nas especificações existentes, comentários aninhados, spans e mensagens de diagnóstico estáveis.

## Etapa 2 — Escopos, tipos, inferência e efeitos

**Status:** análise semântica implementada para o recorte atual, incluindo inferência, efeitos, limites de inteiros, arredondamento de literais float, validação de escalares `char`, separação de `bool`, retornos `void` e largura `isize`/`usize` por alvo. O AST ainda não inclui declarações locais, então a análise de escopo cobre parâmetros e blocos aninhados.

Adicionar a tabela global de funções, unicidade de nomes e análise dos escopos locais. Resolver tipos conhecidos globalmente, validar argumentos e retornos, aplicar o contrato especial de `main`, rejeitar overflow comprovável em compilação e verificar a fronteira pura/efeituosa (`fn`/`fn!`). Emitir warnings de estilo e promovê-los a erros com `--strict`.

**Testes de saída:** matrizes de tipos e limites para inteiros, bases e separadores; literais floats e arredondamento; escapes e limites Unicode; combinações válidas/inválidas de `bool` e `void`; largura de `isize`/`usize` por alvo; inferência global, ciclos, nomes, escopos, retornos, efeitos e `--strict`.

## Etapa 3 — IR própria, LLVM e contratos de alvo

**Status:** IR independente tipada, lowering e verificação estrutural independente de backend implementados para os tipos primitivos atuais. A prova local compila e executa os perfis bare metal com funções de todas as famílias primitivas; o workflow GitHub Actions mantém jobs separados para Linux/Windows via Wine, macOS e os seis perfis QEMU. WebAssembly permanece fora do escopo.

Definir uma IR que modele as operações e os efeitos da Opal, sem usar tipos de LLVM na sua representação pública. Implementar AST → IR, verificação da IR e um backend LLVM substituível. Integrar o linker e gerar executáveis.

Separar a função Opal `main(): u8` da entrada exigida pelo alvo: Linux e Windows recebem adaptadores hospedados; cada perfil bare metal fornece entrada, pilha, linker script e handler mínimos.

**Testes de saída:** validar IR independentemente do backend, confirmar LLVM IR com as ferramentas LLVM, linkar programas nativos e executar a matriz de arquiteturas, verificando códigos de saída nos alvos hospedados e em cada perfil QEMU disponível.

## Etapa 4 — CLI `opc`, provas e documentação

**Status:** `check`, `emit-llvm`, `build` e `run` estão integrados ao pipeline. `dune runtest --force` executa os testes unitários e de CLI portáveis, incluindo códigos de saída, opções, extensão `.op`, diagnósticos localizados e `--strict`. O executável `test/compatibility_tests.exe` executa um perfil selecionado; GitHub Actions chama cada perfil em seu job de plataforma/arquitetura.

Consolidar a experiência de uso: `opc check`, emissão de LLVM, build, execução, `--strict`, seleção de cor e diagnósticos claros. Criar exemplos `.op` somente a partir da gramática aprovada e usá-los como provas da linguagem, incluindo casos que revelem lacunas na ergonomia.

**Testes de saída:** testes unitários por módulo, testes de integração do CLI, programas-exemplo compilados e executados, propagação de argumentos e códigos de saída, e um conjunto de regressões para cada erro corrigido.

## Etapa 5 — Provas de adoção e endurecimento

Usar a Opal em programas pequenos e variados, procurando casos em que a linguagem, o compilador ou a CLI dificultem o trabalho. Corrigir os problemas encontrados e ampliar a suíte de regressão. Estudar as referências listadas em `FILOSOFIA.md` conforme cada problema concreto aparecer.

**Testes de saída:** os programas de prova compilam e se comportam conforme as regras definidas; todos os problemas encontrados têm cobertura de regressão.

## Infraestrutura já iniciada

O projeto já tem módulos separados, um motor de diagnósticos com spans, notes e warnings, `--strict`, reconhecimento lexical de comentários, parser e análise semântica de funções, tipos inteiros, inferência global, efeitos, escopos de parâmetros e nomes. A AST tipada é convertida para uma IR própria antes de passar pelo backend LLVM.
