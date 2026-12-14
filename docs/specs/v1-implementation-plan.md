# Plano de implementação da Opal v1

Este plano agrupa a primeira versão em cinco etapas. Cada etapa tem objetivos verificáveis e testes próprios; testes não ficam adiados para o fim.

## Escopo considerado para v1

- Funções puras (`fn`) e funções com permissão geral para efeitos (`fn!`).
- Declarações de função, parâmetros, tipo de retorno explícito ou inferido, blocos, escopos e `return`.
- Tipos inteiros fixos `i8`–`i128` e `u8`–`u128`, além de `isize`/`usize` por alvo.
- Tipos primitivos `f32`, `f64`, `bool`, `char` Unicode e `void`, com expressões e operadores conforme [expressions-and-operators.md](expressions-and-operators.md).
- Literais inteiros decimais, hexadecimais, binários e octais; literais float decimais/hexadecimais; escapes básicos e Unicode para `char`.
- `main` como função de entrada `fn!`, com retorno `u8`, explícito ou inferido.
- Código de saída no ambiente hospedado e entrega do retorno de `main` ao handler de alvo no bare metal.
- Comentários `//`, comentários de bloco aninháveis `/* ... */` e comentários de documentação `///`.
- Nomes ASCII e padrão GEMlang para nomenclatura, warnings de estilo e `opc --strict`.
- Backend LLVM inicial, IR independente de LLVM e geração/linkagem de executáveis nativos.

Módulos, sobrecarga, strings (incluindo raw strings), arrays, memória dinâmica e ferramentas completas de documentação/LSP ficam fora deste recorte.

## Etapa 1 — Implementar o frontend já especificado

**Status:** lexer, parser e AST implementados para funções, chamadas, tipos primitivos, literais e comentários descritos nas specs correspondentes.

Usar as decisões registradas nas especificações como requisitos de implementação, sem reabrir a etapa para pedir que o autor as repita. Implementar lexer, parser e AST para declarações e chamadas de função, parâmetros, `main`, tipos de retorno, `return` sem ponto e vírgula e as regras de comentários já fornecidas. Preservar spans e comentários `///` no AST.

Se um detalhe puramente mecânico do parser exigir uma escolha não registrada, escolher a alternativa mais simples e coerente com os princípios da Opal e documentar a escolha junto da implementação. Só interromper para perguntar quando duas opções mudarem visivelmente o comportamento da linguagem.

**Testes de saída:** casos válidos e inválidos para cada construção descrita nas especificações existentes, comentários aninhados, spans e mensagens de diagnóstico estáveis.

## Etapa 2 — Escopos, tipos, inferência e efeitos

**Status:** análise semântica implementada para o recorte atual, incluindo inferência, efeitos, limites de inteiros, tipos primitivos, operadores, escopos locais, shadowing, inicialização definida em fluxo linear e warnings. `const` global/local e chamadas puras simples em inicializadores já são avaliados/inlined. A avaliação de `const` e o verificador da IR ainda têm lacunas registradas em `variables-and-constants.md`.

Adicionar a tabela global de funções, unicidade de nomes e análise dos escopos locais. Resolver tipos conhecidos globalmente, validar argumentos e retornos, aplicar o contrato especial de `main`, rejeitar overflow comprovável em compilação e verificar a fronteira pura/efeituosa (`fn`/`fn!`). Emitir warnings de estilo e promovê-los a erros com `--strict`.

**Testes de saída:** matrizes de tipos e limites para inteiros, bases e separadores; literais floats e arredondamento; escapes e limites Unicode; combinações válidas/inválidas de `bool` e `void`; largura de `isize`/`usize` por alvo; inferência global, ciclos, nomes, escopos, retornos, efeitos e `--strict`.

## Etapa 3 — IR própria, LLVM e contratos de alvo

**Status:** IR independente tipada, lowering e verificação estrutural implementados para tipos primitivos e operadores. LLVM já gera operações, comparações, shifts com resultado definido fora da largura e curto-circuito real. Checks de runtime são padrão, com `--no-runtime-checks` independente de `-O0`–`-O3`. `examples/operators.op` passou nos seis perfis bare metal, que agora levam um runtime freestanding (divisão larga, soft-float e conversões de 128 bits) verificado contra o host; os jobs da matriz GitHub Actions para Linux/Windows e macOS Intel/arm64 passaram. WebAssembly permanece fora do escopo.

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

## Etapas concluídas — Expressões, variáveis, constantes e condicionais

Expressões e operadores estão registrados em [expressions-and-operators.md](expressions-and-operators.md); variáveis e constantes, em [variables-and-constants.md](variables-and-constants.md); e condicionais, em [conditionals.md](conditionals.md). A sintaxe, a análise semântica, os warnings, a dobra de condições, a IR e a geração LLVM de condicionais foram implementadas e verificadas.

A sintaxe, as regras e o registro da implementação dos operadores estão em [expressions-and-operators.md](expressions-and-operators.md). A implementação foi dividida em quatro etapas incrementais, com regressões adicionadas em cada uma.

## Etapa concluída — Laços de repetição

A especificação e o registro da implementação de `loop`, `while` e `for`, incluindo rótulos, `break`, `continue`, `break give`, intervalos, divergência, efeitos e warnings, estão em [loops.md](loops.md). O frontend, a análise de fluxo, a IR própria, o backend LLVM e as regressões foram concluídos.

### 1. Lexer, parser e AST de expressões

Adicionar tokens e nós de AST para os operadores aritméticos, relacionais, lógicos e bit a bit. Implementar agrupamento por parênteses e a tabela fechada de precedência/associatividade. O parser deve rejeitar operadores proibidos (`+` unário, `++`, `--`), encadeamento relacional e misturas que exigem parênteses. Preservar spans para apontar o operador ou agrupamento inválido.

Chamada já existe na gramática. Índices `[]` e acesso a campo/método `.` permanecem reservados para etapas futuras, junto com arrays e tipos que os usem.

**Critério de saída:** testes de parse para cada operador isolado e combinações válidas; rejeições para todas as misturas sem parênteses, precedências incorretas e operandos ausentes; ASTs comprovam associatividade e agrupamento exatamente conforme a tabela.

### 2. Tipagem, inferência e avaliação em compilação

Expandir a AST tipada e a análise semântica com os contratos por operador: tipos idênticos nos operandos, matriz de comparação por tipo, booleanos estritos, restrições de shifts, negação válida e adaptações contextuais de literais. Diagnosticar comparações encadeadas, `%` em floats e operações entre tipos incompatíveis.

Adicionar avaliação de expressões constantes para rejeitar overflow inteiro conhecido, divisor constante zero e deslocamentos constantes fora da largura. Para floats, detectar divisão por qualquer expressão constante cujo valor seja zero. Emitir o warning cirúrgico de igualdade float apenas nos casos descritos na spec. A regra para constantes nomeadas será integrada à infraestrutura de constantes quando ela existir; a sintaxe de declaração de constantes ainda não faz parte do frontend.

**Critério de saída:** matriz de testes válidos/inválidos por tipo e operador; limites para cada largura até `i128`/`u128` e por alvo para `isize`/`usize`; casos de NaN e zeros com sinal; dobra de constantes; mensagens e spans estáveis; warnings exatos sem avisos nos casos excluídos.

### 3. IR independente e lowering

Estender a IR própria com operações aritméticas, comparações, operadores bit a bit, shifts e negação. Atualizar o verificador da IR para validar tipos e regras de largura sem depender de LLVM.

Representar curto-circuito como fluxo condicional na IR: `and` não avalia o lado direito quando o esquerdo é falso; `or` não avalia o lado direito quando o esquerdo é verdadeiro. A representação deve preservar avaliação da esquerda para a direita e permitir outros backends no futuro.

**Critério de saída:** testes diretos da IR, testes AST→IR para cada operador e testes estruturais demonstrando que o lado direito de `and`/`or` fica em um bloco condicional, sem execução antecipada.

### 4. LLVM, runtime checks, CLI e provas por alvo

Emitir LLVM para todos os operadores e preservar a semântica da Opal, incluindo predicados IEEE 754, comparação de `char` por escalar Unicode, complemento de dois, shifts determinísticos fora da largura em otimização máxima e curto-circuito real. Implementar falhas controladas em builds de depuração/verificação para overflow inteiro, divisão inteira por zero e shift de runtime fora da largura. Float em runtime permanece IEEE 754; divisor float provado zero é rejeitado antes do codegen.

Definir como a CLI seleciona builds com checks e builds de otimização máxima, sem confundir automaticamente otimização LLVM com a semântica de runtime. Integrar traps/falhas controladas aos alvos hospedados e bare-metal. Criar exemplos `.op` que retornem `bool` ou usem o código de saída de `main` para provar os resultados, sem depender de `if` ou impressão.

**Critério de saída:** `dune build @all`, `dune runtest --force`, execução de programas de prova e validação dos alvos Linux ELF, Windows PE/COFF via Wine, macOS e os seis perfis bare-metal no CI. Testes devem cobrir os dois modos de runtime, resultados de exit code, falhas controladas e casos de curto-circuito observáveis.
