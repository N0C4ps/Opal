# Opal — visão e filosofia

> Documento inicial da linguagem Opal. Registra o que já foi definido e mantém explícito o que ainda precisa ser decidido.

## Nome

**Opal** vem da pedra opala.

## Propósito

Opal é concebida como uma linguagem de programação de propósito amplo. A intenção não é criar uma linguagem nichada, mas um projeto independente com ambição de alcançar popularidade e ser útil a diferentes tipos de projetos.

## Motivação

A linguagem nasce da vontade de corrigir muitos dos problemas percebidos em outras linguagens. A Opal é um projeto grande: sua filosofia, seus critérios e suas escolhas de design serão definidos ao longo do desenvolvimento, com cuidado para que formem um conjunto coerente.

## Princípios já estabelecidos

- **Propósito amplo:** a Opal não deve ser limitada a um nicho específico.
- **Melhorias como motivação:** corrigir problemas de outras linguagens é uma motivação central.
- **Projeto independente:** a Opal deve ser construída como um projeto próprio, com identidade e visão próprias.
- **Ambição de adoção:** existe a crença e a intenção de que projetos independentes como este possam se tornar populares.
- **Filosofia em evolução:** os critérios e as filosofias serão explicados e definidos progressivamente; decisões ainda não tomadas não devem ser tratadas como especificações.

## Critérios de design

Estes critérios orientam o desenho e a avaliação da linguagem. Uma solução deve ser julgada pelo conjunto deles, e não por um único aspecto isolado.

1. **Ortogonalidade:** os recursos devem combinar entre si de forma previsível, sem exceções bizarras. A linguagem deve ser uniforme, estável e previsível.
2. **Expressividade:** a linguagem deve permitir expressar ideias com clareza e ser extremamente legível.
3. **Consistência:** o código deve fazer o que parece óbvio ao ser lido. A linguagem não deve esconder ações implícitas perigosas.
4. **Produtividade:** escrever Opal deve ser fácil, rápido e agradável. O programador não deve brigar com erros do compilador nem precisar escrever código excessivamente verboso. Ao mesmo tempo, a linguagem não deve ser vaga: deve ser limpa, direta e poderosa.
5. **Explicitude equilibrada:** as ações do programa devem ser explícitas, sem sacrificar a legibilidade e a produtividade dos critérios anteriores. Explicitude não significa transformar Opal em uma linguagem excessivamente cerimonial como Ada.
6. **Padronização:** deve haver um jeito certo e consistente de escrever Opal, seguindo como referência a uniformidade valorizada em Go.
7. **Previsibilidade:** comportamento, desempenho e leitura do código devem ser previsíveis. Este critério complementa a uniformidade e a padronização.
8. **Alto desempenho:** a linguagem deve ser clara e semântica, e buscar otimização máxima.
9. **Segurança:** Opal deve eliminar vazamentos de memória, use-after-free, buffer overflows e ponteiros nulos, além de tratar ausência de valor. A estratégia ainda será descoberta. A preferência atual é não depender de garbage collector nem de ownership; Rust não deve ser tomado como molde para essa decisão.
10. **Abstração sem custo:** abstrações de alto nível devem evitar penalidades de memória ou processamento em tempo de execução.
11. **Compilador inteligente e robusto:** o compilador deve inferir tipos e contextos quando isso facilitar a vida do programador, sem perder robustez. A ideia é reduzir trabalho desnecessário e tornar a experiência mais fluida.
12. **Tipagem estática e forte:** todos os tipos devem ser conhecidos em tempo de compilação. Operações entre tipos diferentes não devem ser aceitas sem uma forma válida e explícita de compatibilização.
13. **Throughput e latência no máximo:** o código deve rodar próximo dos limites do silício. Otimizar a execução será uma prioridade contínua.

## Instruções para o desenvolvimento

1. **Rigor:** revisar com rigor e apontar todos os problemas encontrados, grandes e pequenos. A avaliação deve ser binária: “mais ou menos” ou “parcial” conta como errado, não como aprovado.
2. **Avançar por etapas:** começar usando uma linguagem existente e um backend pronto, como LLVM. Reescrever partes da Opal com a própria Opal poderá ser considerado no futuro.
3. **Provas com programas reais:** validar a linguagem criando programas e projetos de vários tipos. Quando essas provas revelarem algo que Opal não atende bem, melhorar a linguagem.
4. **Cuidado e persistência:** avaliar com cuidado para não deixar o sucesso ou a ambição subirem à cabeça. Não pular trabalho por ser longo ou trabalhoso; distinguir isso de uma decisão fundamentada em risco para o projeto.
5. **Testar sempre:** testar tudo o que for desenvolvido, com cuidado e consistência.

## Arquitetura e implementação do compilador

- **Linguagem de implementação inicial:** o compilador da Opal será escrito em OCaml.
- **Extensão de fonte:** arquivos de código Opal usam `.op`.
- **Implementação da linguagem em andamento:** as regras de função, retorno, tipos primitivos definidos e comentários estão sendo implementadas e provadas incrementalmente. Recursos ainda não especificados ou fora do recorte não devem ser tratados como suportados.
- **Arquitetura modular:** o projeto deve ter módulos com responsabilidades bem separadas, código limpo e organização que continue compreensível ao crescer. Não concentrar milhares de linhas em poucos arquivos monolíticos como `main.ml`, `parser.ml`, `lexer.ml`, `ast.ml`, `codegen.ml` ou `linker.ml`.
- **IR independente de backend:** a representação intermediária da Opal deve modelar os conceitos e a semântica da própria linguagem, sem envolver toda a IR em abstrações específicas do LLVM.
- **LLVM como backend inicial:** LLVM é compatível e será usado como backend inicial, por meio de uma camada de tradução entre a IR independente da Opal e LLVM. A arquitetura deve permitir considerar um backend próprio no futuro.
- **Sistema de efeitos:** Opal terá um sistema de efeitos desde o início. `fn` declara funções puras; `fn!` concede permissão geral e explícita para efeitos colaterais e I/O, sem enumerá-los na assinatura. As regras completas de propagação seguem em discussão em [docs/specs/main-function.md](docs/specs/main-function.md).
- **Overflow inteiro previsível:** valores inteiros cujo overflow possa ser determinado em compilação são erro, em qualquer lugar do programa. Wrap ou saturação só poderão ocorrer por uma operação explicitamente escolhida. As regras estão em [docs/specs/integer-types.md](docs/specs/integer-types.md).
- **Comentários:** `//` inicia comentário de linha, `/* ... */` é comentário de bloco aninhável e `///` é comentário de documentação preservado para ferramentas futuras. Veja [docs/specs/comments.md](docs/specs/comments.md).
- **Nomenclatura padronizada:** nomes de funções seguem `snake_case` conforme o padrão GEMlang. As regras e o guia semântico estão em [docs/specs/function-names.md](docs/specs/function-names.md).

## Referências para estudo

O desenvolvimento da Opal será informado pelo estudo aprofundado de outras linguagens e compiladores. As referências iniciais são:

- Clang
- rustc
- Mojo
- Zig
- Hylo
- Vale
- JAI — cuja linguagem não é pública; serão consideradas a documentação e as informações públicas disponíveis, incluindo materiais de lives.

Essas referências servem para aprender, comparar escolhas e entender problemas e soluções. Não implicam copiar suas decisões para a Opal. O estudo será feito conforme os temas surgirem durante o projeto, usando fontes públicas e materiais compartilhados pelo autor.

## Em aberto

Ainda serão definidos, a partir das ideias do autor:

- quais problemas concretos a Opal pretende resolver;
- para quem a linguagem será projetada e quais usos deve priorizar;
- seus princípios de sintaxe, tipos, segurança, desempenho e experiência de desenvolvimento;
- como equilibrar simplicidade, flexibilidade e poder;
- seus critérios para avaliar novas funcionalidades e mudanças.
- como alcançar segurança de memória sem garbage collector ou ownership;
- como garantir abstrações sem custo e desempenho próximo ao limite do silício;
- quais serão os detalhes práticos da inferência, do sistema de tipos e da padronização.

Esses tópicos são perguntas de trabalho, não decisões já tomadas.
