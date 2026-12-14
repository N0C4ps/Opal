# Opal

Opal is an independent, statically typed programming language project. The compiler infrastructure and CLI, `opc`, are implemented in OCaml. The current frontend parses functions, effects, primitive types, literals, expressions and operators, returns, parameter references, function calls, and comments. Semantic checks cover whole-program inference, parameter and nested-block scopes, effects, operator types, compile-time overflow and division checks, duplicate names, and GEMlang name warnings. The typed AST lowers to a backend-independent Opal IR, which the LLVM backend emits as native code through Clang. `opc` supports checking, LLVM emission, native builds, and execution.

The first-version implementation plan is in [docs/specs/v1-implementation-plan.md](docs/specs/v1-implementation-plan.md).

## Build and run

Build requirements: OCaml, Dune, and Clang with LLVM IR input support. Opal emits LLVM's textual IR with opaque pointers and saturating conversion intrinsics, so clang must be LLVM 17 or newer (Apple clang 16 or newer); `opc` says so when an older clang rejects its output. Formatting uses ocamlformat 0.28.1 (`dune fmt`), which the CI checks. Local bare-metal compatibility tests also need QEMU (including OVMF for x86-64 UEFI); the Linux CI job tests Windows PE/COFF with Wine and MinGW.

```sh
dune build
dune runtest
dune exec opc -- --help
```

`dune runtest --force` runs the portable unit and CLI tests. The GitHub Actions workflow runs the platform matrix in separate jobs: Linux ELF and Windows PE/COFF via Wine, macOS Mach-O, macOS Intel and Apple Silicon, and each bare-metal QEMU profile. To run one compatibility profile locally, build the project and use `dune exec test/compatibility_tests.exe -- PROFILE _build/default/src/opc.exe [TARGET_OR_ARCH]`. Profiles are `linux`, `macos`, `macos-arch` (`x86_64` or `arm64`), and `baremetal` (a target name). A selected profile fails if its required tools or firmware are missing.

```sh
dune exec opc -- check hello.op
```

The hosted target adapts Opal's `main(): u8` to the operating system's entry point without truncating the Opal exit code. Hosted coverage includes Linux ELF, Windows PE/COFF, and macOS Mach-O. The bare-metal matrix covers x86, x86-64 UEFI, RISC-V 32/64, and ARMv7/AArch64. Select a profile with `--target x86-qemu-multiboot`, `x86_64-qemu-uefi`, `riscv32-qemu-virt`, `riscv64-qemu-virt`, `armv7-qemu-virt`, or `aarch64-qemu-virt`. These are explicit emulator profiles, not generic ABIs for every board in those architecture families. The bare-metal targets have no compiler-rt, so `opc` compiles a small freestanding runtime (`src/backend/runtime/opal_runtime.c`) into every bare-metal program: integer division for wide types, soft-float arithmetic and comparisons, and 128-bit/float conversions. `dune runtest` checks it against the host's arithmetic. The 32-bit x86 profile uses the x87 FPU, so `f64` intermediate results there keep extended precision.

Integer runtime checks are enabled by default for overflow, integer division/remainder by zero, and oversized shifts. `--no-runtime-checks` removes traps; this is independent of `-O0` through `-O3`. Oversized shifts keep their specified deterministic result when checks are disabled.

## Compiler layout

Compiler source is grouped by responsibility under `src/`:

- `source/`: source locations and diagnostics
- `lexer/`: token definitions and lexical analysis
- `parser/`: AST definitions and parsing
- `semantic/`: name and type checks. `opal_semantic.ml` only sequences the phases; each phase is its own module over the shared `Opal_semantic_context` (declarations, constants, expressions, conditionals, loops, statements, functions, literals, operators, conversions, results, and the typed-program builder)
- `ir/`: backend-independent Opal IR, a generic IR walker, and AST lowering
- `backend/`: backend interface, the LLVM emitter (text layer, runtime text, arithmetic, conversions, debug intrinsics, control flow), and the native linker driver
- `pipeline/`: compiler orchestration
- `cli/`: `opc` command line

The generic IR does not expose LLVM types. A backend implements `Opal_backend.t`, whose `emit` function receives only the Opal IR. `Opal_compiler.emit_with` is the extension point for alternate backends.

## Errors and warnings

Diagnostics support errors and warnings, optional diagnostic codes, source spans, source excerpts with a caret, and follow-up notes. The CLI renders all diagnostics and reports error and warning totals. Color can be selected with `--color=auto`, `--color=always`, or `--color=never`; `--strict` promotes warnings to errors for teams and CI.

Compiler phases can create detailed messages with `Opal_diagnostic.error` or `Opal_diagnostic.warning`, providing `~span`, `~code`, and `~notes` when useful. Warnings do not make a compilation fail; errors do.

Comment syntax and the current handling of documentation comments are described in [docs/specs/comments.md](docs/specs/comments.md).

## Language syntax

The `.op` extension is established. The current function/return syntax slice, core semantic checks, IR lowering, LLVM emission and hosted native execution are implemented from the decisions recorded in `docs/specs`. See [examples/README.md](examples/README.md) for compilable source examples.

The current implementation of declarations, scopes and definite assignment is tracked in [variables-and-constants.md](docs/specs/variables-and-constants.md). The hosted-only temporary output intrinsic is documented in [debug-output.md](docs/specs/debug-output.md).

This is an infrastructure foundation, not a claim that the language design or memory-safety strategy is complete. Track the evolving design in [FILOSOFIA.md](FILOSOFIA.md).
