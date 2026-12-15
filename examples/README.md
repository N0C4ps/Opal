# Opal source examples

These `.op` examples use only syntax currently implemented by the compiler.

`orthogonality.op` is an integration proof: it combines inferred and explicit integer types, pure and effect-permitted calls, nested blocks, nested comments, documentation comments, and inferred `main`. Building and running it should exit with status `42`.

`primitive-types.op` builds functions using the initial primitive types and literals. Its `main` calls a zero-sized `void` function through a `void` parameter, then exits with status `42`.

`operators.op` covers arithmetic, shifts, bitwise operations, comparisons, and logical short-circuit syntax. Running it should exit with status `42`.

`variables.op` demonstrates delayed/initialized bindings, `val`, `var`, and compound assignment. `constants.op` demonstrates a module constant evaluated through a pure function; it should exit with status `42`.

`debug_output.op` demonstrates the hosted-only `debug_print` compiler intrinsic for development diagnostics. It prints a formatted line and exits with status `0`; the intrinsic is unavailable on bare-metal targets.

`debug_input.op` demonstrates the hosted-only `debug_read_i32()` compiler intrinsic. It reads one decimal `i32` token from standard input and echoes it; invalid or out-of-range input traps.

`conversions.op` demonstrates safe widening, modular wrap, numeric saturation, bit reinterpretation, and float NaN saturation.

`conditionals.op` demonstrates `if`/`else if`/`else` as both a statement and an expression, with explicit `give` results. It prints `Passed with grade B` and exits with status `0`.

`conditional_effects.op` demonstrates top-to-bottom condition evaluation with observable `fn!` effects. It prints checks for stages 1 and 2, then the selected branch, and exits with status `0`.

`tuples.op` demonstrates tuple types, `.N` access, destructuring, swaps, `mut` elements, constant tuples and equality. It prints the number of passed checks and exits with status `5`.

`arrays.op` demonstrates fixed-size arrays: `[N]T`, `repeat`, indexing, `.len`, `for` over elements, `mut` elements, nested arrays, constant arrays and equality. It prints the number of passed checks and exits with status `5`.

`slices.op` demonstrates slices: `[]T` and `mut []T`, range slicing (`a..b`, `a..=b`, `..b`, `a..`), `.len`, `mut` slice parameters, returning a slice of a slice parameter and slices of constants. It prints the number of passed checks and exits with status `5`.

`views.op` demonstrates views: `view T` and `mut view T`, creating them with `view place`, reading and writing through `.*`, `mut view` parameters and returning a view derived from a `mut` parameter and handing a view over with `move`. It exits with status `4`.

`defer.op` demonstrates `defer`: deferred statements and blocks run in reverse order when the scope ends by falling through, `return`, `break` or `continue`. It exits with status `3`.

`recursion.op` shows a recursive function; recursion is guarded against stack overflow. It exits with status `21`.

`ffi.op` calls C through `extern "C" fn!`, passing a slice as `s.ptr` and `s.len`. It prints `hi` and exits with status `10`.

`uart.op` writes to the PL011 UART of the QEMU virt board through `mmio` registers. It is for `--target=aarch64-qemu-virt`, so the test suite only checks it.

`ports.op` reads the CMOS "battery good" register through the x86 I/O ports (`arch.x86.port_in` and `arch.x86.port_out`). It is for `--target=x86-qemu-multiboot`, so the test suite only checks it.

`regions.op` demonstrates `Region`: `new_region`, `alloc`, `alloc_slice`, `in reg` on a returned slice and `free_region(move reg)`. It exits with status `3`.

`loops.op` demonstrates descending ranges, labels, `continue`, loop expressions, and `break give`. It prints the sum and exits with status `42`.

`function_reinforcement.op` demonstrates typed parameters, direct recursion evaluated by `const`, explicit mutable arguments, inferred returns, explicit result discard, and early return. It exits with status `0`.

```sh
dune exec opc -- check examples/hello.op
dune exec opc -- check examples/orthogonality.op
dune exec opc -- run examples/orthogonality.op
dune exec opc -- check examples/primitive-types.op
dune exec opc -- run examples/primitive-types.op
dune exec opc -- check examples/operators.op
dune exec opc -- run examples/operators.op
dune exec opc -- check examples/variables.op
dune exec opc -- run examples/variables.op
dune exec opc -- check examples/constants.op
dune exec opc -- run examples/constants.op
dune exec opc -- run examples/debug_output.op
printf '42\n' | dune exec opc -- run examples/debug_input.op
dune exec opc -- run examples/conversions.op
dune exec opc -- check examples/conditionals.op
dune exec opc -- run examples/conditionals.op
dune exec opc -- check examples/conditional_effects.op
dune exec opc -- run examples/conditional_effects.op
dune exec opc -- check examples/loops.op
dune exec opc -- run examples/loops.op
dune exec opc -- check examples/tuples.op
dune exec opc -- run examples/tuples.op
dune exec opc -- check examples/arrays.op
dune exec opc -- run examples/arrays.op
dune exec opc -- check examples/slices.op
dune exec opc -- run examples/slices.op
dune exec opc -- check examples/views.op
dune exec opc -- run examples/views.op
dune exec opc -- check examples/defer.op
dune exec opc -- run examples/defer.op
dune exec opc -- run examples/recursion.op
dune exec opc -- run examples/regions.op
dune exec opc -- run --target x86-qemu-multiboot examples/ports.op
dune exec opc -- run examples/ffi.op
dune exec opc -- run --target aarch64-qemu-virt examples/uart.op
dune exec opc -- check examples/function_reinforcement.op
dune exec opc -- run examples/function_reinforcement.op
dune exec opc -- emit-llvm examples/exit_code.op
dune exec opc -- build -o /tmp/opal-exit-code examples/exit_code.op
dune exec opc -- run examples/exit_code.op
dune exec opc -- build --target riscv64-qemu-virt -o /tmp/opal-riscv.elf examples/exit_code.op
dune exec opc -- run --target riscv64-qemu-virt examples/exit_code.op
dune exec opc -- run --target riscv32-qemu-virt examples/exit_code.op
dune exec opc -- run --target armv7-qemu-virt examples/exit_code.op
dune exec opc -- run --target aarch64-qemu-virt examples/exit_code.op
```

`exit_code.op` returns `42`; therefore `opc run` itself exits with status 42.
