# Opal source examples

These `.op` examples use only syntax currently implemented by the compiler.

```sh
dune exec opc -- check examples/hello.op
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
