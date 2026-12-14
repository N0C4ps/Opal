type t =
  | Hosted
  | X86_qemu_multiboot
  | X86_64_qemu_uefi
  | Riscv32_qemu_virt
  | Riscv64_qemu_virt
  | Armv7_qemu_virt
  | Aarch64_qemu_virt

let of_string = function
  | "host" -> Ok Hosted
  | "x86-qemu-multiboot" -> Ok X86_qemu_multiboot
  | "x86_64-qemu-uefi" -> Ok X86_64_qemu_uefi
  | "riscv32-qemu-virt" -> Ok Riscv32_qemu_virt
  | "riscv64-qemu-virt" -> Ok Riscv64_qemu_virt
  | "armv7-qemu-virt" -> Ok Armv7_qemu_virt
  | "aarch64-qemu-virt" -> Ok Aarch64_qemu_virt
  | value ->
      Error
        ("unsupported target '" ^ value
       ^ "' (supported: host, x86-qemu-multiboot, x86_64-qemu-uefi, riscv32-qemu-virt, \
          riscv64-qemu-virt, armv7-qemu-virt, aarch64-qemu-virt)")

let to_string = function
  | Hosted -> "host"
  | X86_qemu_multiboot -> "x86-qemu-multiboot"
  | X86_64_qemu_uefi -> "x86_64-qemu-uefi"
  | Riscv32_qemu_virt -> "riscv32-qemu-virt"
  | Riscv64_qemu_virt -> "riscv64-qemu-virt"
  | Armv7_qemu_virt -> "armv7-qemu-virt"
  | Aarch64_qemu_virt -> "aarch64-qemu-virt"

let pointer_bits = function
  | X86_qemu_multiboot | Riscv32_qemu_virt | Armv7_qemu_virt -> 32
  | X86_64_qemu_uefi | Riscv64_qemu_virt | Aarch64_qemu_virt -> 64
  | Hosted -> Sys.word_size
