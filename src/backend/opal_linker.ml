let run argv =
  try
    let pid = Unix.create_process argv.(0) argv Unix.stdin Unix.stdout Unix.stderr in
    let _, status = Unix.waitpid [] pid in
    match status with
    | Unix.WEXITED n -> n
    | Unix.WSIGNALED n -> 128 + n
    | Unix.WSTOPPED n -> 128 + n
  with Unix.Unix_error (e, _, _) ->
    prerr_endline (Printf.sprintf "opc: cannot run %s: %s" argv.(0) (Unix.error_message e));
    127

let write_file path contents =
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> output_string oc contents)

type runner = Kernel | Debug_exit | Uefi

type target_profile = {
  clang_args : string list;
  startup : string;
  script : string option;
  link_args : string list;
  qemu : string;
  qemu_args : string list;
  runner : runner;
}

let riscv_startup =
  ".section .text.entry,\"ax\",@progbits\n\
   .globl _start\n\
   .type _start,@function\n\
   _start:\n\
  \  la sp, __opal_stack_top\n\
  \  call opal_entry\n\
   1: j 1b\n\
   .section .bss,\"aw\",@nobits\n\
   .align 4\n\
   __opal_stack:\n\
  \  .space 16384\n\
   __opal_stack_top:\n"

let riscv_linker_script =
  "ENTRY(_start)\n\
   SECTIONS {\n\
  \  . = 0x80000000;\n\
  \  .text : { KEEP(*(.text.entry)) *(.text .text.*) }\n\
  \  .rodata : { *(.rodata .rodata.*) }\n\
  \  .data : { *(.sdata .sdata.*) *(.data .data.*) }\n\
  \  .bss : { *(.sbss .sbss.*) *(.bss .bss.*) *(COMMON) }\n\
  \  /DISCARD/ : { *(.eh_frame .eh_frame.*) *(.comment) }\n\
   }\n"

let arm_linker_script =
  "ENTRY(_start)\n\
   SECTIONS {\n\
  \  . = 0x40000000;\n\
  \  .text : { KEEP(*(.text.entry)) *(.text .text.*) }\n\
  \  .rodata : { *(.rodata .rodata.*) }\n\
  \  .data : { *(.data .data.*) }\n\
  \  .bss : { *(.bss .bss.*) *(COMMON) }\n\
  \  /DISCARD/ : { *(.eh_frame .eh_frame.*) *(.comment) }\n\
   }\n"

let x86_linker_script =
  "ENTRY(_start)\n\
   SECTIONS {\n\
  \  . = 0x100000;\n\
  \  .multiboot : { KEEP(*(.multiboot)) }\n\
  \  .text : { KEEP(*(.text.entry)) *(.text .text.*) }\n\
  \  .rodata : { *(.rodata .rodata.*) }\n\
  \  .data : { *(.data .data.*) }\n\
  \  .bss : { *(.bss .bss.*) *(COMMON) }\n\
  \  /DISCARD/ : { *(.eh_frame .eh_frame.*) *(.comment) }\n\
   }\n"

let x86_startup =
  ".section .multiboot,\"a\"\n\
   .align 4\n\
   .long 0x1BADB002\n\
   .long 0x00000003\n\
   .long -(0x1BADB002 + 0x00000003)\n\
   .section .text.entry,\"ax\"\n\
   .code32\n\
   .globl _start\n\
   _start:\n\
  \  cli\n\
  \  mov %cr0, %eax\n\
  \  and $0xFFFFFFFB, %eax\n\
  \  or $2, %eax\n\
  \  mov %eax, %cr0\n\
  \  mov %cr4, %eax\n\
  \  or $0x600, %eax\n\
  \  mov %eax, %cr4\n\
  \  mov $opal_stack_top, %esp\n\
  \  call opal_entry\n\
   1: hlt\n\
  \  jmp 1b\n\
   .globl opal_target_exit\n\
   .type opal_target_exit,@function\n\
   opal_target_exit:\n\
  \  mov 4(%esp), %eax\n\
  \  outb %al, $0xe9\n\
  \  xor %eax, %eax\n\
  \  outl %eax, $0xf4\n\
   2: hlt\n\
  \  jmp 2b\n\
   .section .bss\n\
   .align 16\n\
   opal_stack: .space 16384\n\
   opal_stack_top:\n"

let x86_64_uefi_startup =
  ".text\n\
   .globl efi_main\n\
   efi_main:\n\
  \  subq $40, %rsp\n\
  \  call opal_entry\n\
   1: hlt\n\
  \  jmp 1b\n\
   .globl opal_target_exit\n\
   opal_target_exit:\n\
  \  movb %cl, %al\n\
  \  outb %al, $0xe9\n\
  \  xorl %eax, %eax\n\
  \  outl %eax, $0xf4\n\
   2: hlt\n\
  \  jmp 2b\n"

let armv7_startup =
  ".syntax unified\n\
   .arm\n\
   .section .text.entry,\"ax\"\n\
   .global _start\n\
   .type _start,%function\n\
   _start:\n\
  \  ldr sp, =__opal_stack_top\n\
  \  bl opal_entry\n\
   1: wfi\n\
  \  b 1b\n\
   .global opal_target_exit\n\
   .type opal_target_exit,%function\n\
   opal_target_exit:\n\
  \  and r2, r0, #255\n\
  \  ldr r1, =opal_exit_args\n\
  \  ldr r3, =0x20026\n\
  \  str r3, [r1]\n\
  \  str r2, [r1, #4]\n\
  \  mov r0, #0x20\n\
  \  svc #0x123456\n\
   2: wfi\n\
  \  b 2b\n\
   .section .data\n\
   .align 2\n\
   opal_exit_args:\n\
  \  .word 0\n\
  \  .word 0\n\
   .section .bss,\"aw\",%nobits\n\
   .align 4\n\
   __opal_stack:\n\
  \  .space 16384\n\
   __opal_stack_top:\n"

let aarch64_startup =
  ".section .text.entry,\"ax\"\n\
   .globl _start\n\
   .type _start,%function\n\
   _start:\n\
  \  mov x9, #0x300000\n\
  \  msr cpacr_el1, x9\n\
  \  isb\n\
  \  ldr x9, =__opal_stack_top\n\
  \  mov sp, x9\n\
  \  bl opal_entry\n\
   1: wfi\n\
  \  b 1b\n\
   .globl opal_target_exit\n\
   .type opal_target_exit,%function\n\
   opal_target_exit:\n\
  \  and w2, w0, #0xff\n\
  \  adr x1, opal_exit_args\n\
  \  movz x3, #0x0026\n\
  \  movk x3, #0x0002, lsl #16\n\
  \  str x3, [x1]\n\
  \  str x2, [x1, #8]\n\
  \  mov w0, #0x20\n\
  \  hlt #0xf000\n\
   2: wfi\n\
  \  b 2b\n\
   .section .data\n\
   .align 3\n\
   opal_exit_args:\n\
  \  .quad 0\n\
  \  .quad 0\n\
   .section .bss\n\
   .align 4\n\
   __opal_stack:\n\
  \  .space 16384\n\
   __opal_stack_top:\n"

let profile ?(runner = Kernel) ?(link_args = [ "-Wl,-e,_start"; "-Wl,--build-id=none" ])
    ?(script = None) ~clang_args ~startup ~qemu ~qemu_args () =
  { clang_args; startup; script; link_args; qemu; qemu_args; runner }

let target_profile = function
  | Opal_target.X86_qemu_multiboot ->
      Some
        (profile ~runner:Debug_exit ~script:(Some x86_linker_script)
           ~clang_args:
             [
               "--target=i686-unknown-none-elf";
               "-m32";
               "-march=i686";
               "-msse2";
               "-mfpmath=sse";
               "-nostdlib";
               "-fno-pic";
               "-fno-pie";
               "-fuse-ld=lld";
             ]
           ~link_args:[ "-Wl,-e,_start"; "-Wl,--build-id=none"; "-Wl,-no-pie" ]
           ~startup:x86_startup ~qemu:"qemu-system-i386"
           ~qemu_args:
             [
               "-machine";
               "pc";
               "-m";
               "128M";
               "-nographic";
               "-no-reboot";
               "-monitor";
               "none";
               "-serial";
               "none";
             ]
           ())
  | Opal_target.X86_64_qemu_uefi ->
      Some
        (profile ~runner:Uefi ~script:None
           ~clang_args:[ "--target=x86_64-pc-windows-msvc"; "-nostdlib"; "-fuse-ld=lld-link" ]
           ~link_args:
             [
               "-Wl,/subsystem:efi_application";
               "-Wl,/entry:efi_main";
               "-Wl,/nodefaultlib";
               "-Wl,/machine:x64";
             ]
           ~startup:x86_64_uefi_startup ~qemu:"qemu-system-x86_64" ~qemu_args:[] ())
  | Opal_target.Riscv32_qemu_virt ->
      Some
        (profile ~script:(Some riscv_linker_script)
           ~link_args:[ "-Wl,-e,_start"; "-Wl,--build-id=none"; "-Wl,--no-relax" ]
           ~clang_args:
             [
               "--target=riscv32-unknown-none-elf";
               "-march=rv32imac";
               "-mabi=ilp32";
               "-mcmodel=medany";
               "-nostdlib";
               "-fuse-ld=lld";
             ]
           ~startup:riscv_startup ~qemu:"qemu-system-riscv32"
           ~qemu_args:
             [
               "-machine";
               "virt";
               "-cpu";
               "rv32";
               "-m";
               "128M";
               "-bios";
               "none";
               "-nographic";
               "-no-reboot";
               "-monitor";
               "none";
               "-serial";
               "none";
             ]
           ())
  | Riscv64_qemu_virt ->
      Some
        (profile ~script:(Some riscv_linker_script)
           ~link_args:[ "-Wl,-e,_start"; "-Wl,--build-id=none"; "-Wl,--no-relax" ]
           ~clang_args:
             [
               "--target=riscv64-unknown-none-elf";
               "-march=rv64imac";
               "-mabi=lp64";
               "-mcmodel=medany";
               "-nostdlib";
               "-fuse-ld=lld";
             ]
           ~startup:riscv_startup ~qemu:"qemu-system-riscv64"
           ~qemu_args:
             [
               "-machine";
               "virt";
               "-cpu";
               "rv64";
               "-m";
               "128M";
               "-bios";
               "none";
               "-nographic";
               "-no-reboot";
               "-monitor";
               "none";
               "-serial";
               "none";
             ]
           ())
  | Opal_target.Armv7_qemu_virt ->
      Some
        (profile ~script:(Some arm_linker_script)
           ~clang_args:
             [
               "--target=armv7a-none-eabi";
               "-march=armv7-a";
               "-marm";
               "-mfloat-abi=soft";
               "-mno-unaligned-access";
               "-nostdlib";
               "-fuse-ld=lld";
             ]
           ~startup:armv7_startup ~qemu:"qemu-system-arm"
           ~qemu_args:
             [
               "-machine";
               "virt";
               "-cpu";
               "cortex-a15";
               "-m";
               "128M";
               "-nographic";
               "-no-reboot";
               "-monitor";
               "none";
               "-serial";
               "none";
               "-semihosting-config";
               "enable=on,target=native";
             ]
           ())
  | Opal_target.Aarch64_qemu_virt ->
      Some
        (profile ~script:(Some arm_linker_script)
           ~clang_args:
             [
               "--target=aarch64-none-elf";
               "-march=armv8-a";
               "-mstrict-align";
               "-nostdlib";
               "-fuse-ld=lld";
             ]
           ~startup:aarch64_startup ~qemu:"qemu-system-aarch64"
           ~qemu_args:
             [
               "-machine";
               "virt";
               "-cpu";
               "cortex-a57";
               "-m";
               "128M";
               "-nographic";
               "-no-reboot";
               "-monitor";
               "none";
               "-serial";
               "none";
               "-semihosting-config";
               "enable=on,target=native";
             ]
           ())
  | Opal_target.Hosted -> None

let link_llvm ?(target = Opal_target.Hosted) ~clang ~optimization ~output ir =
  let ll = Filename.temp_file "opal-" ".ll" in
  let extra_files =
    match target_profile target with
    | None -> []
    | Some profile -> (
        [
          Filename.temp_file "opal-start-" ".S";
          Filename.temp_file "opal-runtime-" ".c";
          Filename.temp_file "opal-runtime-" ".o";
        ]
        @
        match profile.script with
        | None -> []
        | Some _ -> [ Filename.temp_file "opal-link-" ".ld" ])
  in
  Fun.protect
    ~finally:(fun () ->
      List.iter (fun path -> try Sys.remove path with _ -> ()) (ll :: extra_files))
    (fun () ->
      let status =
        match (target_profile target, extra_files) with
        | None, [] ->
            write_file ll (Opal_clang.with_host_triple clang ir);
            run [| clang; "-x"; "ir"; ll; "-O" ^ string_of_int optimization; "-o"; output |]
        | Some profile, startup :: runtime_source :: runtime_object :: rest ->
            let win64 = target = Opal_target.X86_64_qemu_uefi
            and arm = target = Opal_target.Armv7_qemu_virt in
            write_file ll (ir ^ Opal_baremetal_runtime.wrappers ~win64 ~arm);
            write_file startup profile.startup;
            write_file runtime_source Opal_baremetal_runtime.c_source;
            let compiled =
              run
                (Array.of_list
                   (clang
                    :: List.filter
                         (fun argument -> not (String.starts_with ~prefix:"-fuse-ld" argument))
                         profile.clang_args
                   @ Opal_baremetal_runtime.c_flags
                   @ [ runtime_source; "-o"; runtime_object ]))
            in
            if compiled <> 0 then compiled
            else
              let script_args =
                match (profile.script, rest) with
                | Some contents, script :: _ ->
                    write_file script contents;
                    [ "-Wl,-T," ^ script ]
                | _ -> []
              in
              let arguments =
                profile.clang_args @ script_args @ profile.link_args
                @ [ ll; startup; runtime_object; "-O" ^ string_of_int optimization; "-o"; output ]
              in
              run (Array.of_list (clang :: arguments))
        | _ -> 2
      in
      if status <> 0 then Opal_clang.explain_failure clang;
      status)

let run_with_env argv key value =
  let env =
    Unix.environment () |> Array.to_list
    |> List.filter (fun item -> not (String.starts_with ~prefix:(key ^ "=") item))
  in
  let env = Array.of_list ((key ^ "=" ^ value) :: env) in
  try
    let pid = Unix.create_process_env argv.(0) argv env Unix.stdin Unix.stdout Unix.stderr in
    let _, status = Unix.waitpid [] pid in
    match status with
    | Unix.WEXITED n -> n
    | Unix.WSIGNALED n -> 128 + n
    | Unix.WSTOPPED n -> 128 + n
  with Unix.Unix_error (e, _, _) ->
    prerr_endline (Printf.sprintf "opc: cannot run %s: %s" argv.(0) (Unix.error_message e));
    127

let make_temp_dir prefix =
  let path = Filename.temp_file prefix "" in
  Sys.remove path;
  Unix.mkdir path 0o700;
  path

let rec remove_tree path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun child -> remove_tree (Filename.concat path child)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let exit_byte path fallback =
  try
    let ic = open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () -> Char.code (input_char ic))
  with _ -> fallback

let find_file environment candidates =
  let value = try Sys.getenv environment with Not_found -> "" in
  let candidates = (if value = "" then [] else [ value ]) @ candidates in
  match List.find_opt Sys.file_exists candidates with Some path -> Some path | None -> None

let run_profile ?qemu profile executable =
  let emulator = Option.value ~default:profile.qemu qemu in
  match profile.runner with
  | Kernel -> run (Array.of_list ((emulator :: profile.qemu_args) @ [ "-kernel"; executable ]))
  | Debug_exit ->
      let debug = Filename.temp_file "opal-debug-exit-" ".bin" in
      Fun.protect
        ~finally:(fun () -> try Sys.remove debug with _ -> ())
        (fun () ->
          let args =
            profile.qemu_args
            @ [
                "-debugcon";
                "file:" ^ debug;
                "-global";
                "isa-debugcon.iobase=0xe9";
                "-device";
                "isa-debug-exit,iobase=0xf4,iosize=0x04";
                "-kernel";
                executable;
              ]
          in
          let qemu_status = run (Array.of_list (emulator :: args)) in
          exit_byte debug (if qemu_status = 1 then 127 else qemu_status))
  | Uefi -> (
      let code =
        find_file "OPAL_OVMF_CODE"
          [
            "/usr/share/edk2/ovmf/OVMF_CODE.fd";
            "/usr/share/OVMF/OVMF_CODE.fd";
            "/usr/share/OVMF/OVMF_CODE_4M.fd";
            "/usr/share/qemu/OVMF_CODE.fd";
          ]
      in
      let vars =
        find_file "OPAL_OVMF_VARS"
          [
            "/usr/share/edk2/ovmf/OVMF_VARS.fd";
            "/usr/share/OVMF/OVMF_VARS.fd";
            "/usr/share/OVMF/OVMF_VARS_4M.fd";
            "/usr/share/qemu/OVMF_VARS.fd";
          ]
      in
      match (code, vars) with
      | Some code, Some vars ->
          let root = make_temp_dir "opal-uefi-" in
          Fun.protect
            ~finally:(fun () -> try remove_tree root with _ -> ())
            (fun () ->
              let boot = Filename.concat root "EFI/BOOT" in
              Unix.mkdir (Filename.concat root "EFI") 0o700;
              Unix.mkdir boot 0o700;
              write_file
                (Filename.concat boot "BOOTX64.EFI")
                (let ic = open_in_bin executable in
                 Fun.protect
                   ~finally:(fun () -> close_in_noerr ic)
                   (fun () -> really_input_string ic (in_channel_length ic)));
              let vars_copy = Filename.concat root "OVMF_VARS.fd" in
              write_file vars_copy
                (let ic = open_in_bin vars in
                 Fun.protect
                   ~finally:(fun () -> close_in_noerr ic)
                   (fun () -> really_input_string ic (in_channel_length ic)));
              let debug = Filename.concat root "exit-code.bin" in
              let args =
                [
                  "-machine";
                  "q35";
                  "-m";
                  "128M";
                  "-drive";
                  "if=pflash,format=raw,readonly=on,file=" ^ code;
                  "-drive";
                  "if=pflash,format=raw,file=" ^ vars_copy;
                  "-drive";
                  "format=raw,file=fat:rw:" ^ root;
                  "-nographic";
                  "-no-reboot";
                  "-monitor";
                  "none";
                  "-serial";
                  "none";
                  "-debugcon";
                  "file:" ^ debug;
                  "-global";
                  "isa-debugcon.iobase=0xe9";
                  "-device";
                  "isa-debug-exit,iobase=0xf4,iosize=0x04";
                ]
              in
              let qemu_status = run_with_env (Array.of_list (emulator :: args)) "TMPDIR" root in
              exit_byte debug (if qemu_status = 1 then 127 else qemu_status))
      | _ ->
          prerr_endline
            "opc: x86_64-qemu-uefi requires OVMF_CODE.fd and OVMF_VARS.fd (set \
             OPAL_OVMF_CODE/OPAL_OVMF_VARS to override paths)";
          127)

let run_target ?qemu target executable =
  match (target, target_profile target) with
  | Opal_target.Hosted, _ ->
      let path =
        if Filename.is_relative executable then Filename.concat "." executable else executable
      in
      run [| path |]
  | _, Some profile -> run_profile ?qemu profile executable
  | _, None -> 2
