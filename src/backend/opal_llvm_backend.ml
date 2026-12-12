let llvm_type = function Opal_ir.Signed n | Opal_ir.Unsigned n -> "i" ^ string_of_int n
let symbol name = if name = "main" then "@opal_main" else "@opal.fn." ^ name
let llvm_name name = "%opal.arg." ^ name

let emit_for_target target (module_ : Opal_ir.module_) =
  match Opal_ir.verify module_ with
  | Error errors -> Error (String.concat "; " errors)
  | Ok () ->
    let out = Buffer.create 1024 in
    Buffer.add_string out "; Opal LLVM backend output\n";
    (match target with
     | Opal_target.Hosted -> ()
     | X86_qemu_multiboot -> Buffer.add_string out "target triple = \"i686-unknown-none-elf\"\n"
     | X86_64_qemu_uefi -> Buffer.add_string out "target triple = \"x86_64-pc-windows-msvc\"\n"
     | Riscv32_qemu_virt -> Buffer.add_string out "target triple = \"riscv32-unknown-none-elf\"\n"
     | Riscv64_qemu_virt -> Buffer.add_string out "target triple = \"riscv64-unknown-none-elf\"\n"
     | Armv7_qemu_virt -> Buffer.add_string out "target triple = \"armv7a-none-eabi\"\n"
     | Aarch64_qemu_virt -> Buffer.add_string out "target triple = \"aarch64-unknown-none-elf\"\n");
    let rec expressions buffer temp functions expression =
      let fresh () = let id = !temp in incr temp; "%opal.tmp." ^ string_of_int id in
      match expression with
      | Opal_ir.Integer_constant {negative;digits;typ;_} ->
          let value = (if negative then "-" else "") ^ digits in llvm_type typ ^ " " ^ value
      | Opal_ir.Parameter {name;typ;_} -> llvm_type typ ^ " " ^ llvm_name name
      | Opal_ir.Call {callee;arguments;typ;_} ->
          let args = List.map (expressions buffer temp functions) arguments |> String.concat ", " in
          let dst = fresh () in
          Buffer.add_string buffer (Printf.sprintf "  %s = call %s %s(%s)\n" dst (llvm_type typ) (symbol callee) args);
          llvm_type typ ^ " " ^ dst
    in
    List.iter (fun (fn : Opal_ir.function_) ->
      let params = fn.parameters |> List.map (fun p -> llvm_type p.Opal_ir.typ ^ " " ^ llvm_name p.name) |> String.concat ", " in
      Buffer.add_string out (Printf.sprintf "define %s %s(%s) {\nentry:\n" (llvm_type fn.result) (symbol fn.name) params);
      let terminated = ref false and temp = ref 0 in
      let rec statements items = match items with
        | _ when !terminated -> ()
        | [] -> ()
        | Opal_ir.Return (value, _) :: rest ->
            let value = expressions out temp module_ value in
            Buffer.add_string out ("  ret " ^ value ^ "\n"); terminated := true; statements rest
        | Opal_ir.Block (body, _) :: rest -> statements body; statements rest
      in
      statements fn.body;
      if not !terminated then Buffer.add_string out ("  unreachable\n");
      Buffer.add_string out "}\n\n") module_;
    (match target with
     | Opal_target.Hosted ->
         Buffer.add_string out "define i32 @main() {\nentry:\n  %opal.exit = call i8 @opal_main()\n  %opal.exit.wide = zext i8 %opal.exit to i32\n  ret i32 %opal.exit.wide\n}\n"
     | X86_qemu_multiboot | X86_64_qemu_uefi ->
         Buffer.add_string out "declare void @opal_target_exit(i8) noreturn\n\ndefine void @opal_entry() noreturn {\nentry:\n  %opal.exit = call i8 @opal_main()\n  call void @opal_target_exit(i8 %opal.exit)\n  unreachable\n}\n"
     | Riscv32_qemu_virt | Riscv64_qemu_virt ->
         Buffer.add_string out "define void @opal_entry() noreturn {\nentry:\n  %opal.exit = call i8 @opal_main()\n  call void @opal_target_exit(i8 %opal.exit)\n  unreachable\n}\n\ndefine void @opal_target_exit(i8 %opal.code) noreturn {\nentry:\n  %opal.code.wide = zext i8 %opal.code to i32\n  %opal.code.shifted = shl i32 %opal.code.wide, 16\n  %opal.finish.value = or i32 %opal.code.shifted, 21845\n  store volatile i32 %opal.finish.value, ptr inttoptr (i64 1048576 to ptr), align 4\n  br label %opal.halt\nopal.halt:\n  call void asm sideeffect \"wfi\", \"~{memory}\"()\n  br label %opal.halt\n}\n"
     | Armv7_qemu_virt | Aarch64_qemu_virt ->
         Buffer.add_string out "declare void @opal_target_exit(i8) noreturn\n\ndefine void @opal_entry() noreturn {\nentry:\n  %opal.exit = call i8 @opal_main()\n  call void @opal_target_exit(i8 %opal.exit)\n  unreachable\n}\n");
    Ok (Buffer.contents out)

let emit module_ = emit_for_target Opal_target.Hosted module_

let backend_for target = {Opal_backend.name="llvm-" ^ Opal_target.to_string target;
  emit=(fun module_ -> match emit_for_target target module_ with Ok text -> Ok (Opal_backend.Llvm_ir text) | Error message -> Error message)}
let backend = backend_for Opal_target.Hosted
