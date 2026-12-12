let llvm_type target = function
  | Opal_ir.Signed n | Opal_ir.Unsigned n -> "i" ^ string_of_int n
  | Opal_ir.Isize -> "i" ^ string_of_int (Opal_target.pointer_bits target)
  | Opal_ir.Usize -> "i" ^ string_of_int (Opal_target.pointer_bits target)
  | Opal_ir.F32 -> "float" | Opal_ir.F64 -> "double" | Opal_ir.Bool -> "i1" | Opal_ir.Char -> "i32" | Opal_ir.Void -> "void"
let symbol name = if name = "main" then "@opal_main" else "@opal.fn." ^ name
let llvm_name name = "%opal.arg." ^ name

let float_constant typ spelling =
  if typ=Opal_ir.F32 then Opal_float.llvm_constant_f32 spelling else Opal_float.llvm_constant_f64 spelling

let emit_for_target target (module_ : Opal_ir.module_) =
  match Opal_ir.verify module_ with
  | Error errors -> Error (String.concat "; " errors)
  | Ok () ->
    let out = Buffer.create 1024 in
    Buffer.add_string out "; Opal LLVM backend output\n";
    (match target with
     | Opal_target.Hosted -> ()
     | X86_qemu_multiboot -> Buffer.add_string out "target triple = \"i686-unknown-none-elf\"\n"
     | X86_64_qemu_uefi -> Buffer.add_string out "target triple = \"x86_64-pc-windows-msvc\"\n@_fltused = global i32 0\n"
     | Riscv32_qemu_virt -> Buffer.add_string out "target triple = \"riscv32-unknown-none-elf\"\n"
     | Riscv64_qemu_virt -> Buffer.add_string out "target triple = \"riscv64-unknown-none-elf\"\n"
     | Armv7_qemu_virt -> Buffer.add_string out "target triple = \"armv7a-none-eabi\"\n"
     | Aarch64_qemu_virt -> Buffer.add_string out "target triple = \"aarch64-unknown-none-elf\"\n");
    let rec expressions buffer temp functions expression =
      let fresh () = let id = !temp in incr temp; "%opal.tmp." ^ string_of_int id in
      match expression with
      | Opal_ir.Integer_constant {negative;digits;typ;_} ->
          let value = (if negative then "-" else "") ^ digits in llvm_type target typ ^ " " ^ value
      | Opal_ir.Float_constant {spelling;typ;_} -> llvm_type target typ ^ " " ^ float_constant typ spelling
      | Opal_ir.Boolean_constant {value;_} -> "i1 " ^ (if value then "true" else "false")
      | Opal_ir.Character_constant {scalar;_} -> "i32 " ^ string_of_int scalar
      | Opal_ir.Unary_negate {operand;typ;_} ->
          let value=expressions buffer temp functions operand in
          let dst=fresh() in
          (match typ with
           | Opal_ir.F32|Opal_ir.F64 -> Buffer.add_string buffer (Printf.sprintf "  %s = fneg %s %s\n" dst (llvm_type target typ) (String.sub value (String.index value ' '+1) (String.length value-String.index value ' '-1)))
           | _ -> Buffer.add_string buffer (Printf.sprintf "  %s = sub %s 0, %s\n" dst (llvm_type target typ) (String.sub value (String.index value ' '+1) (String.length value-String.index value ' '-1))));
          llvm_type target typ ^ " " ^ dst
      | Opal_ir.Parameter {name;typ;_} -> if typ=Opal_ir.Void then "" else llvm_type target typ ^ " " ^ llvm_name name
      | Opal_ir.Call {callee;arguments;typ;_} ->
          let target_fn=List.find_opt(fun (fn:Opal_ir.function_)->fn.name=callee)functions in
          let args=List.mapi(fun i argument->
            let value=expressions buffer temp functions argument in
            let is_void=match target_fn with Some fn when i<List.length fn.parameters->(List.nth fn.parameters i).typ=Opal_ir.Void|_->false in
            if is_void then None else Some value)arguments |> List.filter_map Fun.id |> String.concat ", " in
          if typ=Opal_ir.Void then (Buffer.add_string buffer (Printf.sprintf "  call void %s(%s)\n" (symbol callee) args); "")
          else let dst = fresh () in
            Buffer.add_string buffer (Printf.sprintf "  %s = call %s %s(%s)\n" dst (llvm_type target typ) (symbol callee) args);
            llvm_type target typ ^ " " ^ dst
    in
    List.iter (fun (fn : Opal_ir.function_) ->
      let params = fn.parameters |> List.filter(fun p->p.Opal_ir.typ<>Opal_ir.Void) |> List.map (fun p -> llvm_type target p.Opal_ir.typ ^ " " ^ llvm_name p.name) |> String.concat ", " in
      Buffer.add_string out (Printf.sprintf "define %s %s(%s) {\nentry:\n" (llvm_type target fn.result) (symbol fn.name) params);
      let terminated = ref false and temp = ref 0 in
      let rec statements items = match items with
        | _ when !terminated -> ()
        | [] -> ()
        | Opal_ir.Return (value, _) :: rest ->
            (match value with None->Buffer.add_string out "  ret void\n"|Some value->let value=expressions out temp module_ value in Buffer.add_string out ("  ret " ^ value ^ "\n"));
            terminated := true; statements rest
        | Opal_ir.Expression (value,_) :: rest -> ignore(expressions out temp module_ value);statements rest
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
