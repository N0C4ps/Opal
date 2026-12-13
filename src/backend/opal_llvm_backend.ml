let llvm_type target = function
  | Opal_ir.Signed n | Opal_ir.Unsigned n -> "i" ^ string_of_int n
  | Opal_ir.Isize -> "i" ^ string_of_int (Opal_target.pointer_bits target)
  | Opal_ir.Usize -> "i" ^ string_of_int (Opal_target.pointer_bits target)
  | Opal_ir.F32 -> "float" | Opal_ir.F64 -> "double" | Opal_ir.Bool -> "i1" | Opal_ir.Char -> "i32" | Opal_ir.Void -> "void"
let symbol name = if name = "main" then "@opal_main" else "@opal.fn." ^ name
let llvm_name name = "%opal.arg." ^ name

let float_constant typ spelling =
  if typ=Opal_ir.F32 then Opal_float.llvm_constant_f32 spelling else Opal_float.llvm_constant_f64 spelling

let rec expression_has_debug = function
  |Opal_ir.Debug_print _->true
  |Opal_ir.Unary_negate{operand;_}|Opal_ir.Unary{operand;_}->expression_has_debug operand
  |Opal_ir.Binary{left;right;_}->expression_has_debug left||expression_has_debug right
  |Opal_ir.Call{arguments;_}->List.exists expression_has_debug arguments
  |_->false
let rec statement_has_debug = function
  |Opal_ir.Return(Some value,_)|Opal_ir.Expression(value,_)->expression_has_debug value
  |Opal_ir.Block(body,_)->List.exists statement_has_debug body
  |Opal_ir.Define_local{initial_value;_}->Option.fold ~none:false ~some:expression_has_debug initial_value
  |Opal_ir.Assign_local{value;_}->expression_has_debug value
  |_->false

let llvm_c_string text =
  let b=Buffer.create(String.length text*3) in
  String.iter(fun c->Buffer.add_string b (Printf.sprintf "\\%02X" (Char.code c)))text;
  Buffer.contents b

let emit_for_target ?(runtime_checks=true) target (module_ : Opal_ir.module_) =
  match Opal_ir.verify module_ with
  | Error errors -> Error (String.concat "; " errors)
  | Ok () when target<>Opal_target.Hosted && List.exists(fun fn->List.exists statement_has_debug fn.Opal_ir.body)module_ ->
      Error "debug_print is available only for hosted targets"
  | Ok () ->
    let out = Buffer.create 1024 in
    let debug_formats=Hashtbl.create 8 and debug_format_order=ref [] in
    let register_debug_format text=match Hashtbl.find_opt debug_formats text with
      |Some name->name
      |None->let name=Printf.sprintf "@.opal.debug.fmt.%d"(List.length !debug_format_order) in
          Hashtbl.add debug_formats text name;debug_format_order:=text::!debug_format_order;name in
    let c_format format arguments = match Opal_debug_format.parse format with
      |Error message->failwith message
      |Ok(pieces,_)->let b=Buffer.create(String.length format+16) and index=ref 0 in
          List.iter(function
            |Opal_debug_format.Text text->String.iter(fun c->if c='%' then Buffer.add_string b "%%" else Buffer.add_char b c)text
            |Opal_debug_format.Hole->
                let typ=Opal_ir.expression_type(List.nth arguments !index) in incr index;
                Buffer.add_string b (match typ with
                  |Opal_ir.Signed _|Opal_ir.Isize->"%lld"|Opal_ir.Unsigned _|Opal_ir.Usize->"%llu"
                  |Opal_ir.F32|Opal_ir.F64->"%g"|Opal_ir.Bool->"%s"|Opal_ir.Char->"%u"|_->failwith "unsupported debug_print argument type"))pieces;
          Buffer.contents b in
    let rec collect_debug_expr = function
      |Opal_ir.Debug_print{format;arguments;_}->let fmt=c_format format arguments in ignore(register_debug_format fmt)
      |Opal_ir.Unary_negate{operand;_}|Opal_ir.Unary{operand;_}->collect_debug_expr operand
      |Opal_ir.Binary{left;right;_}->collect_debug_expr left;collect_debug_expr right
      |Opal_ir.Call{arguments;_}->List.iter collect_debug_expr arguments
      |_->() in
    let rec collect_debug_stmt=function
      |Opal_ir.Return(Some e,_)|Opal_ir.Expression(e,_)->collect_debug_expr e
      |Opal_ir.Block(body,_)->List.iter collect_debug_stmt body
      |Opal_ir.Define_local{initial_value;_}->Option.iter collect_debug_expr initial_value
      |Opal_ir.Assign_local{value;_}->collect_debug_expr value
      |_->() in
    List.iter(fun fn->List.iter collect_debug_stmt fn.Opal_ir.body)module_;
    let current_block=ref "entry" and block_id=ref 0 in
    let local_slots=Hashtbl.create 32 in
    let fresh_block prefix=let id= !block_id in incr block_id;prefix^string_of_int id in
    let emit_trap_if buffer condition = if runtime_checks then begin
      let trap=fresh_block "opal.trap." and continue=fresh_block "opal.cont." in
      Buffer.add_string buffer (Printf.sprintf "  br i1 %s, label %%%s, label %%%s\n%s:\n  call void @llvm.trap()\n  unreachable\n%s:\n" condition trap continue trap continue);
      current_block:=continue
    end in
    Buffer.add_string out "; Opal LLVM backend output\n; Floating operations stay separate: no fast-math or contract flags are emitted.\n";
    (match target with
     | Opal_target.Hosted -> ()
     | X86_qemu_multiboot -> Buffer.add_string out "target triple = \"i686-unknown-none-elf\"\n"
     | X86_64_qemu_uefi -> Buffer.add_string out "target triple = \"x86_64-pc-windows-msvc\"\n@_fltused = global i32 0\n"
     | Riscv32_qemu_virt -> Buffer.add_string out "target triple = \"riscv32-unknown-none-elf\"\n"
     | Riscv64_qemu_virt -> Buffer.add_string out "target triple = \"riscv64-unknown-none-elf\"\n"
     | Armv7_qemu_virt -> Buffer.add_string out "target triple = \"armv7a-none-eabi\"\n"
     | Aarch64_qemu_virt -> Buffer.add_string out "target triple = \"aarch64-unknown-none-elf\"\n");
    if runtime_checks then Buffer.add_string out "declare void @llvm.trap()\n";
    if !debug_format_order<>[] then begin
      Buffer.add_string out "declare i32 @printf(ptr, ...)\n";
      List.iter(fun text->let name=Hashtbl.find debug_formats text in
        Buffer.add_string out(Printf.sprintf "%s = private unnamed_addr constant [%d x i8] c\"%s\\00\", align 1\n"
          name (String.length text+1)(llvm_c_string text))) (List.rev !debug_format_order);
      Buffer.add_string out "@.opal.debug.true = private unnamed_addr constant [5 x i8] c\"\\74\\72\\75\\65\\00\", align 1\n@.opal.debug.false = private unnamed_addr constant [6 x i8] c\"\\66\\61\\6C\\73\\65\\00\", align 1\n";
    end;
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
           | (Opal_ir.Signed _|Opal_ir.Isize) when runtime_checks ->
               let width=match typ with Opal_ir.Signed n->n|_->Opal_target.pointer_bits target in
               let narrow=llvm_type target typ and wide="i"^string_of_int(width*2) in
               let raw=String.sub value (String.index value ' '+1) (String.length value-String.index value ' '-1) in
               let extended=fresh() and negated=fresh() and reduced=fresh() and restored=fresh() and overflow=fresh() in
               Buffer.add_string buffer (Printf.sprintf "  %s = sext %s %s to %s\n  %s = sub %s 0, %s\n  %s = trunc %s %s to %s\n  %s = sext %s %s to %s\n  %s = icmp ne %s %s, %s\n"
                 extended narrow raw wide negated wide extended reduced wide negated narrow restored narrow reduced wide overflow wide restored negated);
               emit_trap_if buffer overflow;Buffer.add_string buffer (Printf.sprintf "  %s = trunc %s %s to %s\n" dst wide negated narrow)
           | _ -> Buffer.add_string buffer (Printf.sprintf "  %s = sub %s 0, %s\n" dst (llvm_type target typ) (String.sub value (String.index value ' '+1) (String.length value-String.index value ' '-1))));
          llvm_type target typ ^ " " ^ dst
      | Opal_ir.Unary {operator;operand;typ;_} ->
          let value=expressions buffer temp functions operand in
          let raw=String.sub value (String.index value ' '+1) (String.length value-String.index value ' '-1) in
          let dst=fresh() in
          (match operator with
           | Opal_ir.Bitwise_not -> Buffer.add_string buffer (Printf.sprintf "  %s = xor %s %s, -1\n" dst (llvm_type target typ) raw)
           | Opal_ir.Logical_not -> Buffer.add_string buffer (Printf.sprintf "  %s = xor i1 %s, true\n" dst raw));
          llvm_type target typ ^ " " ^ dst
      | Opal_ir.Binary {left;operator;right;typ;_} when operator<>Opal_ir.Logical_and && operator<>Opal_ir.Logical_or ->
          let lhs=expressions buffer temp functions left in
          let rhs=expressions buffer temp functions right in
          let raw v=String.sub v (String.index v ' '+1) (String.length v-String.index v ' '-1) in
          let operand_type=llvm_type target (Opal_ir.expression_type left) in
          let dst=fresh() in
          let floating=match Opal_ir.expression_type left with Opal_ir.F32|Opal_ir.F64->true|_->false in
          let signed=match Opal_ir.expression_type left with Opal_ir.Signed _|Opal_ir.Isize->true|_->false in
          let opcode=match operator with
          | Add->if floating then "fadd" else "add" | Subtract->if floating then "fsub" else "sub"
          | Multiply->if floating then "fmul" else "mul" | Divide->if floating then "fdiv" else if signed then "sdiv" else "udiv"
          | Remainder->if signed then "srem" else "urem" | Shift_left->"shl" | Shift_right->if signed then "ashr" else "lshr"
          | Bitwise_and->"and"|Bitwise_xor->"xor"|Bitwise_or->"or"
          | Equal|Not_equal|Less_than|Less_equal|Greater_than|Greater_equal->"icmp"
          | Logical_and|Logical_or->assert false in
          let (result_type,opname,operand_type)=match operator with
          | Equal|Not_equal|Less_than|Less_equal|Greater_than|Greater_equal ->
              let pred=match operator with
              |Equal->if floating then "oeq" else "eq"|Not_equal->if floating then "une" else "ne"
              |Less_than->if floating then "olt" else if signed then "slt" else "ult"
              |Less_equal->if floating then "ole" else if signed then "sle" else "ule"
              |Greater_than->if floating then "ogt" else if signed then "sgt" else "ugt"
              |Greater_equal->if floating then "oge" else if signed then "sge" else "uge"|_->assert false in
              "i1",(if floating then "fcmp "^pred else "icmp "^pred),operand_type
          |_ -> llvm_type target typ,opcode,operand_type in
          (match operator with
           |Divide|Remainder when runtime_checks && not floating ->
               let zero=fresh() in Buffer.add_string buffer (Printf.sprintf "  %s = icmp eq %s %s, 0\n" zero operand_type (raw rhs));
               let signed_integer=match Opal_ir.expression_type left with Opal_ir.Signed _|Opal_ir.Isize->true|_->false in
               if signed_integer then begin
                 let width=match Opal_ir.expression_type left with Opal_ir.Signed n->n|_->Opal_target.pointer_bits target in
                 let minimum="-"^Opal_integer.power_of_two(width-1) in
                 let is_min=fresh() and is_neg_one=fresh() and overflow=fresh() and invalid=fresh() in
                 Buffer.add_string buffer (Printf.sprintf "  %s = icmp eq %s %s, %s\n  %s = icmp eq %s %s, -1\n  %s = and i1 %s, %s\n  %s = or i1 %s, %s\n"
                   is_min operand_type (raw lhs) minimum is_neg_one operand_type (raw rhs) overflow is_min is_neg_one invalid zero overflow);
                 emit_trap_if buffer invalid
               end else emit_trap_if buffer zero
           |Shift_left|Shift_right ->
               let width=match Opal_ir.expression_type left with Signed n|Unsigned n->n|Isize|Usize->Opal_target.pointer_bits target|_->assert false in
               let shift_type=llvm_type target (Opal_ir.expression_type right) in
               let count=raw rhs in
               let too_large=fresh() in
               Buffer.add_string buffer (Printf.sprintf "  %s = icmp uge %s %s, %d\n" too_large shift_type count width);
               emit_trap_if buffer too_large;
               let shift_count=if shift_type=operand_type then count else
                 let cast=fresh() in
                 let source_width=try int_of_string(String.sub shift_type 1 (String.length shift_type-1)) with _->width in
                 let target_width=width in
                 let cast_op=if source_width>target_width then "trunc" else "zext" in
                 Buffer.add_string buffer (Printf.sprintf "  %s = %s %s %s to %s\n" cast cast_op shift_type count operand_type);cast in
               let computed=fresh() in
               Buffer.add_string buffer (Printf.sprintf "  %s = %s %s %s, %s\n" computed opname operand_type (raw lhs) shift_count);
               let fallback=if operator=Shift_right && signed then
                 let sign=fresh() in Buffer.add_string buffer (Printf.sprintf "  %s = ashr %s %s, %d\n" sign operand_type (raw lhs) (width-1));sign
                 else "0" in
               Buffer.add_string buffer (Printf.sprintf "  %s = select i1 %s, %s %s, %s %s\n" dst too_large operand_type fallback operand_type computed)
           |(Add|Subtract|Multiply) when runtime_checks && not floating ->
               let width=match Opal_ir.expression_type left with Signed n|Unsigned n->n|Isize|Usize->Opal_target.pointer_bits target|_->assert false in
               let wide="i"^string_of_int(width*2) in
               let signed_integer=match Opal_ir.expression_type left with Signed _|Isize->true|_->false in
               let extend=if signed_integer then "sext" else "zext" in
               let lhs_w=fresh() and rhs_w=fresh() and result_w=fresh() and narrow=fresh() and restored=fresh() and overflow=fresh() in
               Buffer.add_string buffer (Printf.sprintf "  %s = %s %s %s to %s\n  %s = %s %s %s to %s\n  %s = %s %s %s, %s\n  %s = trunc %s %s to %s\n  %s = %s %s %s to %s\n  %s = icmp ne %s %s, %s\n"
                 lhs_w extend operand_type (raw lhs) wide rhs_w extend operand_type (raw rhs) wide result_w opname wide lhs_w rhs_w narrow wide result_w operand_type restored extend operand_type narrow wide overflow wide restored result_w);
               emit_trap_if buffer overflow;
               Buffer.add_string buffer (Printf.sprintf "  %s = trunc %s %s to %s\n" dst wide result_w operand_type)
           |_->Buffer.add_string buffer (Printf.sprintf "  %s = %s %s %s, %s\n" dst opname operand_type (raw lhs) (raw rhs)));
          result_type ^ " " ^ dst
      | Opal_ir.Binary {left;operator=(Opal_ir.Logical_and|Opal_ir.Logical_or as operator);right;_} ->
          let lhs=expressions buffer temp functions left in
          let lhs_raw=String.sub lhs (String.index lhs ' '+1) (String.length lhs-String.index lhs ' '-1) in
          let lhs_block= !current_block and rhs_block=fresh_block "opal.logic.rhs." and merge_block=fresh_block "opal.logic.merge." in
          let short_value=if operator=Opal_ir.Logical_and then "false" else "true" in
          let (yes,no)=if operator=Opal_ir.Logical_and then rhs_block,merge_block else merge_block,rhs_block in
          Buffer.add_string buffer (Printf.sprintf "  br i1 %s, label %%%s, label %%%s\n" lhs_raw yes no);
          Buffer.add_string buffer (rhs_block^":\n");current_block:=rhs_block;
          let rhs=expressions buffer temp functions right in
          let rhs_raw=String.sub rhs (String.index rhs ' '+1) (String.length rhs-String.index rhs ' '-1) in
          let rhs_end= !current_block in
          Buffer.add_string buffer (Printf.sprintf "  br label %%%s\n%s:\n" merge_block merge_block);
          current_block:=merge_block;
          let dst=fresh() in
          let short_predecessor=if operator=Opal_ir.Logical_and then lhs_block else lhs_block in
          Buffer.add_string buffer (Printf.sprintf "  %s = phi i1 [ %s, %%%s ], [ %s, %%%s ]\n" dst short_value short_predecessor rhs_raw rhs_end);
          "i1 "^dst
      | Opal_ir.Binary _ -> assert false
      | Opal_ir.Parameter {name;typ;_} -> if typ=Opal_ir.Void then "" else llvm_type target typ ^ " " ^ llvm_name name
      | Opal_ir.Local_variable {id=_;typ;_} when typ=Opal_ir.Void -> ""
      | Opal_ir.Local_variable {id;typ;_} ->
          let slot=Option.value ~default:(Printf.sprintf "%%opal.local.%d" id) (Hashtbl.find_opt local_slots id) in
          let dst=fresh() in
          Buffer.add_string buffer (Printf.sprintf "  %s = load %s, ptr %s\n" dst (llvm_type target typ) slot);
          llvm_type target typ ^ " " ^ dst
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
      | Opal_ir.Debug_print {arguments;_} as debug ->
          let raw value=String.sub value (String.index value ' '+1)(String.length value-String.index value ' '-1) in
          let global_ptr name length=
            let ptr=fresh() in Buffer.add_string buffer(Printf.sprintf "  %s = getelementptr inbounds [%d x i8], ptr %s, i64 0, i64 0\n" ptr length name);ptr in
          let fmt=match debug with Opal_ir.Debug_print{format;arguments;_}->c_format format arguments|_->assert false in
          let fmt_name=Hashtbl.find debug_formats fmt in
          let fmt_ptr=global_ptr fmt_name (String.length fmt+1) in
          let rendered=List.map(fun argument->let value=expressions buffer temp functions argument in
            let typ=Opal_ir.expression_type argument in let operand=raw value in
            match typ with
            |Opal_ir.Signed width->
                if width=64 then "i64 "^operand else let dst=fresh() in Buffer.add_string buffer(Printf.sprintf "  %s = sext i%d %s to i64\n" dst width operand);"i64 "^dst
            |Opal_ir.Unsigned width->
                if width=64 then "i64 "^operand else let dst=fresh() in Buffer.add_string buffer(Printf.sprintf "  %s = zext i%d %s to i64\n" dst width operand);"i64 "^dst
            |Opal_ir.Isize|Opal_ir.Usize->let width=Opal_target.pointer_bits target in
                if width=64 then "i64 "^operand else let dst=fresh() in Buffer.add_string buffer(Printf.sprintf "  %s = %s i%d %s to i64\n" dst (if typ=Opal_ir.Isize then "sext" else "zext") width operand);"i64 "^dst
            |Opal_ir.F32->let dst=fresh() in Buffer.add_string buffer(Printf.sprintf "  %s = fpext float %s to double\n" dst operand);"double "^dst
            |Opal_ir.F64->"double "^operand
            |Opal_ir.Bool->let yes=global_ptr "@.opal.debug.true" 5 and no=global_ptr "@.opal.debug.false" 6 in
                let dst=fresh() in Buffer.add_string buffer(Printf.sprintf "  %s = select i1 %s, ptr %s, ptr %s\n" dst operand yes no);"ptr "^dst
            |Opal_ir.Char->"i32 "^operand
            |_->failwith "unsupported debug_print argument type")arguments in
          let params="ptr "^fmt_ptr^(if rendered=[] then "" else ", "^String.concat ", " rendered) in
          Buffer.add_string buffer(Printf.sprintf "  call i32 (ptr, ...) @printf(%s)\n" params);""
    in
    List.iter (fun (fn : Opal_ir.function_) ->
      current_block:="entry";block_id:=0;Hashtbl.clear local_slots;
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
        | Opal_ir.Define_local {id;typ;initial_value;_} :: rest ->
            if typ<>Opal_ir.Void then begin
              let slot=Printf.sprintf "%%opal.local.%d" id in
              Hashtbl.replace local_slots id slot;
              Buffer.add_string out (Printf.sprintf "  %s = alloca %s, align %d\n" slot (llvm_type target typ) (match typ with Signed n|Unsigned n->max 1(n/8)|Isize|Usize->Opal_target.pointer_bits target/8|Bool->1|Char->4|F32->4|F64->8|Void->1))
            end;
            Option.iter(fun value->let rendered=expressions out temp module_ value in if typ<>Opal_ir.Void then begin let raw=String.sub rendered (String.index rendered ' '+1)(String.length rendered-String.index rendered ' '-1) in Buffer.add_string out(Printf.sprintf "  store %s %s, ptr %%opal.local.%d\n" (llvm_type target typ) raw id) end)initial_value;
            statements rest
        | Opal_ir.Assign_local {id;operator;value;typ;span;_} :: rest ->
            let slot=Option.value ~default:(Printf.sprintf "%%opal.local.%d" id) (Hashtbl.find_opt local_slots id) in
            let computed=match operator with
              |Opal_ir.Set->value
              |_->let local=Opal_ir.Local_variable{id;name="";typ;span} in
                 let binop=match operator with
                   |Add_assign->Opal_ir.Add|Subtract_assign->Subtract|Multiply_assign->Multiply|Divide_assign->Divide|Remainder_assign->Remainder
                   |Bitwise_and_assign->Bitwise_and|Bitwise_or_assign->Bitwise_or|Bitwise_xor_assign->Bitwise_xor|Shift_left_assign->Shift_left|Shift_right_assign->Shift_right|Set->assert false in
                 Opal_ir.Binary{left=local;operator=binop;right=value;typ;span} in
            let rendered=expressions out temp module_ computed in
            if typ<>Opal_ir.Void then begin
              let raw=String.sub rendered (String.index rendered ' '+1)(String.length rendered-String.index rendered ' '-1) in
              Buffer.add_string out(Printf.sprintf "  store %s %s, ptr %s\n" (llvm_type target typ) raw slot)
            end;
            statements rest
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

let backend_for ?(runtime_checks=true) target = {Opal_backend.name="llvm-" ^ Opal_target.to_string target;
  emit=(fun module_ -> match emit_for_target ~runtime_checks target module_ with Ok text -> Ok (Opal_backend.Llvm_ir text) | Error message -> Error message)}
let backend = backend_for Opal_target.Hosted
