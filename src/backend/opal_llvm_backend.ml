let llvm_type target = function
  | Opal_ir.Signed n | Opal_ir.Unsigned n -> "i" ^ string_of_int n
  | Opal_ir.Isize -> "i" ^ string_of_int (Opal_target.pointer_bits target)
  | Opal_ir.Usize -> "i" ^ string_of_int (Opal_target.pointer_bits target)
  | Opal_ir.F32 -> "float" | Opal_ir.F64 -> "double" | Opal_ir.Bool -> "i1" | Opal_ir.Char -> "i32" | Opal_ir.Void -> "void"
let symbol name = if name = "main" then "@opal_main" else "@opal.fn." ^ name
let llvm_name name = "%opal.arg." ^ name

let float_constant typ spelling =
  if typ=Opal_ir.F32 then Opal_float.llvm_constant_f32 spelling else Opal_float.llvm_constant_f64 spelling

let type_width target = function
  |Opal_ir.Signed n|Opal_ir.Unsigned n->n|Opal_ir.Isize|Opal_ir.Usize->Opal_target.pointer_bits target
  |Opal_ir.F32->32|Opal_ir.F64->64|Opal_ir.Bool->1|Opal_ir.Char->32|Opal_ir.Void->0
let integer_type = function Opal_ir.Signed _|Opal_ir.Unsigned _|Opal_ir.Isize|Opal_ir.Usize->true|_->false
let float_type = function Opal_ir.F32|Opal_ir.F64->true|_->false
let signed_type = function Opal_ir.Signed _|Opal_ir.Isize->true|_->false

type loop_codegen_context = { target_loop_id : int; target_continue : string; target_exit : string;
  target_is_expression : bool; target_result_type : Opal_ir.primitive_type; mutable target_values : (string * string) list;
  mutable target_has_exit : bool }

let rec expression_has_debug = function
  |Opal_ir.Debug_print _|Opal_ir.Debug_read_i32 _->true
  |Opal_ir.Unary_negate{operand;_}|Opal_ir.Unary{operand;_}|Opal_ir.Convert{operand;_}->expression_has_debug operand
  |Opal_ir.Binary{left;right;_}->expression_has_debug left||expression_has_debug right
  |Opal_ir.Call{arguments;_}->List.exists(fun argument->expression_has_debug argument.Opal_ir.value)arguments
  |Opal_ir.Conditional{branches;_}->List.exists(fun branch->Option.fold ~none:false ~some:expression_has_debug branch.Opal_ir.condition || List.exists statement_has_debug branch.body || Option.fold ~none:false ~some:expression_has_debug branch.result)branches
  |Opal_ir.Loop_expression loop->loop_body_has_debug loop
  |_->false
and statement_has_debug = function
  |Opal_ir.Return(Some value,_)|Opal_ir.Expression(value,_)->expression_has_debug value
  |Opal_ir.Block(body,_)->List.exists statement_has_debug body
  |Opal_ir.Define_local{initial_value;_}->Option.fold ~none:false ~some:expression_has_debug initial_value
  |Opal_ir.Assign_local{value;_}->expression_has_debug value
  |Opal_ir.If conditional->List.exists(fun branch->Option.fold ~none:false ~some:expression_has_debug branch.Opal_ir.condition || List.exists statement_has_debug branch.body)conditional.branches
  |Opal_ir.Loop loop->loop_body_has_debug loop
  |Opal_ir.Break{value;_}->Option.fold ~none:false ~some:expression_has_debug value
  |_->false
and loop_body_has_debug loop =
  (match loop.Opal_ir.kind with Opal_ir.While_loop condition->expression_has_debug condition|For_loop range->expression_has_debug range.start_value||expression_has_debug range.end_value||expression_has_debug range.step_value|Infinite_loop->false)
  ||List.exists statement_has_debug loop.loop_body

let rec expression_has_debug_read = function
  |Opal_ir.Debug_read_i32 _->true
  |Opal_ir.Unary_negate{operand;_}|Opal_ir.Unary{operand;_}|Opal_ir.Convert{operand;_}->expression_has_debug_read operand
  |Opal_ir.Binary{left;right;_}->expression_has_debug_read left||expression_has_debug_read right
  |Opal_ir.Call{arguments;_}->List.exists(fun argument->expression_has_debug_read argument.Opal_ir.value)arguments
  |Opal_ir.Debug_print{arguments;_}->List.exists expression_has_debug_read arguments
  |Opal_ir.Conditional c->List.exists(fun b->Option.fold ~none:false ~some:expression_has_debug_read b.Opal_ir.condition||Option.fold ~none:false ~some:expression_has_debug_read b.result||List.exists statement_has_debug_read b.body)c.branches
  |Opal_ir.Loop_expression l->loop_has_debug_read l
  |_->false
and statement_has_debug_read = function
  |Opal_ir.Return(Some e,_)|Opal_ir.Expression(e,_)->expression_has_debug_read e
  |Opal_ir.Block(xs,_) ->List.exists statement_has_debug_read xs
  |Opal_ir.Define_local{initial_value;_}->Option.fold ~none:false ~some:expression_has_debug_read initial_value
  |Opal_ir.Assign_local{value;_}->expression_has_debug_read value
  |Opal_ir.If c->List.exists(fun b->Option.fold ~none:false ~some:expression_has_debug_read b.Opal_ir.condition||List.exists statement_has_debug_read b.body)c.branches
  |Opal_ir.Loop l->loop_has_debug_read l
  |Opal_ir.Break{value;_}->Option.fold ~none:false ~some:expression_has_debug_read value
  |_->false
and loop_has_debug_read l =
  (match l.Opal_ir.kind with Opal_ir.While_loop e->expression_has_debug_read e|Opal_ir.For_loop r->expression_has_debug_read r.start_value||expression_has_debug_read r.end_value||expression_has_debug_read r.step_value|_->false)
  ||List.exists statement_has_debug_read l.loop_body

let llvm_c_string text =
  let b=Buffer.create(String.length text*3) in
  String.iter(fun c->Buffer.add_string b (Printf.sprintf "\\%02X" (Char.code c)))text;
  Buffer.contents b

let emit_for_target ?(runtime_checks=true) target (module_ : Opal_ir.module_) =
  match Opal_ir.verify ~pointer_bits:(Opal_target.pointer_bits target) module_ with
  | Error errors -> Error (String.concat "; " errors)
  | Ok () when target<>Opal_target.Hosted && List.exists(fun fn->List.exists statement_has_debug fn.Opal_ir.body)module_ ->
      Error "debug I/O intrinsics are available only for hosted targets"
  | Ok () ->
    let out = Buffer.create 1024 in
    let has_debug_read=List.exists(fun fn->List.exists statement_has_debug_read fn.Opal_ir.body)module_ in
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
      |Opal_ir.Call{arguments;_}->List.iter(fun argument->collect_debug_expr argument.Opal_ir.value)arguments
      |Opal_ir.Conditional{branches;_}->List.iter(fun branch->Option.iter collect_debug_expr branch.Opal_ir.condition;List.iter collect_debug_stmt branch.body;Option.iter collect_debug_expr branch.result)branches
      |Opal_ir.Loop_expression loop->collect_debug_loop loop
      |_->()
    and collect_debug_stmt=function
      |Opal_ir.Return(Some e,_)|Opal_ir.Expression(e,_)->collect_debug_expr e
      |Opal_ir.Block(body,_)->List.iter collect_debug_stmt body
      |Opal_ir.Define_local{initial_value;_}->Option.iter collect_debug_expr initial_value
      |Opal_ir.Assign_local{value;_}->collect_debug_expr value
      |Opal_ir.If conditional->List.iter(fun branch->Option.iter collect_debug_expr branch.Opal_ir.condition;List.iter collect_debug_stmt branch.body)conditional.branches
      |Opal_ir.Loop loop->collect_debug_loop loop
      |Opal_ir.Break{value;_}->Option.iter collect_debug_expr value
      |_->()
    and collect_debug_loop loop =
      (match loop.Opal_ir.kind with Opal_ir.While_loop condition->collect_debug_expr condition|For_loop range->collect_debug_expr range.start_value;collect_debug_expr range.end_value;collect_debug_expr range.step_value|Infinite_loop->());
      List.iter collect_debug_stmt loop.loop_body in
    List.iter(fun fn->List.iter collect_debug_stmt fn.Opal_ir.body)module_;
    let current_block=ref "entry" and block_id=ref 0 in
    let local_slots=Hashtbl.create 32 in
    let emit_conditional_expression : (Buffer.t -> int ref -> Opal_ir.function_ list -> Opal_ir.conditional -> string) ref =
      ref (fun _ _ _ _->failwith "conditional code generator was not initialized") in
    let emit_loop_expression : (Buffer.t -> int ref -> Opal_ir.function_ list -> Opal_ir.loop -> string) ref =
      ref (fun _ _ _ _->failwith "loop code generator was not initialized") in
    let loop_targets : (int,loop_codegen_context) Hashtbl.t=Hashtbl.create 16 in
    let fresh_block prefix=let id= !block_id in incr block_id;prefix^string_of_int id in
    let emit_trap_if buffer condition = if runtime_checks then begin
      let trap=fresh_block "opal.trap." and continue=fresh_block "opal.cont." in
      Buffer.add_string buffer (Printf.sprintf "  br i1 %s, label %%%s, label %%%s\n%s:\n  call void @llvm.trap()\n  unreachable\n%s:\n" condition trap continue trap continue);
      current_block:=continue
    end in
    let emit_required_trap_if buffer condition = begin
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
    let has_for_loop =
      let rec expr = function Opal_ir.Conditional c->List.exists(fun (b:Opal_ir.conditional_branch)->List.exists stmt b.Opal_ir.body || Option.fold ~none:false ~some:expr b.result)c.branches
        |Opal_ir.Convert{operand;_}|Opal_ir.Unary_negate{operand;_}|Opal_ir.Unary{operand;_}->expr operand
        |Opal_ir.Binary{left;right;_}->expr left||expr right
        |Opal_ir.Call{arguments;_}->List.exists(fun argument->expr argument.Opal_ir.value)arguments
        |Opal_ir.Debug_print{arguments;_}->List.exists expr arguments
        |Loop_expression l->is_for l || List.exists stmt l.loop_body|_->false
      and stmt = function Opal_ir.Loop l->is_for l || List.exists stmt l.loop_body|Opal_ir.If (c:Opal_ir.conditional)->List.exists(fun (b:Opal_ir.conditional_branch)->List.exists stmt b.Opal_ir.body)c.branches
        |Opal_ir.Block(xs,_)->List.exists stmt xs|Opal_ir.Define_local{initial_value;_}->Option.fold ~none:false ~some:expr initial_value
        |Opal_ir.Expression(e,_)|Opal_ir.Return(Some e,_)->expr e|Opal_ir.Break{value;_}->Option.fold ~none:false ~some:expr value|_->false
      and is_for l=match l.Opal_ir.kind with Opal_ir.For_loop _->true|_->false in
      List.exists(fun f->List.exists stmt f.Opal_ir.body)module_ in
    if runtime_checks || has_for_loop || has_debug_read then Buffer.add_string out "declare void @llvm.trap()\n";
    if has_debug_read then begin
      Buffer.add_string out "declare i32 @scanf(ptr, ...)\ndeclare i64 @strtoll(ptr, ptr, i32)\ndeclare i64 @strlen(ptr)\n@.opal.debug.read.format = private unnamed_addr constant [5 x i8] c\"%12s\\00\", align 1\n";
      Buffer.add_string out "define internal i32 @opal.debug.read.i32() {\nentry:\n  %buf = alloca [13 x i8], align 1\n  %end.slot = alloca ptr, align 8\n  %bufptr = getelementptr inbounds [13 x i8], ptr %buf, i64 0, i64 0\n  store i8 0, ptr %bufptr, align 1\n  %fmt = getelementptr inbounds [5 x i8], ptr @.opal.debug.read.format, i64 0, i64 0\n  %count = call i32 (ptr, ...) @scanf(ptr %fmt, ptr %bufptr)\n  %got = icmp eq i32 %count, 1\n  %len = call i64 @strlen(ptr %bufptr)\n  %short = icmp ule i64 %len, 11\n  %parsed = call i64 @strtoll(ptr %bufptr, ptr %end.slot, i32 10)\n  %end = load ptr, ptr %end.slot, align 8\n  %expected.end = getelementptr inbounds i8, ptr %bufptr, i64 %len\n  %complete = icmp eq ptr %end, %expected.end\n  %above.min = icmp sge i64 %parsed, -2147483648\n  %below.max = icmp sle i64 %parsed, 2147483647\n  %range = and i1 %above.min, %below.max\n  %parsed.ok = and i1 %short, %complete\n  %valid = and i1 %got, %parsed.ok\n  %valid.range = and i1 %valid, %range\n  br i1 %valid.range, label %read.ok, label %read.error\nread.error:\n  call void @llvm.trap()\n  unreachable\nread.ok:\n  %value = trunc i64 %parsed to i32\n  ret i32 %value\n}\n";
    end;
    List.iter(fun width->List.iter(fun suffix->
      let typ="i"^string_of_int width in
      Buffer.add_string out(Printf.sprintf "declare %s @llvm.fptosi.sat.%s.%s(%s)\n" typ typ suffix (if suffix="f32" then "float" else "double"));
      Buffer.add_string out(Printf.sprintf "declare %s @llvm.fptoui.sat.%s.%s(%s)\n" typ typ suffix (if suffix="f32" then "float" else "double"))) ["f32";"f64"]) [8;16;32;64;128];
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
          let rec render_arguments index = function
            |[]->[]
            |argument::rest->
                let value=if argument.Opal_ir.mutable_argument then
                    (match argument.value with
                     |Opal_ir.Local_variable{id;_}->"ptr "^Option.value ~default:(Printf.sprintf "%%opal.local.%d" id)(Hashtbl.find_opt local_slots id)
                     |_->"")
                  else
                    let rendered=expressions buffer temp functions argument.value in
                    let is_void=match target_fn with Some fn when index<List.length fn.parameters->(List.nth fn.parameters index).typ=Opal_ir.Void|_->false in
                    if is_void then "" else rendered in
                let remaining=render_arguments(index+1)rest in
                if value="" then remaining else value::remaining
          in
          let args=String.concat ", " (render_arguments 0 arguments) in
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
      | Opal_ir.Debug_read_i32 _ ->
          let dst=fresh() in Buffer.add_string buffer(Printf.sprintf "  %s = call i32 @opal.debug.read.i32()\n" dst);"i32 "^dst
      | Opal_ir.Convert {policy;operand;target_type;_} ->
          let source_type=Opal_ir.expression_type operand in
          let source_value=expressions buffer temp functions operand in
          let raw value=String.sub value (String.index value ' '+1) (String.length value-String.index value ' '-1) in
          let source=raw source_value and source_llvm=llvm_type target source_type and destination_llvm=llvm_type target target_type in
          let source_width=type_width target source_type and destination_width=type_width target target_type in
          let dst=fresh() in
          let emit_simple opcode from_type value to_type=Buffer.add_string buffer(Printf.sprintf "  %s = %s %s %s to %s\n" dst opcode from_type value to_type) in
          let cast_numeric ()=
            if source_llvm=destination_llvm then source else
            if integer_type source_type && integer_type target_type || source_type=Opal_ir.Char && integer_type target_type || integer_type source_type && target_type=Opal_ir.Char then
              (let opcode=if source_width>destination_width then "trunc" else if signed_type source_type then "sext" else "zext" in emit_simple opcode source_llvm source destination_llvm;dst)
            else if (source_type=Opal_ir.Bool || source_type=Opal_ir.Char) && integer_type target_type then (emit_simple "zext" source_llvm source destination_llvm;dst)
            else if integer_type source_type && target_type=Opal_ir.Bool then
              (Buffer.add_string buffer(Printf.sprintf "  %s = icmp ne %s %s, 0\n" dst source_llvm source);dst)
            else if float_type source_type && target_type=Opal_ir.Bool then
              (Buffer.add_string buffer(Printf.sprintf "  %s = fcmp one %s %s, 0.0\n" dst source_llvm source);dst)
            else if integer_type source_type || source_type=Opal_ir.Char || source_type=Opal_ir.Bool then
              (emit_simple (if signed_type source_type then "sitofp" else "uitofp") source_llvm source destination_llvm;dst)
            else if float_type source_type && float_type target_type then
              (emit_simple (if source_width<destination_width then "fpext" else "fptrunc") source_llvm source destination_llvm;dst)
            else if float_type source_type && integer_type target_type || float_type source_type && target_type=Opal_ir.Char then
              (emit_simple (if signed_type target_type then "fptosi" else "fptoui") source_llvm source destination_llvm;dst)
            else failwith "unsupported numeric conversion in LLVM backend" in
          let source_value_for_policy = match policy with
            |Opal_ir.Safe_conversion|Wrap_conversion|Bits_conversion->
                if policy=Bits_conversion && (float_type source_type || float_type target_type) then begin
                  if source_type=target_type then source else (emit_simple "bitcast" source_llvm source destination_llvm;dst)
                end else cast_numeric()
            |Saturate_conversion->
                if integer_type source_type && integer_type target_type then begin
                  let wide="i256" and extended=fresh() and low=fresh() and high=fresh() and low_clamped=fresh() and result=fresh() in
                  let extension=if signed_type source_type then "sext" else "zext" in
                  Buffer.add_string buffer(Printf.sprintf "  %s = %s %s %s to %s\n" extended extension source_llvm source wide);
                  let low_value,high_value=match target_type with
                    |Opal_ir.Signed _|Opal_ir.Isize->let bits=destination_width in "-"^Opal_integer.power_of_two(bits-1),Opal_integer.subtract_one(Opal_integer.power_of_two(bits-1))
                    |_->"0",Opal_integer.subtract_one(Opal_integer.power_of_two destination_width) in
                  Buffer.add_string buffer(Printf.sprintf "  %s = icmp slt %s %s, %s\n  %s = icmp sgt %s %s, %s\n" low wide extended low_value high wide extended high_value);
                  Buffer.add_string buffer(Printf.sprintf "  %s = select i1 %s, %s %s, %s %s\n  %s = select i1 %s, %s %s, %s %s\n  %s = trunc %s %s to %s\n" low_clamped low wide low_value wide extended result high wide high_value wide low_clamped dst wide result destination_llvm);dst
                end else if float_type source_type && integer_type target_type then begin
                  let intrinsic=Printf.sprintf "@llvm.fpto%s.sat.i%d.%s" (if signed_type target_type then "si" else "ui") destination_width destination_llvm in
                  Buffer.add_string buffer(Printf.sprintf "  %s = call %s %s(%s %s)\n" dst destination_llvm intrinsic source_llvm source);dst
                end else if float_type source_type && float_type target_type then begin
                  let converted=if source_type=target_type then source else (emit_simple (if source_width<destination_width then "fpext" else "fptrunc") source_llvm source destination_llvm;dst) in
                  let value=if converted=dst then dst else converted in
                  let nan=fresh() and positive_infinity=fresh() and negative_infinity_test=fresh() and positive_clamp=fresh() and infinity_clamp=fresh() and clamped_nan=fresh() in
                  let max_const=if target_type=Opal_ir.F32 then float_constant Opal_ir.F32 "3.40282346638528859811704183484516925440e38" else float_constant Opal_ir.F64 "1.797693134862315708145274237317043567981e308" in
                  let negative_max=if target_type=Opal_ir.F32 then float_constant Opal_ir.F32 "-3.40282346638528859811704183484516925440e38" else float_constant Opal_ir.F64 "-1.797693134862315708145274237317043567981e308" in
                  let infinity=if target_type=Opal_ir.F32 then Printf.sprintf "0x%016LX" (Int64.bits_of_float(Int32.float_of_bits 0x7f800000l)) else "0x7FF0000000000000" in
                  let negative_infinity_const=if target_type=Opal_ir.F32 then Printf.sprintf "0x%016LX" (Int64.bits_of_float(Int32.float_of_bits 0xff800000l)) else "0xFFF0000000000000" in
                  Buffer.add_string buffer(Printf.sprintf "  %s = fcmp uno %s %s, %s\n" nan destination_llvm value value);
                  Buffer.add_string buffer(Printf.sprintf "  %s = fcmp oeq %s %s, %s\n" positive_infinity destination_llvm value infinity);
                  Buffer.add_string buffer(Printf.sprintf "  %s = fcmp oeq %s %s, %s\n" negative_infinity_test destination_llvm value negative_infinity_const);
                  Buffer.add_string buffer(Printf.sprintf "  %s = select i1 %s, %s %s, %s %s\n" positive_clamp positive_infinity destination_llvm max_const destination_llvm value);
                  Buffer.add_string buffer(Printf.sprintf "  %s = select i1 %s, %s %s, %s %s\n" infinity_clamp negative_infinity_test destination_llvm negative_max destination_llvm positive_clamp);
                  Buffer.add_string buffer(Printf.sprintf "  %s = select i1 %s, %s 0.0, %s %s\n" clamped_nan nan destination_llvm destination_llvm infinity_clamp);clamped_nan
                end else if integer_type source_type && float_type target_type then begin
                  let converted=fresh() in
                  Buffer.add_string buffer(Printf.sprintf "  %s = %s %s %s to %s\n" converted (if signed_type source_type then "sitofp" else "uitofp") source_llvm source destination_llvm);
                  let positive_infinity=fresh() and negative_infinity_test=fresh() and positive_clamp=fresh() and infinity_clamp=fresh() in
                  let max_const=if target_type=Opal_ir.F32 then float_constant Opal_ir.F32 "3.40282346638528859811704183484516925440e38" else float_constant Opal_ir.F64 "1.797693134862315708145274237317043567981e308" in
                  let negative_max=if target_type=Opal_ir.F32 then float_constant Opal_ir.F32 "-3.40282346638528859811704183484516925440e38" else float_constant Opal_ir.F64 "-1.797693134862315708145274237317043567981e308" in
                  let infinity=if target_type=Opal_ir.F32 then Printf.sprintf "0x%016LX" (Int64.bits_of_float(Int32.float_of_bits 0x7f800000l)) else "0x7FF0000000000000" in
                  let negative_infinity=if target_type=Opal_ir.F32 then Printf.sprintf "0x%016LX" (Int64.bits_of_float(Int32.float_of_bits 0xff800000l)) else "0xFFF0000000000000" in
                  Buffer.add_string buffer(Printf.sprintf "  %s = fcmp oeq %s %s, %s\n  %s = fcmp oeq %s %s, %s\n" positive_infinity destination_llvm converted infinity negative_infinity_test destination_llvm converted negative_infinity);
                  Buffer.add_string buffer(Printf.sprintf "  %s = select i1 %s, %s %s, %s %s\n  %s = select i1 %s, %s %s, %s %s\n" positive_clamp positive_infinity destination_llvm max_const destination_llvm converted infinity_clamp negative_infinity_test destination_llvm negative_max destination_llvm positive_clamp);infinity_clamp
                end else cast_numeric()
            in
          destination_llvm^" "^source_value_for_policy
      | Opal_ir.Conditional conditional -> (!emit_conditional_expression) buffer temp functions conditional
      | Opal_ir.Loop_expression loop -> (!emit_loop_expression) buffer temp functions loop
    in
    List.iter (fun (fn : Opal_ir.function_) ->
      current_block:="entry";block_id:=0;Hashtbl.clear local_slots;
      List.iter(fun parameter->if parameter.Opal_ir.mutable_parameter then
        Hashtbl.replace local_slots parameter.local_id (llvm_name parameter.name^".addr"))fn.parameters;
      let params = fn.parameters |> List.filter(fun p->p.Opal_ir.typ<>Opal_ir.Void) |> List.map (fun p ->
        if p.Opal_ir.mutable_parameter then "ptr "^llvm_name p.name^".addr" else llvm_type target p.Opal_ir.typ ^ " " ^ llvm_name p.name) |> String.concat ", " in
      Buffer.add_string out (Printf.sprintf "define %s %s(%s) {\nentry:\n" (llvm_type target fn.result) (symbol fn.name) params);
      let terminated = ref false and temp = ref 0 in
      let local_types=Hashtbl.create 32 in
      let rec collect_expr = function
        |Opal_ir.Conditional c->List.iter(fun (b:Opal_ir.conditional_branch)->List.iter collect_stmt b.body;Option.iter collect_expr b.condition;Option.iter collect_expr b.result)c.branches
        |Opal_ir.Loop_expression l->collect_loop l
        |Opal_ir.Unary_negate{operand;_}|Opal_ir.Unary{operand;_}->collect_expr operand
        |Opal_ir.Binary{left;right;_}->collect_expr left;collect_expr right
        |Opal_ir.Call{arguments;_}->List.iter(fun argument->collect_expr argument.Opal_ir.value)arguments
        |Opal_ir.Debug_print{arguments;_}->List.iter collect_expr arguments
        |Opal_ir.Convert{operand;_}->collect_expr operand
        |Opal_ir.Debug_read_i32 _->()
        |_->()
      and collect_stmt = function
        |Opal_ir.Define_local{id;typ;initial_value;_}->if typ<>Opal_ir.Void then Hashtbl.replace local_types id typ;Option.iter collect_expr initial_value
        |Opal_ir.Assign_local{value;_}|Opal_ir.Expression(value,_)|Opal_ir.Return(Some value,_)->collect_expr value
        |Opal_ir.Block(xs,_) ->List.iter collect_stmt xs
        |Opal_ir.If c->List.iter(fun (b:Opal_ir.conditional_branch)->List.iter collect_stmt b.body;Option.iter collect_expr b.condition)c.branches
        |Opal_ir.Loop l->collect_loop l
        |Opal_ir.Break{value;_}->Option.iter collect_expr value
        |_->()
      and collect_loop l =
        (match l.kind with Opal_ir.For_loop r->if r.item_id>=0 then Hashtbl.replace local_types r.item_id r.item_type;
             collect_expr r.start_value;collect_expr r.end_value;collect_expr r.step_value
          |Opal_ir.While_loop c->collect_expr c|_->());
        List.iter collect_stmt l.loop_body in
      List.iter collect_stmt fn.body;
      Hashtbl.iter(fun id typ->let slot=Printf.sprintf "%%opal.local.%d" id in Hashtbl.replace local_slots id slot;
        Buffer.add_string out(Printf.sprintf "  %s = alloca %s, align %d\n" slot (llvm_type target typ)
          (match typ with Signed n|Unsigned n->max 1(n/8)|Isize|Usize->Opal_target.pointer_bits target/8|Bool->1|Char->4|F32->4|F64->8|Void->1)))local_types;
      let rec statements items = match items with
        | _ when !terminated -> ()
        | [] -> ()
        | Opal_ir.Return (value, _) :: rest ->
            (match value with None->Buffer.add_string out "  ret void\n"|Some value->let value=expressions out temp module_ value in if not !terminated then Buffer.add_string out ("  ret " ^ value ^ "\n"));
            terminated := true; statements rest
        | Opal_ir.Expression (value,_) :: rest -> ignore(expressions out temp module_ value);statements rest
        | Opal_ir.Block (body, _) :: rest -> statements body; statements rest
        | Opal_ir.Define_local {id;typ;initial_value;_} :: rest ->
            Option.iter(fun value->let rendered=expressions out temp module_ value in if typ<>Opal_ir.Void && not !terminated then begin let raw=String.sub rendered (String.index rendered ' '+1)(String.length rendered-String.index rendered ' '-1) in Buffer.add_string out(Printf.sprintf "  store %s %s, ptr %%opal.local.%d\n" (llvm_type target typ) raw id) end)initial_value;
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
        | Opal_ir.If conditional :: rest ->
            ignore((!emit_conditional_expression) out temp module_ conditional);
            statements rest
        | Opal_ir.Loop loop :: rest ->
            ignore((!emit_loop_expression) out temp module_ loop); statements rest
        | Opal_ir.Break transfer :: rest ->
            (match Hashtbl.find_opt loop_targets transfer.target_id with
             |None->Buffer.add_string out "  unreachable\n";terminated:=true
             |Some context->
                 (match transfer.value with
                  |Some value->let rendered=expressions out temp module_ value in
                      let raw=String.sub rendered (String.index rendered ' '+1)(String.length rendered-String.index rendered ' '-1) in
                      context.target_values<-(raw,!current_block)::context.target_values
                  |None->());
                 context.target_has_exit<-true;
                 Buffer.add_string out(Printf.sprintf "  br label %%%s\n" context.target_exit);
                 terminated:=true);
            statements rest
        | Opal_ir.Continue transfer :: rest ->
            (match Hashtbl.find_opt loop_targets transfer.target_id with
             |None->Buffer.add_string out "  unreachable\n";terminated:=true
             |Some context->Buffer.add_string out(Printf.sprintf "  br label %%%s\n" context.target_continue);terminated:=true);
            statements rest
      in
      emit_conditional_expression := (fun buffer temp functions conditional ->
        let merge=fresh_block "opal.if.merge." in
        let incoming=ref [] and continuing_blocks=ref [] and has_else=match List.rev conditional.Opal_ir.branches with {condition=None;_}::_->true|_->false in
        let rec emit_branches = function
          | [] -> if not has_else then Buffer.add_string buffer (Printf.sprintf "  br label %%%s\n" merge)
          | branch::rest ->
              let body_label=fresh_block "opal.if.body." in
              let next_label=if rest=[] then merge else fresh_block "opal.if.next." in
              (match branch.Opal_ir.condition with
               |Some condition->let rendered=expressions buffer temp functions condition in
                   let raw=String.sub rendered (String.index rendered ' '+1)(String.length rendered-String.index rendered ' '-1) in
                   Buffer.add_string buffer(Printf.sprintf "  br i1 %s, label %%%s, label %%%s\n" raw body_label next_label)
               |None->Buffer.add_string buffer(Printf.sprintf "  br label %%%s\n" body_label));
              Buffer.add_string buffer(body_label^":\n");current_block:=body_label;
              let outer_terminated= !terminated in terminated:=false;statements branch.body;
              let branch_terminated= !terminated in
              if not branch_terminated then begin
                let value=Option.map(expressions buffer temp functions)branch.result in
                let predecessor= !current_block in
                continuing_blocks:=predecessor::!continuing_blocks;
                Buffer.add_string buffer(Printf.sprintf "  br label %%%s\n" merge);
                (match value with Some rendered->let raw=String.sub rendered (String.index rendered ' '+1)(String.length rendered-String.index rendered ' '-1) in incoming:=(raw,predecessor)::!incoming|None->());
                terminated:=outer_terminated
              end;
              if rest<>[] then begin Buffer.add_string buffer(next_label^":\n");current_block:=next_label;terminated:=false end;
              emit_branches rest
        in
        emit_branches conditional.branches;
        Buffer.add_string buffer(merge^":\n");current_block:=merge;
        let reaches_merge= !continuing_blocks<>[] || not has_else in
        terminated:=not reaches_merge;
        if not reaches_merge then (Buffer.add_string buffer "  unreachable\n"; "") else if conditional.typ=Opal_ir.Void then "" else
          let dst=Printf.sprintf "%%opal.tmp.%d" !temp in incr temp;
          let values=List.rev !incoming |> List.map(fun(value,block)->Printf.sprintf "[ %s, %%%s ]" value block) |> String.concat ", " in
          Buffer.add_string buffer(Printf.sprintf "  %s = phi %s %s\n" dst (llvm_type target conditional.typ) values);
          llvm_type target conditional.typ^" "^dst);
      emit_loop_expression := (fun buffer temp functions loop ->
        let fresh () = let id= !temp in incr temp; "%opal.tmp."^string_of_int id in
        let exit=fresh_block "opal.loop.exit." and header=fresh_block "opal.loop.head." and body=fresh_block "opal.loop.body." and update=fresh_block "opal.loop.step." in
        let is_expression=loop.Opal_ir.loop_is_expression in
        let context={target_loop_id=loop.loop_id;target_continue=(match loop.kind with For_loop _->update|_->header);
          target_exit=exit;target_is_expression=is_expression;target_result_type=loop.result_type;target_values=[];target_has_exit=false} in
        Hashtbl.replace loop_targets loop.loop_id context;
        let range=match loop.kind with For_loop range->
          let start=expressions buffer temp functions range.start_value in
          let finish=expressions buffer temp functions range.end_value in
          let step=expressions buffer temp functions range.step_value in
          let raw x=String.sub x (String.index x ' '+1)(String.length x-String.index x ' '-1) in
          let typ=llvm_type target range.item_type in
          (match range.step_value with
           |Opal_ir.Integer_constant{digits;_} when digits<>"0"->()
           |_ ->let zero=fresh() in Buffer.add_string buffer(Printf.sprintf "  %s = icmp eq %s %s, 0\n" zero (llvm_type target (Opal_ir.expression_type range.step_value)) (raw step));
               emit_required_trap_if buffer zero);
          Some(raw start,raw finish,raw step,typ,range.item_type,range.inclusive,range.item_id,range.step_value)
          |_->None in
        let preheader= !current_block in
        Buffer.add_string buffer(Printf.sprintf "  br label %%%s\n%s:\n" header header);current_block:=header;
        let current=match range with
          |None->None
          |Some(start,finish,step,typ,item_type,inclusive,item_id,step_value)->
              let phi=fresh() in
              Buffer.add_string buffer(Printf.sprintf "  %s = phi %s [ %s, %%%s ], [ %s, %%%s ]\n" phi typ start preheader ("%opal.loop.next."^string_of_int loop.loop_id) update);
              let signed=match item_type with Signed _|Isize->true|_->false in
              let step_type=llvm_type target (Opal_ir.expression_type step_value) in
              let positive=fresh() in Buffer.add_string buffer(Printf.sprintf "  %s = icmp sgt %s %s, 0\n" positive step_type step);
              let positive_cmp=fresh() and negative_cmp=fresh() and cond=fresh() in
              let pred_pos=if inclusive then "sle" else "slt" and pred_neg=if inclusive then "sge" else "sgt" in
              let compare=if signed then "icmp " else "icmp " in
              Buffer.add_string buffer(Printf.sprintf "  %s = %s%s %s %s, %s\n  %s = %s%s %s %s, %s\n  %s = select i1 %s, i1 %s, i1 %s\n"
                positive_cmp compare (if signed then pred_pos else if inclusive then "ule" else "ult") typ phi finish
                negative_cmp compare (if signed then pred_neg else if inclusive then "uge" else "ugt") typ phi finish
                cond positive positive_cmp negative_cmp);
              Buffer.add_string buffer(Printf.sprintf "  br i1 %s, label %%%s, label %%%s\n" cond body exit);
              Some(phi,step,typ,item_type,inclusive,item_id,step_value)
          in
        (match loop.kind with
         |Infinite_loop->Buffer.add_string buffer(Printf.sprintf "  br label %%%s\n" body)
         |While_loop condition->let rendered=expressions buffer temp functions condition in let raw=String.sub rendered (String.index rendered ' '+1)(String.length rendered-String.index rendered ' '-1) in
             Buffer.add_string buffer(Printf.sprintf "  br i1 %s, label %%%s, label %%%s\n" raw body exit)
         |For_loop _->());
        Buffer.add_string buffer(body^":\n");current_block:=body;terminated:=false;
        (match current,loop.kind with
         |Some(value,_,typ,_,_,item_id,_),For_loop _ when item_id>=0->let slot=Option.value ~default:(Printf.sprintf "%%opal.local.%d" item_id)(Hashtbl.find_opt local_slots item_id) in Buffer.add_string buffer(Printf.sprintf "  store %s %s, ptr %s\n" typ value slot)
         |_->());
        statements loop.loop_body;
        let body_terminated= !terminated in
        if not body_terminated then begin
          (match loop.kind with
           |Infinite_loop->Buffer.add_string buffer(Printf.sprintf "  br label %%%s\n" header)
           |While_loop _->Buffer.add_string buffer(Printf.sprintf "  br label %%%s\n" header)
           |For_loop _->Buffer.add_string buffer(Printf.sprintf "  br label %%%s\n" update));
          terminated:=true
        end;
        (match current,loop.kind with
         |Some(value,step,typ,item_type,_,_,step_value),For_loop _->
             Buffer.add_string buffer(update^":\n");current_block:=update;
             let wide=match item_type with Signed n|Unsigned n->"i"^string_of_int(n*2)|Isize|Usize->"i"^string_of_int(Opal_target.pointer_bits target*2)|_->typ in
             let signed=match item_type with Signed _|Isize->true|_->false in
             let ext=if signed then "sext" else "zext" in let a=fresh() and b=fresh() and sum=fresh() and narrowed=fresh() and restored=fresh() and overflow=fresh() in
             let step_type=llvm_type target (Opal_ir.expression_type step_value) in
             let step_ext=if signed then "sext" else "sext" in
             Buffer.add_string buffer(Printf.sprintf "  %s = %s %s %s to %s\n  %s = %s %s %s to %s\n  %s = add %s %s, %s\n  %s = trunc %s %s to %s\n  %s = %s %s %s to %s\n  %s = icmp ne %s %s, %s\n"
               a ext typ value wide b step_ext step_type step wide sum wide a b narrowed wide sum typ restored ext typ narrowed wide overflow wide restored sum);
             let next_name="%opal.loop.next."^string_of_int loop.loop_id in
             Buffer.add_string buffer(Printf.sprintf "  %s = add %s 0, %s\n  br i1 %s, label %%%s, label %%%s\n" next_name typ narrowed overflow exit header);
             terminated:=true
         |_->());
        if not (match loop.kind with For_loop _->true|_->false) then begin
          Buffer.add_string buffer(exit^":\n");current_block:=exit;terminated:=false
        end else begin
          Buffer.add_string buffer(exit^":\n");current_block:=exit;terminated:=false
        end;
        Hashtbl.remove loop_targets loop.loop_id;
        if is_expression then begin
          if context.target_values=[] then (terminated:=true;Buffer.add_string buffer "  unreachable\n";"")
          else let dst=Printf.sprintf "%%opal.tmp.%d" !temp in incr temp;
            let incomings=List.rev context.target_values|>List.map(fun(v,b)->Printf.sprintf "[ %s, %%%s ]" v b)|>String.concat ", " in
            Buffer.add_string buffer(Printf.sprintf "  %s = phi %s %s\n" dst (llvm_type target loop.result_type) incomings);
            llvm_type target loop.result_type^" "^dst
        end else "");
      statements fn.body;
      if not !terminated then Buffer.add_string out (if fn.result=Opal_ir.Void then "  ret void\n" else "  unreachable\n");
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
