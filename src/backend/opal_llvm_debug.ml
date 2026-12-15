(* The hosted debug intrinsics: [debug_print] lowers to a printf call and
   [debug_read_i32] to a call of the generated reader. *)
open Opal_llvm_text
module State = Opal_llvm_state

(* The C format string of a [debug_print], one conversion per value placeholder. *)
let c_format format arguments =
  match Opal_debug_format.parse format with
  | Error message -> failwith message
  | Ok (pieces, _) ->
      let b = Buffer.create (String.length format + 16) in
      let index = ref 0 in
      List.iter
        (function
          | Opal_debug_format.Text text ->
              String.iter
                (fun c -> if c = '%' then Buffer.add_string b "%%" else Buffer.add_char b c)
                text
          | Opal_debug_format.Hole ->
              let typ = Opal_ir.expression_type (List.nth arguments !index) in
              incr index;
              Buffer.add_string b
                (match typ with
                | Opal_ir.Signed _ | Opal_ir.Isize -> "%lld"
                | Opal_ir.Unsigned _ | Opal_ir.Usize -> "%llu"
                | Opal_ir.F32 | Opal_ir.F64 -> "%g"
                | Opal_ir.Bool -> "%s"
                | Opal_ir.Char -> "%u"
                | Opal_ir.Str -> "%.*s"
                | _ -> failwith "unsupported debug_print argument type"))
        pieces;
      Buffer.contents b

(* Registers every [debug_print] format of the module, in program order. *)
let register_formats formats module_ =
  Opal_ir_walk.iter_module
    ~expression:(function
      | Opal_ir.Debug_print { format; arguments; _ } ->
          ignore (Opal_llvm_runtime.register_debug_format formats (c_format format arguments))
      | _ -> ())
    ~statement:(fun _ -> ())
    module_

let uses_read module_ =
  Opal_ir_walk.exists_in_module
    ~expression:(function Opal_ir.Debug_read_i32 _ -> true | _ -> false)
    module_

let uses_any module_ =
  Opal_ir_walk.exists_in_module
    ~expression:(function Opal_ir.Debug_print _ | Opal_ir.Debug_read_i32 _ -> true | _ -> false)
    module_

(* [evaluate] emits an argument and returns its operand. *)
let print (st : State.t) ~evaluate format (arguments : Opal_ir.expression list) =
  let out = st.out in
  let global_pointer name length =
    let pointer = State.fresh st in
    instruction out "%s = getelementptr inbounds [%d x i8], ptr %s, i64 0, i64 0" pointer length
      name;
    pointer
  in
  let text = c_format format arguments in
  let format_pointer =
    global_pointer
      (Opal_llvm_runtime.debug_format_name st.debug_formats text)
      (String.length text + 1)
  in
  (* Every value is widened to what printf's variadic conversions read. *)
  let widen_integer ~signed width (value : operand) =
    if width = 64 then "i64 " ^ value.name
    else begin
      let dst = State.fresh st in
      instruction out "%s = %s i%d %s to i64" dst
        (if signed then "sext" else "zext")
        width value.name;
      "i64 " ^ dst
    end
  in
  let rendered =
    List.concat_map
      (fun argument ->
        let value = Option.get (evaluate argument) in
        let typ = Opal_ir.expression_type argument in
        match typ with
        | Opal_ir.Signed width -> [ widen_integer ~signed:true width value ]
        | Opal_ir.Unsigned width -> [ widen_integer ~signed:false width value ]
        | Opal_ir.Isize | Opal_ir.Usize ->
            [
              widen_integer ~signed:(typ = Opal_ir.Isize) (Opal_target.pointer_bits st.target) value;
            ]
        | Opal_ir.F32 ->
            let dst = State.fresh st in
            instruction out "%s = fpext float %s to double" dst value.name;
            [ "double " ^ dst ]
        | Opal_ir.F64 -> [ "double " ^ value.name ]
        | Opal_ir.Bool ->
            let yes = global_pointer "@.opal.debug.true" 5 in
            let no = global_pointer "@.opal.debug.false" 6 in
            let dst = State.fresh st in
            select out ~dst value.name "ptr" yes no;
            [ "ptr " ^ dst ]
        | Opal_ir.Char -> [ "i32 " ^ value.name ]
        | Opal_ir.Str ->
            (* "%.*s" reads the length as an int, then the bytes. *)
            let pointer = State.fresh st and length = State.fresh st and narrow = State.fresh st in
            extract_value st.out ~dst:pointer value 0;
            extract_value st.out ~dst:length value 1;
            let bits = Opal_target.pointer_bits st.target in
            if bits = 32 then [ "i32 " ^ length; "ptr " ^ pointer ]
            else begin
              instruction out "%s = trunc i64 %s to i32" narrow length;
              [ "i32 " ^ narrow; "ptr " ^ pointer ]
            end
        | _ -> failwith "unsupported debug_print argument type")
      arguments
  in
  let parameters =
    "ptr " ^ format_pointer ^ if rendered = [] then "" else ", " ^ String.concat ", " rendered
  in
  instruction out "call i32 (ptr, ...) @printf(%s)" parameters

let read_i32 (st : State.t) =
  let dst = State.fresh st in
  instruction st.out "%s = call i32 @opal.debug.read.i32()" dst;
  operand "i32" dst
