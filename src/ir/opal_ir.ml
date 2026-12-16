(* Backend-independent, typed Opal IR. LLVM types and instructions do not belong here. *)
type value_type =
  | Signed of int
  | Unsigned of int
  | Isize
  | Usize
  | F32
  | F64
  | Bool
  | Char
  | Void
  | Region
  | Str
  | Mmio of value_type
  | Raw_pointer of value_type
  | Tuple of value_type list
  (* The target of a view of a recursive type, which is only ever read through the view. *)
  | Opaque of string
  | Array of int * value_type
  | Slice of bool * value_type
  | View of bool * value_type
  (* A data enum: a tag and one blob that the fields of every variant share. Element 0 is the
     tag; the others are the fields of every variant, in order. Each variant is its tag value and
     its field types. *)
  | Overlay of value_type * (int * value_type list) list

type effect_permission = Pure | General_effects
type unary_operator = Bitwise_not | Logical_not

type binary_operator =
  | Add
  | Subtract
  | Multiply
  | Divide
  | Remainder
  | Shift_left
  | Shift_right
  | Bitwise_and
  | Bitwise_xor
  | Bitwise_or
  | Equal
  | Not_equal
  | Less_than
  | Less_equal
  | Greater_than
  | Greater_equal
  | Logical_and
  | Logical_or

type assignment_operator =
  | Set
  | Add_assign
  | Subtract_assign
  | Multiply_assign
  | Divide_assign
  | Remainder_assign
  | Bitwise_and_assign
  | Bitwise_or_assign
  | Bitwise_xor_assign
  | Shift_left_assign
  | Shift_right_assign

type conversion_policy = Safe_conversion | Wrap_conversion | Saturate_conversion | Bits_conversion

type expression =
  | Integer_constant of { negative : bool; digits : string; typ : value_type; span : Opal_span.t }
  | Float_constant of { spelling : string; typ : value_type; span : Opal_span.t }
  | Boolean_constant of { value : bool; span : Opal_span.t }
  (* The all-zero value of a type: the filler of the unused parts of an enum. *)
  | Zero_value of { typ : value_type; span : Opal_span.t }
  | Character_constant of { scalar : int; span : Opal_span.t }
  | Unary_negate of { operand : expression; typ : value_type; span : Opal_span.t }
  | Unary of {
      operator : unary_operator;
      operand : expression;
      typ : value_type;
      span : Opal_span.t;
    }
  | Binary of {
      left : expression;
      operator : binary_operator;
      right : expression;
      typ : value_type;
      span : Opal_span.t;
    }
  | Parameter of { name : string; typ : value_type; span : Opal_span.t }
  | Local_variable of { id : int; name : string; typ : value_type; span : Opal_span.t }
  | Call of {
      callee : string;
      arguments : call_argument list;
      typ : value_type;
      span : Opal_span.t;
    }
  | Debug_print of { format : string; arguments : expression list; span : Opal_span.t }
  | Debug_read_i32 of Opal_span.t
  | Convert of {
      policy : conversion_policy;
      operand : expression;
      target_type : value_type;
      span : Opal_span.t;
    }
  | Conditional of conditional
  | Loop_expression of loop
  (* [evaluation] lists the positions of [elements] in the order they run; empty means in order. *)
  | Tuple_construct of {
      elements : expression list;
      evaluation : int list;
      typ : value_type;
      span : Opal_span.t;
    }
  | Tuple_element of { tuple : expression; index : int; typ : value_type; span : Opal_span.t }
  | Array_construct of { elements : expression list; typ : value_type; span : Opal_span.t }
  | Array_repeat of { element : expression; count : int; typ : value_type; span : Opal_span.t }
  | Array_index of { array : expression; index : expression; typ : value_type; span : Opal_span.t }
  | Array_length of { array : expression; length : int; span : Opal_span.t }
  | Slice_make of {
      base : expression;
      lower : expression option;
      upper : expression option;
      inclusive : bool;
      typ : value_type;
      span : Opal_span.t;
    }
  | Slice_length of { slice : expression; span : Opal_span.t }
  | View_make of { place : expression; typ : value_type; span : Opal_span.t }
  | Region_op of {
      op : region_op;
      arguments : call_argument list;
      typ : value_type;
      span : Opal_span.t;
    }
  | Hardware_op of {
      op : hardware_op;
      arguments : call_argument list;
      typ : value_type;
      span : Opal_span.t;
    }
  | String_constant of { text : string; span : Opal_span.t }
  | String_op of {
      op : string_op;
      arguments : call_argument list;
      typ : value_type;
      span : Opal_span.t;
    }
  | Deref of { view : expression; typ : value_type; span : Opal_span.t }

and string_op = Str_bytes | Str_concat | Str_char_at | Str_boundary

and hardware_op =
  | Mmio_map
  | Mmio_read
  | Mmio_write
  | Memory_fence
  | Port_in
  | Port_out
  | Null_pointer
  | Slice_pointer

and region_op =
  | Region_new
  | Region_with_capacity
  | Region_from_buffer
  | Region_reset
  | Region_free
  | Region_alloc
  | Region_alloc_slice

and conditional_branch = {
  condition : expression option;
  body : statement list;
  result : expression option;
  span : Opal_span.t;
}

and conditional = {
  branches : conditional_branch list;
  typ : value_type;
  is_expression : bool;
  conditional_span : Opal_span.t;
}

and loop_kind =
  | Infinite_loop
  | While_loop of expression
  | For_loop of {
      item_id : int;
      item_name : string;
      item_type : value_type;
      start_value : expression;
      inclusive : bool;
      end_value : expression;
      step_value : expression;
    }

and loop = {
  loop_id : int;
  label : string option;
  kind : loop_kind;
  loop_body : statement list;
  loop_is_expression : bool;
  result_type : value_type;
  loop_span : Opal_span.t;
}

and statement =
  | Return of expression option * Opal_span.t
  | Expression of expression * Opal_span.t
  | Block of statement list * Opal_span.t
  | Define_local of {
      id : int;
      name : string;
      kind : Opal_ast.binding_kind;
      typ : value_type;
      initial_value : expression option;
      span : Opal_span.t;
    }
  | Assign_local of {
      id : int;
      path : path_step list;
      name : string;
      operator : assignment_operator;
      value : expression;
      typ : value_type;
      span : Opal_span.t;
    }
  | If of conditional
  | Loop of loop
  | Break of { target_id : int; value : expression option; span : Opal_span.t }
  | Continue of { target_id : int; span : Opal_span.t }

(* One step from a local to the element an assignment writes: a tuple field or an array element. *)
and path_step = Path_field of int | Path_index of expression | Path_deref
and call_argument = { mutable_argument : bool; value : expression }

type parameter = {
  name : string;
  typ : value_type;
  mutable_parameter : bool;
  owned_parameter : bool; (* a [move] parameter: a by-value local the function may assign *)
  local_id : int;
  span : Opal_span.t;
}

type function_ = {
  name : string;
  permission : effect_permission;
  parameters : parameter list;
  result : value_type;
  is_external : bool; (* declared here and defined elsewhere (C ABI): no body *)
  body : statement list;
  span : Opal_span.t;
}

type module_ = function_ list

type local_state = {
  local_type : value_type;
  local_kind : Opal_ast.binding_kind;
  mutable local_initialized : bool;
}

type active_loop = { active_loop : loop; active_has_break : bool ref }

let expression_type = function
  | Integer_constant { typ; _ }
  | Float_constant { typ; _ }
  | Zero_value { typ; _ }
  | Parameter { typ; _ }
  | Local_variable { typ; _ }
  | Call { typ; _ }
  | Unary_negate { typ; _ }
  | Unary { typ; _ }
  | Tuple_construct { typ; _ }
  | Tuple_element { typ; _ }
  | Array_construct { typ; _ }
  | Array_repeat { typ; _ }
  | Array_index { typ; _ }
  | Slice_make { typ; _ }
  | View_make { typ; _ }
  | Region_op { typ; _ }
  | String_op { typ; _ }
  | Hardware_op { typ; _ }
  | Deref { typ; _ }
  | Binary { typ; _ } ->
      typ
  | Debug_print _ -> Void
  | Array_length _ | Slice_length _ -> Usize
  | Debug_read_i32 _ -> Signed 32
  | Convert { target_type; _ } -> target_type
  | Conditional { typ; _ } -> typ
  | Loop_expression loop -> loop.result_type
  | Boolean_constant _ -> Bool
  | Character_constant _ -> Char
  | String_constant _ -> Str

(* The type an [Opaque] name stands for, filled in by lowering. *)
let opaque_definitions : (string, value_type) Hashtbl.t = Hashtbl.create 8

let resolve_opaque = function
  | Opaque name as typ -> (
      match Hashtbl.find_opt opaque_definitions name with Some defined -> defined | None -> typ)
  | typ -> typ

(* The elements of a tuple or of an [Overlay]: the tag, then the fields of every variant. *)
let tuple_like_elements = function
  | Tuple elements -> Some elements
  | Overlay (tag, variants) -> Some (tag :: List.concat_map snd variants)
  | _ -> None

(* An enum of two variants, one without data and one holding a single [view] or [bool], needs no
   tag of its own: a view is never null and a bool is never 2, so those values stand for the
   variant without data. Gives the discriminant of the variant without data, that of the other
   one and the type of its field. *)
let niche_of = function
  | Overlay (_, [ (empty, []); (full, [ ((View _ | Bool) as field) ]) ])
  | Overlay (_, [ (full, [ ((View _ | Bool) as field) ]); (empty, []) ]) ->
      Some (empty, full, field)
  | _ -> None

let rec overlay_blob ~bits variants =
  let fields_layout fields =
    let align = List.fold_left (fun a e -> max a (snd (layout ~bits e))) 1 fields in
    let total =
      List.fold_left
        (fun offset e ->
          let size, alignment = layout ~bits e in
          ((offset + alignment - 1) / alignment * alignment) + size)
        0 fields
    in
    (total, align)
  in
  let align = ref 1 and size = ref 0 in
  List.iter
    (fun (_, fields) ->
      let total, a = fields_layout fields in
      align := max !align a;
      size := max !size total)
    variants;
  let align = min !align 16 in
  (align, (!size + align - 1) / align * align)

(* Size and alignment of a value in memory, with the padding of a struct-like layout. *)
and layout ~bits (typ : value_type) =
  let pointer = bits / 8 in
  match typ with
  | Signed n | Unsigned n ->
      let bytes = max 1 (n / 8) in
      (bytes, min bytes 16)
  | Isize | Usize | Region | View _ | Mmio _ | Raw_pointer _ -> (pointer, pointer)
  | F32 -> (4, 4)
  | F64 -> (8, 8)
  | Bool -> (1, 1)
  | Char -> (4, 4)
  | Void | Opaque _ -> (0, 1)
  | Tuple elements ->
      let align = List.fold_left (fun a e -> max a (snd (layout ~bits e))) 1 elements in
      let total =
        List.fold_left
          (fun offset e ->
            let size, alignment = layout ~bits e in
            ((offset + alignment - 1) / alignment * alignment) + size)
          0 elements
      in
      ((total + align - 1) / align * align, align)
  | Array (n, element) ->
      let size, alignment = layout ~bits element in
      (n * size, alignment)
  | Slice _ | Str -> (2 * pointer, pointer)
  | Overlay _ as overlay when niche_of overlay <> None -> (
      match niche_of overlay with Some (_, _, Bool) -> (1, 1) | _ -> (pointer, pointer))
  | Overlay (tag, variants) ->
      let tag_size, tag_align = layout ~bits tag in
      let blob_align, blob_size = overlay_blob ~bits variants in
      let align = max tag_align blob_align in
      let offset = (tag_size + blob_align - 1) / blob_align * blob_align in
      let total = offset + blob_size in
      ((total + align - 1) / align * align, align)

let rec value_type_name = function
  | Signed n -> "i" ^ string_of_int n
  | Unsigned n -> "u" ^ string_of_int n
  | Isize -> "isize"
  | Usize -> "usize"
  | F32 -> "f32"
  | F64 -> "f64"
  | Bool -> "bool"
  | Char -> "char"
  | Void -> "void"
  | Region -> "Region"
  | Str -> "str"
  | Mmio target -> "mmio " ^ value_type_name target
  | Raw_pointer target -> "raw_ptr " ^ value_type_name target
  | Tuple types -> "(" ^ String.concat ", " (List.map value_type_name types) ^ ")"
  | Array (length, element) -> "[" ^ string_of_int length ^ "]" ^ value_type_name element
  | Slice (mutable_view, element) ->
      (if mutable_view then "mut []" else "[]") ^ value_type_name element
  | View (mutable_view, target) ->
      (if mutable_view then "mut view " else "view ") ^ value_type_name target
  | Overlay _ -> "enum"
  | Opaque name -> name

let verify ?(pointer_bits = Sys.word_size) (module_ : module_) =
  let errors = ref [] in
  let error message = errors := message :: !errors in
  let functions = Hashtbl.create (List.length module_) in
  let active_loops = ref [] in
  let loop_divergence = Hashtbl.create 16 in
  let valid_integer = function
    | Signed (8 | 16 | 32 | 64 | 128) | Unsigned (8 | 16 | 32 | 64 | 128) | Isize | Usize -> true
    | _ -> false
  in
  let valid_float = function F32 | F64 -> true | _ -> false in
  let rec valid_type = function
    | Void -> true
    | Tuple elements -> List.length elements >= 1 && List.for_all valid_type elements
    | Overlay (tag, variants) ->
        valid_type tag && List.for_all (fun (_, fields) -> List.for_all valid_type fields) variants
    | Array (length, element) -> length >= 0 && valid_type element
    | Slice (_, element) -> valid_type element
    | View (_, target) -> valid_type target
    | Opaque _ -> true
    | Region | Str -> true
    | Mmio target | Raw_pointer target -> valid_type target
    | typ -> valid_integer typ || valid_float typ || typ = Bool || typ = Char
  in
  let rec supports_equality = function
    | Str -> true
    | Tuple elements -> List.for_all supports_equality elements
    | Overlay (tag, variants) -> List.for_all supports_equality (tag :: List.concat_map snd variants)
    | Array (_, element) | Slice (_, element) -> supports_equality element
    | Void -> true
    | typ -> valid_integer typ || valid_float typ || typ = Bool || typ = Char
  in
  let rec element_at typ path =
    match (typ, path) with
    | _, [] -> Some typ
    | (Tuple _ | Overlay _), Path_field index :: rest -> (
        match tuple_like_elements typ with
        | Some elements when index >= 0 && index < List.length elements ->
            element_at (List.nth elements index) rest
        | _ -> None)
    | (Array (_, element) | Slice (_, element)), Path_index _ :: rest -> element_at element rest
    | View (_, target), Path_deref :: rest -> element_at (resolve_opaque target) rest
    | _ -> None
  in
  let rec place_root = function
    | Local_variable _ -> true
    | Tuple_element { tuple; _ } -> place_root tuple
    | Array_index { array; _ } -> place_root array
    | Deref _ -> true
    | _ -> false
  in
  let numeric_width = function
    | Signed n | Unsigned n -> Some n
    | Isize | Usize -> Some pointer_bits
    | F32 -> Some 32
    | F64 -> Some 64
    | _ -> None
  in
  let numeric typ = valid_integer typ || valid_float typ in
  let rec constant_integer = function
    | Integer_constant { negative; digits; _ } -> Some (negative, digits)
    | Unary_negate { operand; _ } ->
        Option.map
          (fun (negative, digits) -> ((not negative) && digits <> "0", digits))
          (constant_integer operand)
    | Binary { left; operator; right; _ } -> (
        match (constant_integer left, constant_integer right) with
        | Some a, Some b -> (
            try
              Some
                (match operator with
                | Add -> Opal_integer.signed_add a b
                | Subtract -> Opal_integer.signed_sub a b
                | Multiply -> Opal_integer.signed_multiply a b
                | Divide -> fst (Opal_integer.signed_divide a b)
                | Remainder -> snd (Opal_integer.signed_divide a b)
                | _ -> raise Exit)
            with _ -> None)
        | _ -> None)
    | _ -> None
  in
  if pointer_bits <> 32 && pointer_bits <> 64 then error "IR pointer width must be 32 or 64 bits";
  let ast_primitive_type = function
    | Signed n -> Opal_ast.Signed n
    | Unsigned n -> Opal_ast.Unsigned n
    | Isize -> Opal_ast.Signed pointer_bits
    | Usize -> Opal_ast.Unsigned pointer_bits
    | _ -> assert false
  in
  List.iter
    (fun fn ->
      if Hashtbl.mem functions fn.name then error ("duplicate IR function '" ^ fn.name ^ "'")
      else Hashtbl.add functions fn.name fn)
    module_;
  (match Hashtbl.find_opt functions "main" with
  | None -> error "IR module has no main function"
  | Some fn ->
      if fn.permission <> General_effects then error "IR main must permit general effects";
      if fn.parameters <> [] then error "IR main must not have parameters";
      if fn.result <> Unsigned 8 then error "IR main must return u8");
  let rec verify_expr fn parameters locals = function
    | Integer_constant { typ; negative; digits; span } -> (
        if not (valid_integer typ) then error "integer constant has a non-integer type"
        else
          try
            let literal = { Opal_ast.negative; digits; span } in
            if not (Opal_integer.literal_fits (ast_primitive_type typ) literal) then
              error "integer constant is outside its declared type range"
          with _ -> error "integer constant has malformed digits")
    | Float_constant { typ; spelling; _ } -> (
        if not (valid_float typ) then error "float constant has a non-float type"
        else if not (List.mem spelling [ "NAN"; "INFINITY"; "NEG_INFINITY" ]) then
          try
            let finite =
              match typ with
              | F32 -> Opal_float.f32_finite (Opal_float.f32_bits spelling)
              | F64 -> Opal_float.f64_finite (Opal_float.f64_bits spelling)
              | _ -> false
            in
            if not finite then error "float constant is not finite"
          with _ -> error "float constant has invalid spelling")
    | Boolean_constant _ | String_constant _ -> ()
    | Zero_value { typ; _ } -> if not (valid_type typ) then error "zero value has an invalid type"
    | Character_constant { scalar; _ } ->
        if scalar < 0 || scalar > 0x10ffff || (scalar >= 0xd800 && scalar <= 0xdfff) then
          error "character constant is not a Unicode scalar value"
    | Unary_negate { operand; typ; _ } ->
        verify_expr fn parameters locals operand;
        if
          not
            (match typ with
            | Signed (8 | 16 | 32 | 64 | 128) | Isize | F32 | F64 -> true
            | _ -> false)
        then error "unary negation has an invalid operand type";
        if not (valid_integer typ || valid_float typ) then
          error "unary negation has a non-numeric operand";
        if expression_type operand <> typ then error "unary negation changes operand type"
    | Parameter { name; typ; _ } -> (
        if not (valid_type typ) then error ("IR parameter '" ^ name ^ "' has an invalid type");
        match Hashtbl.find_opt parameters name with
        | None -> error ("IR function '" ^ fn.name ^ "' references unknown parameter '" ^ name ^ "'")
        | Some declared when declared <> typ ->
            error ("IR parameter type mismatch for '" ^ name ^ "'")
        | Some _ -> ())
    | Local_variable { id; typ; name; _ } -> (
        if not (valid_type typ) then error ("IR local '" ^ name ^ "' has an invalid type");
        match Hashtbl.find_opt locals id with
        | None ->
            error
              (Printf.sprintf "IR function '%s' references local '%s' before its definition" fn.name
                 name)
        | Some local ->
            if local.local_type <> typ then
              error (Printf.sprintf "IR local type mismatch for '%s'" name);
            if not local.local_initialized then
              error (Printf.sprintf "IR local '%s' is read before initialization" name))
    | Unary { operator; operand; typ; _ } ->
        verify_expr fn parameters locals operand;
        let actual = expression_type operand in
        (match operator with
        | Bitwise_not
          when not (match actual with Signed _ | Unsigned _ | Isize | Usize -> true | _ -> false) ->
            error "bitwise-not has a non-integer operand"
        | Logical_not when actual <> Bool -> error "logical-not has a non-bool operand"
        | _ -> ());
        if operator = Logical_not && typ <> Bool then error "logical-not result is not bool";
        if operator = Bitwise_not && typ <> actual then error "bitwise-not changes operand type"
    | Binary { left; operator; right; typ; _ } -> (
        verify_expr fn parameters locals left;
        verify_expr fn parameters locals right;
        let l = expression_type left and r = expression_type right in
        let comparison =
          match operator with
          | Equal | Not_equal | Less_than | Less_equal | Greater_than | Greater_equal | Logical_and
          | Logical_or ->
              true
          | _ -> false
        in
        if match operator with Shift_left | Shift_right -> false | _ -> l <> r then
          error "binary operands have mismatched types";
        if comparison && typ <> Bool then error "comparison/logical result is not bool";
        if (not comparison) && typ <> l then error "binary result type differs from left operand";
        match operator with
        | (Logical_and | Logical_or) when l <> Bool || r <> Bool ->
            error "logical operator has non-bool operand"
        | (Add | Subtract | Multiply | Divide) when not (valid_integer l || valid_float l) ->
            error "arithmetic operator has a non-numeric operand"
        | Remainder when not (valid_integer l) -> error "remainder has a non-integer operand"
        | (Bitwise_and | Bitwise_xor | Bitwise_or) when not (valid_integer l) ->
            error "bitwise operator has a non-integer operand"
        | (Equal | Not_equal) when not (supports_equality l && l <> Void) ->
            error "equality operator has an unsupported operand"
        | (Less_than | Less_equal | Greater_than | Greater_equal)
          when not (valid_integer l || valid_float l || l = Char || l = Str) ->
            error "ordering operator has an unsupported operand"
        | (Shift_left | Shift_right) when not (valid_integer l) ->
            error "shift has non-integer left operand"
        | (Shift_left | Shift_right)
          when not
                 (valid_integer r
                 && ((match r with Unsigned _ | Usize -> true | _ -> false)
                    ||
                    match right with
                    | Integer_constant { negative = false; _ } -> true
                    | _ -> false)) ->
            error "shift count must be unsigned or a nonnegative integer literal"
        | _ -> ())
    | Call { callee; arguments; typ; _ } -> (
        List.iter (fun argument -> verify_expr fn parameters locals argument.value) arguments;
        match Hashtbl.find_opt functions callee with
        | None -> error ("IR call references unknown function '" ^ callee ^ "'")
        | Some target ->
            if List.length arguments <> List.length target.parameters then
              error ("IR call to '" ^ callee ^ "' has incorrect arity");
            List.iteri
              (fun i arg ->
                if i < List.length target.parameters then (
                  let param = List.nth target.parameters i in
                  let actual = expression_type arg.value in
                  if actual <> param.typ then
                    error ("IR call to '" ^ callee ^ "' has an argument type mismatch");
                  if arg.mutable_argument <> param.mutable_parameter then
                    error ("IR call to '" ^ callee ^ "' has an argument mode mismatch");
                  if arg.mutable_argument && not (place_root arg.value) then
                    error "IR mutable argument is not a mutable local slot"))
              arguments;
            if typ <> target.result then error ("IR call result type mismatch for '" ^ callee ^ "'");
            if fn.permission = Pure && target.permission = General_effects then
              error "pure IR function calls an effectful function")
    | Debug_print { format; arguments; span } ->
        if fn.permission = Pure then error "pure IR function calls debug_print";
        List.iter (verify_expr fn parameters locals) arguments;
        (match Opal_debug_format.parse format with
        | Error message -> error ("invalid debug_print format: " ^ message)
        | Ok (_, holes) when holes <> List.length arguments ->
            error "debug_print format argument count mismatch"
        | Ok _ -> ());
        List.iter
          (fun argument ->
            match expression_type argument with
            | (Signed n | Unsigned n) when n <= 64 -> ()
            | Isize | Usize | F32 | F64 | Bool | Char | Str -> ()
            | typ -> error ("debug_print has unsupported value type " ^ value_type_name typ))
          arguments;
        ignore span
    | Debug_read_i32 _ -> if fn.permission = Pure then error "pure IR function calls debug_read_i32"
    | Convert { operand; target_type; policy; _ } -> (
        verify_expr fn parameters locals operand;
        if target_type = Void then error "IR conversion targets void";
        let source_type = expression_type operand in
        if
          source_type = Void
          || (not (valid_type source_type))
          || match (source_type, target_type) with Tuple _, _ | _, Tuple _ -> true | _ -> false
        then error "IR conversion has an invalid source type";
        match policy with
        | Wrap_conversion when not (valid_integer source_type && valid_integer target_type) ->
            error "wrap conversion requires integer types"
        | Bits_conversion
          when not
                 (numeric source_type && numeric target_type
                 && numeric_width source_type = numeric_width target_type) ->
            error "bits conversion requires same-width numeric types"
        | Saturate_conversion when not (numeric source_type && numeric target_type) ->
            error "saturate conversion requires numeric types"
        | _ -> ())
    | Conditional { branches; typ; conditional_span; is_expression } ->
        if not is_expression then error "if statement is represented as an expression";
        if not (valid_type typ) then error "conditional expression has an invalid result type";
        if branches = [] then error "conditional expression has no branches";
        (match branches with
        | { condition = None; _ } :: _ when List.length branches > 1 ->
            error "conditional expression starts with else"
        | _ -> ());
        let has_else =
          match List.rev branches with { condition = None; _ } :: _ -> true | _ -> false
        in
        if not has_else then error "if expression requires a final else branch";
        List.iteri
          (fun index branch ->
            if branch.condition = None && index <> List.length branches - 1 then
              error "else branch is not final in conditional expression IR";
            Option.iter
              (fun condition ->
                verify_expr fn parameters locals condition;
                if expression_type condition <> Bool then
                  error "conditional expression has a non-bool condition")
              branch.condition;
            let branch_locals = Hashtbl.copy locals in
            let diverges = verify_statements fn parameters branch_locals false branch.body in
            Option.iter
              (fun value ->
                verify_expr fn parameters branch_locals value;
                if expression_type value <> typ then error "conditional branch result type mismatch";
                if diverges then error "diverging conditional branch must not also have a result")
              branch.result;
            if branch.result = None && not diverges then
              error "continuing conditional expression branch has no result")
          branches;
        ignore conditional_span
    | Tuple_construct { elements; typ; _ } -> (
        List.iter (verify_expr fn parameters locals) elements;
        match match tuple_like_elements typ with Some types -> Some types | None -> None with
        | Some types when List.length types = List.length elements ->
            if List.map expression_type elements <> types then
              error "tuple construction has element types that differ from the tuple type"
        | _ -> error "tuple construction has a non-tuple type")
    | Tuple_element { tuple; index; typ; _ } -> (
        verify_expr fn parameters locals tuple;
        match tuple_like_elements (expression_type tuple) with
        | Some types ->
            if index < 0 || index >= List.length types then
              error "tuple element index is outside the tuple"
            else if List.nth types index <> typ then error "tuple element type mismatch"
        | _ -> error "tuple element access on a non-tuple value")
    | Array_construct { elements; typ; _ } -> (
        List.iter (verify_expr fn parameters locals) elements;
        match typ with
        | Array (length, element) when length = List.length elements ->
            if List.exists (fun e -> expression_type e <> element) elements then
              error "array construction has element types that differ from the array type"
        | _ -> error "array construction has a mismatched array type")
    | Array_repeat { element; count; typ; _ } -> (
        verify_expr fn parameters locals element;
        match typ with
        | Array (length, element_type) when length = count && count >= 0 ->
            if expression_type element <> element_type then
              error "array repetition has an element type that differs from the array type"
        | _ -> error "array repetition has a mismatched array type")
    | Array_index { array; index; typ; _ } -> (
        verify_expr fn parameters locals array;
        verify_expr fn parameters locals index;
        if expression_type index <> Usize then error "array index is not usize";
        match expression_type array with
        | Array (_, element) | Slice (_, element) ->
            if element <> typ then error "array element type mismatch"
        | _ -> error "array index on a non-array value")
    | Slice_make { base; lower; upper; typ; _ } -> (
        verify_expr fn parameters locals base;
        List.iter
          (function
            | Some bound ->
                verify_expr fn parameters locals bound;
                if expression_type bound <> Usize then error "slice bound is not usize"
            | None -> ())
          [ lower; upper ];
        match (expression_type base, typ) with
        | (Array (_, element) | Slice (_, element)), Slice (_, result) ->
            if element <> result then error "slice element type mismatch"
        | Str, Str -> ()
        | _ -> error "slicing needs an array or a slice and produces a slice")
    | Slice_length { slice; _ } -> (
        verify_expr fn parameters locals slice;
        match expression_type slice with
        | Slice _ | Str -> ()
        | _ -> error "slice length of a non-slice value")
    | Region_op { op; arguments; typ; _ } -> (
        List.iter (fun argument -> verify_expr fn parameters locals argument.value) arguments;
        let types = List.map (fun argument -> expression_type argument.value) arguments in
        let mutable_modes = List.map (fun argument -> argument.mutable_argument) arguments in
        if fn.permission = Pure then error "pure IR function uses a region";
        let shape ok = if not ok then error "IR region operation has the wrong arguments" in
        match (op, types, mutable_modes) with
        | Region_new, [], _ -> shape (typ = Region)
        | Region_with_capacity, [ Usize ], _ -> shape (typ = Region)
        | Region_from_buffer, [ Slice (_, Unsigned 8) ], _ -> shape (typ = Region)
        | Region_reset, [ Region ], [ true ] -> shape (typ = Void)
        | Region_free, [ Region ], [ false ] -> shape (typ = Void)
        | Region_alloc, [ Region; value ], [ true; false ] ->
            shape (valid_type value && typ = View (false, value))
        | Region_alloc_slice, [ Region; Usize; value ], [ true; false; false ] ->
            shape (valid_type value && typ = Slice (false, value))
        | _ -> shape false)
    | String_op { op; arguments; typ; _ } -> (
        List.iter (fun argument -> verify_expr fn parameters locals argument.value) arguments;
        let types = List.map (fun argument -> expression_type argument.value) arguments in
        let shape ok = if not ok then error "IR string operation has the wrong arguments" in
        match (op, types) with
        | Str_bytes, [ Str ] -> shape (typ = Slice (false, Unsigned 8))
        | Str_char_at, [ Str; Usize ] -> shape (typ = Char)
        | Str_boundary, [ Str; Usize ] -> shape (typ = Bool)
        | Str_concat, [ Region; Str; Str ] ->
            if fn.permission = Pure then error "pure IR function allocates a string";
            shape (typ = Str)
        | _ -> shape false)
    | Hardware_op { op; arguments; typ; _ } -> (
        List.iter (fun argument -> verify_expr fn parameters locals argument.value) arguments;
        let types = List.map (fun argument -> expression_type argument.value) arguments in
        if fn.permission = Pure then error "pure IR function uses a hardware operation";
        let shape ok = if not ok then error "IR hardware operation has the wrong arguments" in
        match (op, types) with
        | Mmio_map, [ Usize ] -> shape (match typ with Mmio t -> valid_integer t | _ -> false)
        | Mmio_read, [ Mmio t ] -> shape (typ = t)
        | Mmio_write, [ Mmio t; value ] -> shape (value = t && typ = Void)
        | Memory_fence, [] -> shape (typ = Void)
        | Port_in, [ Unsigned 16 ] ->
            shape (typ = Unsigned 8 || typ = Unsigned 16 || typ = Unsigned 32)
        | Port_out, [ Unsigned 16; Unsigned (8 | 16 | 32) ] -> shape (typ = Void)
        | Null_pointer, [] -> shape (match typ with Raw_pointer _ -> true | _ -> false)
        | Slice_pointer, [ (Slice (_, e) | View (_, e)) ] ->
            shape (match typ with Raw_pointer t -> t = e | _ -> false)
        | Slice_pointer, [ Str ] -> shape (typ = Raw_pointer (Unsigned 8))
        | _ -> shape false)
    | View_make { place; typ; _ } -> (
        verify_expr fn parameters locals place;
        match typ with
        | View (_, target) ->
            if expression_type place <> resolve_opaque target then error "view target type mismatch"
        | _ -> error "view creation must produce a view type")
    | Deref { view; typ; _ } -> (
        verify_expr fn parameters locals view;
        match expression_type view with
        | View (_, target) -> if resolve_opaque target <> typ then error "dereference type mismatch"
        | _ -> error "dereference of a non-view value")
    | Array_length { array; length; _ } -> (
        verify_expr fn parameters locals array;
        match expression_type array with
        | Array (n, _) -> if n <> length then error "array length mismatch"
        | _ -> error "array length of a non-array value")
    | Loop_expression loop ->
        if not loop.loop_is_expression then error "loop statement is represented as an expression";
        if match loop.kind with Infinite_loop -> false | _ -> true then
          error "only an infinite loop can be an expression";
        if (not (valid_type loop.result_type)) || loop.result_type = Void then
          error "loop expression has an invalid result type";
        ignore (verify_loop fn parameters locals loop)
  and verify_loop fn parameters locals loop =
    let saved_loops = !active_loops in
    if List.exists (fun active -> active.active_loop.loop_id = loop.loop_id) saved_loops then
      error "IR reuses an active loop ID";
    (match loop.label with
    | Some label when List.exists (fun active -> active.active_loop.label = Some label) saved_loops
      ->
        error "IR shadows an active loop label"
    | _ -> ());
    let context = { active_loop = loop; active_has_break = ref false } in
    active_loops := context :: saved_loops;
    let loop_locals = Hashtbl.copy locals in
    (match loop.kind with
    | While_loop condition ->
        verify_expr fn parameters locals condition;
        if expression_type condition <> Bool then error "while loop condition is not bool"
    | For_loop range ->
        verify_expr fn parameters locals range.start_value;
        verify_expr fn parameters locals range.end_value;
        verify_expr fn parameters locals range.step_value;
        if expression_type range.start_value <> expression_type range.end_value then
          error "for loop bounds have different types";
        if not (valid_integer (expression_type range.start_value)) then
          error "for loop bounds are not integers";
        if range.item_type <> expression_type range.start_value then
          error "for loop item type differs from its bounds";
        let expected_step =
          match expression_type range.start_value with
          | Unsigned n -> Signed n
          | Usize -> Isize
          | typ -> typ
        in
        if expression_type range.step_value <> expected_step then
          error "for loop step has the wrong signed integer type";
        (match constant_integer range.step_value with
        | Some (_, "0") -> error "for loop step is zero"
        | _ -> ());
        if range.item_id >= 0 then
          Hashtbl.replace loop_locals range.item_id
            {
              local_type = range.item_type;
              local_kind = Opal_ast.Immutable;
              local_initialized = true;
            }
    | Infinite_loop -> ());
    ignore
      (Fun.protect
         ~finally:(fun () -> active_loops := saved_loops)
         (fun () -> verify_statements fn parameters loop_locals false loop.loop_body));
    let known_true =
      match loop.kind with While_loop (Boolean_constant { value = true; _ }) -> true | _ -> false
    in
    let diverges =
      (loop.kind = Infinite_loop && not !(context.active_has_break))
      || (known_true && not !(context.active_has_break))
    in
    Hashtbl.replace loop_divergence loop.loop_id diverges;
    diverges
  and verify_statements fn parameters locals unreachable statements =
    let terminated = ref false in
    List.iter
      (fun statement ->
        if not !terminated then
          match statement with
          | Return (value, _) ->
              (match (value, fn.result) with
              | None, Void -> ()
              | None, _ -> error ("missing return value in IR function '" ^ fn.name ^ "'")
              | Some _, Void -> error "void IR function returns a value"
              | Some value, _ ->
                  verify_expr fn parameters locals value;
                  let typ = expression_type value in
                  if typ <> fn.result then
                    error ("return type mismatch in IR function '" ^ fn.name ^ "'"));
              terminated := true
          | Expression
              (((Call _ | Debug_print _ | Region_op _ | Hardware_op _ | String_op _) as value), _)
            ->
              verify_expr fn parameters locals value
          | Expression (_, _) ->
              error ("non-void expression used as a statement in IR function '" ^ fn.name ^ "'")
          | Block (body, _) ->
              let nested = Hashtbl.copy locals in
              if verify_statements fn parameters nested (unreachable || !terminated) body then
                terminated := true;
              Hashtbl.iter
                (fun id local ->
                  match Hashtbl.find_opt nested id with
                  | Some nested_local -> local.local_initialized <- nested_local.local_initialized
                  | None -> ())
                locals
          | Define_local { id; kind; typ; initial_value; name; _ } -> (
              if (not (valid_type typ)) || typ = Void then
                error ("IR local '" ^ name ^ "' has an invalid type");
              if Hashtbl.mem locals id then error (Printf.sprintf "duplicate IR local id %d" id);
              Option.iter (verify_expr fn parameters locals) initial_value;
              (match initial_value with
              | Some value when expression_type value <> typ ->
                  error (Printf.sprintf "IR initializer type mismatch for local '%s'" name)
              | _ -> ());
              Hashtbl.replace locals id
                { local_type = typ; local_kind = kind; local_initialized = initial_value <> None };
              match initial_value with
              | Some (Loop_expression loop)
                when Hashtbl.find_opt loop_divergence loop.loop_id = Some true ->
                  terminated := true
              | _ -> ())
          | Assign_local { id; path; operator; value; typ; name; _ } -> (
              Option.iter (verify_expr fn parameters locals) (Some value);
              List.iter
                (function
                  | Path_field _ | Path_deref -> ()
                  | Path_index index ->
                      verify_expr fn parameters locals index;
                      if expression_type index <> Usize then error "array index is not usize")
                path;
              match Hashtbl.find_opt locals id with
              | None -> error (Printf.sprintf "IR assignment references unknown local '%s'" name)
              | Some local when path <> [] ->
                  if element_at local.local_type path <> Some typ then
                    error (Printf.sprintf "IR element assignment type mismatch for local '%s'" name);
                  if
                    local.local_kind <> Opal_ast.Mutable
                    && match local.local_type with Slice _ | View _ -> false | _ -> true
                  then error (Printf.sprintf "IR element assignment requires var '%s'" name);
                  if not local.local_initialized then
                    error (Printf.sprintf "IR element assignment to uninitialized local '%s'" name);
                  if
                    expression_type value <> typ
                    && operator <> Shift_left_assign && operator <> Shift_right_assign
                  then
                    error
                      (Printf.sprintf "IR element assignment operand type mismatch for '%s'" name)
              | Some local ->
                  if local.local_type <> typ then
                    error (Printf.sprintf "IR assignment type mismatch for local '%s'" name);
                  let is_shift = operator = Shift_left_assign || operator = Shift_right_assign in
                  if (operator = Set || not is_shift) && expression_type value <> typ then
                    error (Printf.sprintf "IR assignment operand type mismatch for '%s'" name);
                  let operand_type = expression_type value in
                  (match operator with
                  | Set -> ()
                  | (Add_assign | Subtract_assign | Multiply_assign | Divide_assign)
                    when not (valid_integer typ || valid_float typ) ->
                      error "IR arithmetic assignment has a non-numeric target"
                  | Remainder_assign when not (valid_integer typ) ->
                      error "IR remainder assignment has a non-integer target"
                  | (Bitwise_and_assign | Bitwise_or_assign | Bitwise_xor_assign)
                    when not (valid_integer typ) ->
                      error "IR bitwise assignment has a non-integer target"
                  | (Shift_left_assign | Shift_right_assign) when not (valid_integer typ) ->
                      error "IR shift assignment has a non-integer target"
                  | Shift_left_assign | Shift_right_assign -> ()
                  | _ -> ());
                  if is_shift then begin
                    let valid_count =
                      match expression_type value with
                      | Unsigned _ | Usize -> true
                      | Signed _ | Isize -> (
                          match value with
                          | Integer_constant { negative = false; _ } -> true
                          | _ -> false)
                      | _ -> false
                    in
                    if not valid_count then
                      error
                        (Printf.sprintf "IR shift assignment has an invalid shift count for '%s'"
                           name)
                  end
                  else if operator <> Set && operand_type <> typ then
                    error
                      (Printf.sprintf "IR compound assignment operand type mismatch for '%s'" name);
                  (if is_shift then
                     match value with
                     | Integer_constant { negative = false; digits; _ } ->
                         let width =
                           string_of_int
                             (match typ with
                             | Signed n | Unsigned n -> n
                             | Isize | Usize -> pointer_bits
                             | _ -> 0)
                         in
                         if Opal_integer.compare digits width >= 0 then
                           error "IR constant shift count is outside the operand width"
                     | _ -> ());
                  if operator = Set then begin
                    if local.local_kind = Opal_ast.Constant then
                      error "IR attempts to assign to const"
                    else if local.local_kind = Opal_ast.Immutable && local.local_initialized then
                      error (Printf.sprintf "IR assigns val '%s' more than once" name)
                    else local.local_initialized <- true
                  end
                  else if local.local_kind <> Opal_ast.Mutable then
                    error (Printf.sprintf "IR compound assignment requires var '%s'" name)
                  else if not local.local_initialized then
                    error
                      (Printf.sprintf "IR compound assignment reads uninitialized local '%s'" name))
          | If conditional ->
              if conditional.is_expression then
                error "if expression is represented as a standalone statement";
              if conditional.typ <> Void then error "if statement has a non-void IR type";
              if conditional.branches = [] then error "if statement has no branches";
              (match conditional.branches with
              | { condition = None; _ } :: _ when List.length conditional.branches > 1 ->
                  error "if statement starts with else"
              | _ -> ());
              let initial = Hashtbl.copy locals in
              List.iteri
                (fun index branch ->
                  if branch.condition = None && index <> List.length conditional.branches - 1 then
                    error "else branch is not final in if statement IR")
                conditional.branches;
              let branch_results =
                List.map
                  (fun branch ->
                    Option.iter
                      (fun condition ->
                        verify_expr fn parameters locals condition;
                        if expression_type condition <> Bool then
                          error "if statement has a non-bool condition")
                      branch.condition;
                    let branch_locals = Hashtbl.copy locals in
                    let terminated =
                      verify_statements fn parameters branch_locals false branch.body
                    in
                    (match branch.result with
                    | Some value ->
                        verify_expr fn parameters locals value;
                        error "if statement branch has a discarded result"
                    | None -> ());
                    (branch_locals, terminated))
                  conditional.branches
              in
              let has_else =
                match List.rev conditional.branches with
                | { condition = None; _ } :: _ -> true
                | _ -> false
              in
              let continuing = List.filter (fun (_, terminated) -> not terminated) branch_results in
              let continuing = if has_else then continuing else (initial, false) :: continuing in
              if continuing = [] && has_else then terminated := true
              else
                Hashtbl.iter
                  (fun id local ->
                    let initialized =
                      List.for_all
                        (fun (state, _) ->
                          match Hashtbl.find_opt state id with
                          | Some value -> value.local_initialized
                          | None -> local.local_initialized)
                        continuing
                    in
                    local.local_initialized <- initialized)
                  locals
          | Loop loop ->
              let diverges = verify_loop fn parameters locals loop in
              if diverges then terminated := true
          | Break transfer ->
              (match
                 List.find_opt
                   (fun context -> context.active_loop.loop_id = transfer.target_id)
                   !active_loops
               with
              | None -> error "IR break references an inactive loop target"
              | Some context -> (
                  context.active_has_break := true;
                  match transfer.value with
                  | Some value ->
                      verify_expr fn parameters locals value;
                      if not context.active_loop.loop_is_expression then
                        error "IR break give targets a statement loop"
                      else if expression_type value <> context.active_loop.result_type then
                        error "IR loop break result type mismatch"
                  | None when context.active_loop.loop_is_expression ->
                      error "IR loop expression break has no value"
                  | None -> ()));
              terminated := true
          | Continue transfer ->
              if
                not
                  (List.exists
                     (fun context -> context.active_loop.loop_id = transfer.target_id)
                     !active_loops)
              then error "IR continue references an inactive loop target";
              terminated := true)
      statements;
    !terminated
  in
  List.iter
    (fun fn ->
      if not (valid_type fn.result) then
        error ("IR function '" ^ fn.name ^ "' has an invalid return type");
      let parameters = Hashtbl.create (List.length fn.parameters) in
      let locals = Hashtbl.create (List.length fn.parameters) in
      List.iter
        (fun (parameter : parameter) ->
          if not (valid_type parameter.typ) then
            error ("IR parameter '" ^ parameter.name ^ "' has an invalid type");
          if Hashtbl.mem parameters parameter.name then
            error ("duplicate IR parameter '" ^ parameter.name ^ "'");
          Hashtbl.replace parameters parameter.name parameter.typ;
          (match parameter.typ with
          | _ when parameter.owned_parameter ->
              Hashtbl.replace locals parameter.local_id
                {
                  local_type = parameter.typ;
                  local_kind = Opal_ast.Mutable;
                  local_initialized = true;
                }
          | (Slice _ | View _) when not parameter.mutable_parameter ->
              (* Elements of a mutable slice parameter are written through a slot. *)
              Hashtbl.replace locals parameter.local_id
                {
                  local_type = parameter.typ;
                  local_kind = Opal_ast.Immutable;
                  local_initialized = true;
                }
          | _ -> ());
          if parameter.mutable_parameter then begin
            if parameter.typ = Void then error "IR mutable parameter cannot have void type";
            if Hashtbl.mem locals parameter.local_id then
              error "duplicate IR local ID for mutable parameter";
            Hashtbl.replace locals parameter.local_id
              {
                local_type = parameter.typ;
                local_kind = Opal_ast.Mutable;
                local_initialized = true;
              }
          end)
        fn.parameters;
      if
        (not fn.is_external)
        && (not (verify_statements fn parameters locals false fn.body))
        && fn.result <> Void
      then error ("IR function '" ^ fn.name ^ "' can reach its end without returning"))
    module_;
  match List.rev !errors with [] -> Ok () | errors -> Error errors

let rec string_of_primitive_type = function
  | Signed n -> "i" ^ string_of_int n
  | Unsigned n -> "u" ^ string_of_int n
  | Isize -> "isize"
  | Usize -> "usize"
  | F32 -> "f32"
  | F64 -> "f64"
  | Bool -> "bool"
  | Char -> "char"
  | Void -> "void"
  | Region -> "Region"
  | Str -> "str"
  | Mmio target -> "mmio " ^ string_of_primitive_type target
  | Raw_pointer target -> "raw_ptr " ^ string_of_primitive_type target
  | Tuple types -> "(" ^ String.concat ", " (List.map string_of_primitive_type types) ^ ")"
  | Array (length, element) -> "[" ^ string_of_int length ^ "]" ^ string_of_primitive_type element
  | Slice (mutable_view, element) ->
      (if mutable_view then "mut []" else "[]") ^ string_of_primitive_type element
  | View (mutable_view, target) ->
      (if mutable_view then "mut view " else "view ") ^ string_of_primitive_type target
  | Overlay _ -> "enum"
  | Opaque name -> name
