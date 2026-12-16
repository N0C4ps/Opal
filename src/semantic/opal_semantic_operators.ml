(* Operator typing rules and constant-expression diagnostics. *)
open Opal_ast
open Opal_semantic_context

(* Equality is defined for scalars and, element by element, for tuples. *)
let rec supports_equality = function
  | Opal_ast.Tuple elements -> List.for_all supports_equality elements
  | Opal_ast.Overlay (tag, variants) ->
      List.for_all supports_equality (Opal_ast.overlay_elements tag variants)
  | Opal_ast.Array (_, element) | Opal_ast.Slice (_, element) -> supports_equality element
  | Opal_ast.Void | Opal_ast.Str -> true
  | Opal_ast.Named _ as named -> supports_equality (Opal_nominal.expand named)
  | typ ->
      Opal_semantic_type_rules.(is_integer typ || is_float typ)
      || typ = Opal_ast.Bool || typ = Opal_ast.Char

let check_operators (ctx : Opal_semantic_context.t) =
  let { report; operator_constraints; unary_operator_constraints; _ } = ctx in
  let is_integer = Opal_semantic_type_rules.is_integer in
  let is_float = Opal_semantic_type_rules.is_float in
  let resolved_type = Opal_semantic_type_rules.resolved_type in
  List.iter
    (fun (operator, left, right, _left_expr, right_expr, span) ->
      match (resolved_type left, resolved_type right) with
      | Some l, Some r when l = r ->
          let valid =
            match operator with
            | Add | Subtract | Multiply | Divide -> is_integer l || is_float l
            | Remainder -> is_integer l
            | Shift_left | Shift_right ->
                is_integer l
                && ((match r with Unsigned _ | Usize -> true | _ -> false)
                   || match right_expr with Integer literal -> not literal.negative | _ -> false)
            | Bitwise_and | Bitwise_xor | Bitwise_or -> is_integer l
            | Equal | Not_equal -> supports_equality l
            | Less_than | Less_equal | Greater_than | Greater_equal ->
                is_integer l || is_float l || l = Char || l = Str
            | Logical_and | Logical_or -> l = Bool
          in
          if not valid then
            report ~code:"T0012" ~span
              (Printf.sprintf "operator is not defined for %s operands"
                 (Opal_integer.type_to_string l))
      | Some l, Some r when match operator with Shift_left | Shift_right -> true | _ -> false ->
          if
            not
              (is_integer l
              && ((match r with Unsigned _ | Usize -> true | _ -> false)
                 || match right_expr with Integer literal -> not literal.negative | _ -> false))
          then
            report ~code:"T0012" ~span
              "shift requires an integer left operand and an unsigned integer shift count"
      | Some _, Some _ -> ()
      | _ -> ())
    !operator_constraints;
  List.iter
    (fun (operator, operand, span) ->
      match resolved_type operand with
      | Some typ when operator = Bitwise_not && not (is_integer typ) ->
          report ~code:"T0012" ~span "bitwise '~' requires an integer operand"
      | _ -> ())
    !unary_operator_constraints;
  ()

let check_compound_zero (ctx : Opal_semantic_context.t) =
  let { report; compound_zero_checks; _ } = ctx in
  let integer_constant, float_constant = Opal_semantic_constant_values.make ctx in
  List.iter
    (fun (operator, value, span, target_type) ->
      let is_zero =
        match Opal_types.resolve target_type with
        | Some (F32 | F64) -> ( match float_constant value with Some f -> f = 0. | None -> false)
        | _ -> (
            match integer_constant value with Some (_, digits) -> digits = "0" | None -> false)
      in
      if is_zero then
        report ~code:"C0001" ~span
          (if operator = Divide_assign then "division by a compile-time zero is not allowed"
           else "remainder by a compile-time zero is not allowed"))
    !compound_zero_checks;
  ()

let inspect_constants (ctx : Opal_semantic_context.t) =
  let { pointer_bits; constants; infos; report; warn; expression_types; _ } = ctx in
  let effective_integer_type = Opal_semantic_type_rules.effective_integer_type ~pointer_bits in
  let integer_constant, float_constant = Opal_semantic_constant_values.make ctx in
  let decimal_is_exact spelling =
    let s = String.concat "" (String.split_on_char '_' spelling) in
    if String.length s >= 2 && String.sub s 0 2 = "0x" then true
    else
      let mantissa, exponent =
        match String.index_opt s 'e' with
        | Some i ->
            ( String.sub s 0 i,
              try int_of_string (String.sub s (i + 1) (String.length s - i - 1)) with _ -> 0 )
        | None -> (
            match String.index_opt s 'E' with
            | Some i ->
                ( String.sub s 0 i,
                  try int_of_string (String.sub s (i + 1) (String.length s - i - 1)) with _ -> 0 )
            | None -> (s, 0))
      in
      let digits, scale =
        match String.index_opt mantissa '.' with
        | Some i ->
            ( String.sub mantissa 0 i ^ String.sub mantissa (i + 1) (String.length mantissa - i - 1),
              String.length mantissa - i - 1 - exponent )
        | None -> (mantissa, -exponent)
      in
      if String.for_all (fun c -> c = '0') digits || scale <= 0 then true
      else
        let rec divide_fives value remaining =
          if remaining = 0 then true
          else
            let n = ref 0 and result = Bytes.make (String.length value) '0' in
            for i = 0 to String.length value - 1 do
              let v = (!n * 10) + Char.code value.[i] - 48 in
              Bytes.set result i (Char.chr (48 + (v / 5)));
              n := v mod 5
            done;
            if !n <> 0 then false
            else divide_fives (Opal_integer.normalize (Bytes.to_string result)) (remaining - 1)
        in
        divide_fives digits scale
  in
  let rec inspect_constants expression =
    match expression with
    | Binary node -> (
        inspect_constants node.left;
        inspect_constants node.right;
        (match
           ( node.operator,
             Opal_types.resolve
               (Option.value ~default:(Opal_types.Primitive (Signed 32))
                  (Expression_table.find_opt expression_types node.left)),
             Opal_types.resolve
               (Option.value ~default:(Opal_types.Primitive (Signed 32))
                  (Expression_table.find_opt expression_types node.right)) )
         with
        | (Divide | Remainder), _, _
          when match integer_constant node.right with Some (_, d) -> d = "0" | _ -> false ->
            report ~code:"C0001" ~span:node.operator_span
              "division or remainder by a compile-time zero is not allowed"
        | Divide, Some (F32 | F64), Some (F32 | F64)
          when match float_constant node.right with Some f -> f = 0. | None -> false ->
            report ~code:"C0001" ~span:node.operator_span
              "floating-point division by a compile-time zero is not allowed"
        | _ -> ());
        (match
           ( node.operator,
             integer_constant node.left,
             integer_constant node.right,
             Expression_table.find_opt expression_types node.left )
         with
        | (Divide | Remainder), Some (true, left), Some (true, right), Some left_type
          when right = "1" -> (
            match Opal_types.resolve left_type with
            | Some typ -> (
                match effective_integer_type typ with
                | Some (Signed width) when left = Opal_integer.power_of_two (width - 1) ->
                    report ~code:"C0003" ~span:node.operator_span
                      "signed minimum divided or reduced by -1 overflows its result type"
                | _ -> ())
            | None -> ())
        | _ -> ());
        (match
           (integer_constant expression, Expression_table.find_opt expression_types expression)
         with
        | Some (negative, digits), Some term -> (
            match Opal_types.resolve term with
            | Some typ -> (
                match effective_integer_type typ with
                | Some effective
                  when not
                         (Opal_integer.literal_fits effective
                            { negative; digits; span = node.span }) ->
                    report ~code:"I0002" ~span:node.span
                      (Printf.sprintf "constant expression result %s does not fit %s"
                         (if negative then "-" ^ digits else digits)
                         (Opal_integer.type_to_string typ))
                | _ -> ())
            | None -> ())
        | _ -> ());
        (match
           ( node.operator,
             integer_constant node.right,
             Expression_table.find_opt expression_types node.left )
         with
        | (Shift_left | Shift_right), Some (false, count), Some left_type -> (
            match Opal_types.resolve left_type with
            | Some typ ->
                let width =
                  match effective_integer_type typ with Some (Signed n | Unsigned n) -> n | _ -> 0
                in
                if width > 0 && Opal_integer.compare count (string_of_int width) >= 0 then
                  report ~code:"C0002" ~span:node.operator_span
                    (Printf.sprintf
                       "constant shift amount %s must be smaller than the operand width (%d bits)"
                       count width)
            | None -> ())
        | _ -> ());
        match node.operator with
        | Equal | Not_equal ->
            let risky expr =
              match expr with
              | Float literal -> (
                  try
                    float_of_string (String.concat "" (String.split_on_char '_' literal.spelling))
                    <> 0.
                    && not (decimal_is_exact literal.spelling)
                  with _ -> false)
              | Binary { operator = Add | Subtract | Multiply | Divide; _ } -> true
              | _ -> false
            in
            if risky node.left || risky node.right then
              warn ~code:"F0002" ~span:node.operator_span
                "exact equality comparison may be affected by floating-point rounding"
        | _ -> ())
    | Grouped (inner, _) -> inspect_constants inner
    | Tuple_expression (elements, _) -> List.iter inspect_constants elements
    | Tuple_access (inner, _, _) | Array_length (inner, _) -> inspect_constants inner
    | Array_expression (elements, _) -> List.iter inspect_constants elements
    | Array_repeat (value, count, _) ->
        inspect_constants value;
        inspect_constants count
    | Index (array, position, _) ->
        inspect_constants array;
        inspect_constants position
    | Slice_expression { base; lower; upper; _ } ->
        inspect_constants base;
        Option.iter inspect_constants lower;
        Option.iter inspect_constants upper
    | Unary (_, inner, _) | Unary_negate (inner, _) -> inspect_constants inner
    | Convert (_, inner, _, _) -> inspect_constants inner
    | Call (_, args, _) -> List.iter inspect_constants args
    | Method_call m -> inspect_constants (method_expression m)
    | Is_expression i -> inspect_constants i.is_operand
    | Match_expression m -> inspect_constants (match_form m)
    | Enum_literal e -> List.iter inspect_constants (enum_arguments e)
    | _ -> ()
  in
  let rec inspect_statement = function
    | Nested_function _ -> ()
    | Return (Some expr, _) | Expression (expr, _) -> inspect_constants expr
    | Block (body, _) | Defer (body, _) -> List.iter inspect_statement body
    | Define declaration -> Option.iter inspect_constants declaration.binding_initializer
    | If_statement conditional ->
        List.iter
          (fun branch ->
            Option.iter inspect_constants branch.branch_condition;
            List.iter inspect_statement branch.branch_body;
            Option.iter inspect_constants branch.branch_result)
          conditional.conditional_branches
    | Loop_statement loop ->
        (match loop.loop_kind with
        | While_loop condition -> inspect_constants condition
        | For_loop r ->
            inspect_constants r.start_value;
            inspect_constants r.end_value;
            Option.iter inspect_constants r.step_value
        | Infinite_loop -> ());
        List.iter inspect_statement loop.loop_body
    | Break transfer -> Option.iter inspect_constants transfer.break_value
    | Continue _ -> ()
    | Assign assignment -> inspect_constants assignment.assignment_value
    | Define_pattern declaration -> inspect_constants declaration.pattern_initializer
    | Assign_place assignment -> inspect_constants assignment.place_value
    | Assign_tuple assignment -> inspect_constants assignment.tuple_value
    | Return (None, _) -> ()
  in
  List.iter (fun info -> List.iter inspect_statement info.declaration.body) infos;
  List.iter (fun constant -> Option.iter inspect_constants constant.binding_initializer) constants;
  ()
