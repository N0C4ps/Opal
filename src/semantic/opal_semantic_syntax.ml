open Opal_ast

let expression_span = function
  | Integer literal -> literal.span
  | Float literal -> literal.span
  | Boolean (_, span)
  | Character (_, span)
  | Unary_negate (_, span)
  | Format_string (_, span)
  | Unary (_, _, span)
  | Grouped (_, span)
  | Name (_, span)
  | Call (_, _, span)
  | Float_constant (_, _, span)
  | Mut_argument (_, span)
  | Tuple_expression (_, span)
  | Tuple_access (_, _, span)
  | Field_access (_, _, span)
  | Array_expression (_, span)
  | Array_repeat (_, _, span)
  | Index (_, _, span)
  | Array_length (_, span)
  | Slice_expression { span; _ }
  | View_expression { span; _ }
  | Struct_literal { literal_span = span; _ }
  | Method_call { method_span = span; _ }
  | Enum_literal { enum_span = span; _ }
  | Is_expression { is_span = span; _ }
  | Match_expression { match_span = span; _ }
  | Deref (_, span)
  | Move_expression (_, span) ->
      span
  | If_expression conditional -> conditional.conditional_span
  | Loop_expression loop -> loop.loop_span
  | Convert (_, _, _, span) -> span
  | Binary node -> node.span

let statement_span = function
  | Return (_, s) | Block (_, s) | Expression (_, s) | Defer (_, s) -> s
  | Define d -> d.binding_span
  | Nested_function f -> f.span
  | Assign a -> a.assignment_span
  | Define_pattern d -> d.pattern_span
  | Assign_place a -> a.place_span
  | Assign_tuple a -> a.tuple_span
  | If_statement c -> c.conditional_span
  | Loop_statement loop -> loop.loop_span
  | Break b -> b.break_span
  | Continue c -> c.continue_span

(* A place is a name followed by constant tuple indices and array indices: [t.0], [a[i].1]. *)
let rec place_path = function
  | Name (name, span) -> Some (name, span, [])
  | Tuple_access (inner, index, _) ->
      Option.map
        (fun (name, span, path) -> (name, span, path @ [ Step_field index ]))
        (place_path inner)
  | Field_access (inner, field, _) ->
      Option.map
        (fun (name, span, path) -> (name, span, path @ [ Step_name field ]))
        (place_path inner)
  | Index (inner, position, _) ->
      Option.map
        (fun (name, span, path) -> (name, span, path @ [ Step_index position ]))
        (place_path inner)
  | Deref (inner, _) ->
      Option.map (fun (name, span, path) -> (name, span, path @ [ Step_deref ])) (place_path inner)
  | _ -> None

let rec constant_index = function
  | Integer { negative = false; digits; _ } -> Some digits
  | Grouped (inner, _) -> constant_index inner
  | _ -> None

(* Whether two places may share storage. Distinct constant indices are the only proof of
   separation; a computed index could name any element. *)
let rec steps_overlap first second =
  match (first, second) with
  | [], _ | _, [] -> true
  | Step_field a :: rest_a, Step_field b :: rest_b -> a = b && steps_overlap rest_a rest_b
  | Step_name a :: rest_a, Step_name b :: rest_b -> a = b && steps_overlap rest_a rest_b
  | Step_index a :: rest_a, Step_index b :: rest_b -> (
      match (constant_index a, constant_index b) with
      | Some x, Some y -> x = y && steps_overlap rest_a rest_b
      | _ -> true)
  | _ -> true

let pattern_span = function
  | Pattern_name (_, span)
  | Pattern_discard span
  | Pattern_tuple (_, span)
  | Pattern_struct (_, _, span) ->
      span

let target_span = function
  | Target_discard span | Target_tuple (_, span) -> span
  | Target_place expression -> expression_span expression

(* Whether [statements] may modify the place rooted at [name]: assignments to it or to its
   elements, and [mut] arguments that designate it. *)
let rec statements_write name statements = List.exists (statement_writes name) statements

and statement_writes name = function
  | Assign assignment ->
      assignment.assignment_name = name || expression_writes name assignment.assignment_value
  | Assign_place assignment ->
      (match place_path assignment.place with Some (root, _, _) -> root = name | None -> false)
      || expression_writes name assignment.place
      || expression_writes name assignment.place_value
  | Assign_tuple assignment ->
      let rec target_writes = function
        | Target_discard _ -> false
        | Target_tuple (parts, _) -> List.exists target_writes parts
        | Target_place place -> (
            match place_path place with Some (root, _, _) -> root = name | None -> false)
      in
      target_writes assignment.tuple_targets || expression_writes name assignment.tuple_value
  | Return (value, _) -> Option.fold ~none:false ~some:(expression_writes name) value
  | Expression (value, _) -> expression_writes name value
  | Block (body, _) | Defer (body, _) -> statements_write name body
  | Define declaration ->
      Option.fold ~none:false ~some:(expression_writes name) declaration.binding_initializer
  | Define_pattern declaration -> expression_writes name declaration.pattern_initializer
  | If_statement conditional -> conditional_writes name conditional
  | Loop_statement loop -> statements_write name loop.loop_body
  | Break transfer -> Option.fold ~none:false ~some:(expression_writes name) transfer.break_value
  | Nested_function _ | Continue _ -> false

and conditional_writes name conditional =
  List.exists
    (fun branch ->
      Option.fold ~none:false ~some:(expression_writes name) branch.branch_condition
      || statements_write name branch.branch_body
      || Option.fold ~none:false ~some:(expression_writes name) branch.branch_result)
    conditional.conditional_branches

and expression_writes name expression =
  let again = expression_writes name in
  match expression with
  | Method_call m -> again (method_expression m)
  | Enum_literal e -> List.exists again (enum_arguments e)
  | Is_expression i -> again i.is_operand
  | Match_expression m -> again (match_form m)
  | Call (_, arguments, _) ->
      List.exists
        (function
          | Mut_argument (value, _) ->
              (match place_path value with Some (root, _, _) -> root = name | None -> false)
              || again value
          | value -> again value)
        arguments
  | Grouped (inner, _)
  | Unary_negate (inner, _)
  | Unary (_, inner, _)
  | Convert (_, inner, _, _)
  | Mut_argument (inner, _)
  | Tuple_access (inner, _, _)
  | Field_access (inner, _, _)
  | Deref (inner, _)
  | Move_expression (inner, _)
  | View_expression { operand = inner; _ }
  | Array_length (inner, _) ->
      again inner
  | Binary node -> again node.left || again node.right
  | Tuple_expression (elements, _) | Array_expression (elements, _) -> List.exists again elements
  | Struct_literal { literal_fields; _ } ->
      List.exists (fun (_, value, _) -> again value) literal_fields
  | Array_repeat (value, count, _) -> again value || again count
  | Index (array, position, _) -> again array || again position
  | Slice_expression { base; lower; upper; _ } ->
      again base
      || Option.fold ~none:false ~some:again lower
      || Option.fold ~none:false ~some:again upper
  | If_expression conditional -> conditional_writes name conditional
  | Loop_expression loop -> statements_write name loop.loop_body
  | Integer _ | Float _ | Boolean _ | Character _ | Format_string _ | Name _ | Float_constant _ ->
      false

(* Whether the statements pass a [mut] argument or take a slice. The compile-time evaluator
   does not model views of storage, so such a body always runs at runtime. *)
let rec statements_use_views statements = List.exists statement_uses_views statements

and statement_uses_views = function
  | Assign assignment -> expression_uses_views assignment.assignment_value
  | Assign_place assignment ->
      expression_uses_views assignment.place || expression_uses_views assignment.place_value
  | Assign_tuple assignment -> expression_uses_views assignment.tuple_value
  | Return (value, _) -> Option.fold ~none:false ~some:expression_uses_views value
  | Expression (value, _) -> expression_uses_views value
  | Block (body, _) | Defer (body, _) -> statements_use_views body
  | Define declaration ->
      Option.fold ~none:false ~some:expression_uses_views declaration.binding_initializer
  | Define_pattern declaration -> expression_uses_views declaration.pattern_initializer
  | If_statement conditional -> conditional_uses_views conditional
  | Loop_statement loop -> statements_use_views loop.loop_body
  | Break transfer -> Option.fold ~none:false ~some:expression_uses_views transfer.break_value
  | Nested_function _ | Continue _ -> false

and conditional_uses_views conditional =
  List.exists
    (fun branch ->
      Option.fold ~none:false ~some:expression_uses_views branch.branch_condition
      || statements_use_views branch.branch_body
      || Option.fold ~none:false ~some:expression_uses_views branch.branch_result)
    conditional.conditional_branches

and expression_uses_views expression =
  let again = expression_uses_views in
  match expression with
  | Method_call m -> again (method_expression m)
  | Enum_literal e -> List.exists again (enum_arguments e)
  | Is_expression i -> again i.is_operand
  | Match_expression m -> again (match_form m)
  | Mut_argument _ | Slice_expression _ | View_expression _ | Deref _ | Move_expression _ -> true
  | Call (_, arguments, _) -> List.exists again arguments
  | Grouped (inner, _)
  | Unary_negate (inner, _)
  | Unary (_, inner, _)
  | Convert (_, inner, _, _)
  | Tuple_access (inner, _, _)
  | Field_access (inner, _, _)
  | Array_length (inner, _) ->
      again inner
  | Binary node -> again node.left || again node.right
  | Tuple_expression (elements, _) | Array_expression (elements, _) -> List.exists again elements
  | Struct_literal { literal_fields; _ } ->
      List.exists (fun (_, value, _) -> again value) literal_fields
  | Array_repeat (value, count, _) -> again value || again count
  | Index (array, position, _) -> again array || again position
  | If_expression conditional -> conditional_uses_views conditional
  | Loop_expression loop -> statements_use_views loop.loop_body
  | Integer _ | Float _ | Boolean _ | Character _ | Format_string _ | Name _ | Float_constant _ ->
      false

(* The first [return], [break] or [continue] in [body] that leaves it. A deferred block runs at
   scope exit, so it cannot change where the scope exits to; loops inside it are its own. *)
let defer_escape body =
  let rec statement ~labels ~inside = function
    | Return (_, span) -> Some (span, "return")
    | Break transfer -> (
        match transfer.break_label with
        | None -> if inside then None else Some (transfer.break_span, "break")
        | Some (name, _) ->
            if List.mem name labels then None else Some (transfer.break_span, "break"))
    | Continue transfer -> (
        match transfer.continue_label with
        | None -> if inside then None else Some (transfer.continue_span, "continue")
        | Some (name, _) ->
            if List.mem name labels then None else Some (transfer.continue_span, "continue"))
    | Block (inner, _) | Defer (inner, _) -> first ~labels ~inside inner
    | If_statement conditional ->
        List.find_map
          (fun branch -> first ~labels ~inside branch.branch_body)
          conditional.conditional_branches
    | Loop_statement loop ->
        let labels =
          match loop.loop_label with Some (name, _) -> name :: labels | None -> labels
        in
        first ~labels ~inside:true loop.loop_body
    | _ -> None
  and first ~labels ~inside statements = List.find_map (statement ~labels ~inside) statements in
  first ~labels:[] ~inside:false body
