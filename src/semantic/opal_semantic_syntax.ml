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
  | Tuple_access (_, _, span) ->
      span
  | If_expression conditional -> conditional.conditional_span
  | Loop_expression loop -> loop.loop_span
  | Convert (_, _, _, span) -> span
  | Binary node -> node.span

let statement_span = function
  | Return (_, s) | Block (_, s) | Expression (_, s) -> s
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

(* A place is a name followed by constant tuple indices: [t], [t.0], [t.0.1]. *)
let rec place_path = function
  | Name (name, span) -> Some (name, span, [])
  | Tuple_access (inner, index, _) ->
      Option.map (fun (name, span, path) -> (name, span, path @ [ index ])) (place_path inner)
  | _ -> None

let pattern_span = function
  | Pattern_name (_, span) | Pattern_discard span | Pattern_tuple (_, span) -> span

let target_span = function
  | Target_discard span | Target_tuple (_, span) -> span
  | Target_place expression -> expression_span expression
