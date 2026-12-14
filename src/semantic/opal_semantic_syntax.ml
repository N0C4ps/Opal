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
  | Mut_argument (_, span) ->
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
  | If_statement c -> c.conditional_span
  | Loop_statement loop -> loop.loop_span
  | Break b -> b.break_span
  | Continue c -> c.continue_span
