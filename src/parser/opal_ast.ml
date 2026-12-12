type effect_permission = Pure | General_effects
type integer_type = Signed of int | Unsigned of int
type parameter = { name : string; typ : integer_type option; span : Opal_span.t }
type integer_literal = { negative : bool; digits : string; span : Opal_span.t }
type expression = Integer of integer_literal | Name of string * Opal_span.t | Call of string * expression list * Opal_span.t
type statement = Block of statement list * Opal_span.t | Return of expression * Opal_span.t
type function_decl = {
  name : string;
  name_span : Opal_span.t;
  permission : effect_permission;
  parameters : parameter list;
  return_type : integer_type option;
  body : statement list;
  documentation : string list;
  span : Opal_span.t;
}
type program = function_decl list

type typed_expression =
  | Typed_integer of integer_literal * integer_type
  | Typed_parameter of string * integer_type * Opal_span.t
  | Typed_call of string * typed_expression list * integer_type * Opal_span.t
type typed_statement = Typed_block of typed_statement list * Opal_span.t | Typed_return of typed_expression * Opal_span.t
type typed_parameter = { typed_name : string; typed_type : integer_type; typed_span : Opal_span.t }
type typed_function_decl = {
  typed_name : string;
  typed_name_span : Opal_span.t;
  typed_permission : effect_permission;
  typed_parameters : typed_parameter list;
  typed_return_type : integer_type;
  typed_body : typed_statement list;
  typed_documentation : string list;
  typed_span : Opal_span.t;
}
type typed_program = typed_function_decl list
