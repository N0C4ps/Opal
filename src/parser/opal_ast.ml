type effect_permission = Pure | General_effects
type primitive_type = Signed of int | Unsigned of int | Isize | Usize | F32 | F64 | Bool | Char | Void
type integer_type = primitive_type
type parameter = { name : string; typ : primitive_type option; span : Opal_span.t }
type integer_literal = { negative : bool; digits : string; span : Opal_span.t }
type float_literal = { spelling : string; hexadecimal : bool; span : Opal_span.t }
type unary_operator = Bitwise_not | Logical_not
type binding_kind = Constant | Immutable | Mutable
type assignment_operator = Set | Add_assign | Subtract_assign | Multiply_assign | Divide_assign | Remainder_assign
  | Bitwise_and_assign | Bitwise_or_assign | Bitwise_xor_assign | Shift_left_assign | Shift_right_assign
type binary_operator =
  | Add | Subtract | Multiply | Divide | Remainder
  | Shift_left | Shift_right | Bitwise_and | Bitwise_xor | Bitwise_or
  | Equal | Not_equal | Less_than | Less_equal | Greater_than | Greater_equal
  | Logical_and | Logical_or
type expression = Integer of integer_literal | Float of float_literal | Boolean of bool * Opal_span.t
  | Character of int * Opal_span.t | Unary_negate of expression * Opal_span.t
  | Unary of unary_operator * expression * Opal_span.t
  | Binary of { left : expression; operator : binary_operator; right : expression;
                operator_span : Opal_span.t; span : Opal_span.t }
  | Grouped of expression * Opal_span.t | Format_string of string * Opal_span.t
  | Name of string * Opal_span.t | Call of string * expression list * Opal_span.t
  | Float_constant of primitive_type * string * Opal_span.t
type binding_decl = { binding_kind : binding_kind; binding_name : string; binding_name_span : Opal_span.t;
  binding_type : primitive_type option; binding_initializer : expression option; binding_span : Opal_span.t }
type statement = Block of statement list * Opal_span.t | Return of expression option * Opal_span.t
  | Expression of expression * Opal_span.t | Define of binding_decl
  | Assign of { assignment_name : string; assignment_name_span : Opal_span.t; assignment_operator : assignment_operator;
                assignment_value : expression; assignment_span : Opal_span.t }
type function_decl = {
  name : string;
  name_span : Opal_span.t;
  permission : effect_permission;
  parameters : parameter list;
  return_type : primitive_type option;
  body : statement list;
  documentation : string list;
  span : Opal_span.t;
}
type program = function_decl list

type typed_expression =
  | Typed_integer of integer_literal * integer_type
  | Typed_float of float_literal * primitive_type
  | Typed_boolean of bool * Opal_span.t | Typed_character of int * Opal_span.t
  | Typed_unary_negate of typed_expression * primitive_type * Opal_span.t
  | Typed_unary of unary_operator * typed_expression * primitive_type * Opal_span.t
  | Typed_binary of typed_expression * binary_operator * typed_expression * primitive_type * Opal_span.t
  | Typed_parameter of string * primitive_type * Opal_span.t
  | Typed_local of int * string * primitive_type * Opal_span.t
  | Typed_call of string * typed_expression list * primitive_type * Opal_span.t
  | Typed_debug_print of string * typed_expression list * Opal_span.t
  | Typed_float_constant of primitive_type * string * Opal_span.t
type typed_statement = Typed_block of typed_statement list * Opal_span.t
  | Typed_return of typed_expression option * Opal_span.t
  | Typed_expression of typed_expression * Opal_span.t
  | Typed_define of { local_id : int; local_name : string; local_kind : binding_kind; local_type : primitive_type;
                      local_initializer : typed_expression option; local_span : Opal_span.t }
  | Typed_assign of { target_id : int; target_name : string; target_operator : assignment_operator;
                      target_value : typed_expression; target_type : primitive_type; target_span : Opal_span.t }
type typed_parameter = { typed_name : string; typed_type : primitive_type; typed_span : Opal_span.t }
type typed_function_decl = {
  typed_name : string;
  typed_name_span : Opal_span.t;
  typed_permission : effect_permission;
  typed_parameters : typed_parameter list;
  typed_return_type : primitive_type;
  typed_body : typed_statement list;
  typed_documentation : string list;
  typed_span : Opal_span.t;
}
type typed_constant = { constant_name : string; constant_name_span : Opal_span.t; constant_type : primitive_type;
                        constant_value : typed_expression; constant_span : Opal_span.t }
type typed_program = { typed_constants : typed_constant list; typed_functions : typed_function_decl list }
