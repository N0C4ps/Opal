type effect_permission = Pure | General_effects
type integer_literal = { negative : bool; digits : string; span : Opal_span.t }
type float_literal = { spelling : string; hexadecimal : bool; span : Opal_span.t }
type unary_operator = Bitwise_not | Logical_not
type binding_kind = Constant | Immutable | Mutable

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

type conversion_policy =
  | Safe_conversion
  | Wrap_conversion
  | Saturate_conversion
  | Bits_conversion
  | Try_conversion

(* The elements of an [Overlay]: the tag, then the fields of every variant. *)
let overlay_elements tag variants = tag :: List.concat_map snd variants

(* An array length written as a constant expression, such as [N] or [N * 2 + 1]. *)
type length_expression =
  | Length_integer of integer_literal
  | Length_name of string * Opal_span.t
  | Length_binary of length_expression * binary_operator * length_expression * Opal_span.t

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
  | Str (* UTF-8 text: a read-only view of valid bytes, laid out like []u8 *)
  | Named of string (* a [struct] or [type] alias, resolved through [Opal_nominal] *)
  | Tuple of value_type list
  (* A data enum: its tag type and, per variant, its tag value and its field types. The elements
     of the value are the tag, then the fields of every variant in order; the fields of different
     variants share storage. *)
  | Overlay of value_type * (int * value_type list) list
  | Array of int * value_type
  (* [[]T] when false, [mut []T] when true: a view of contiguous elements. *)
  | Slice of bool * value_type
  | View of bool * value_type
  (* A memory-mapped hardware register ([mut mmio T] when true) and a C pointer ([mut raw_ptr T])
     that only crosses the [extern] boundary. *)
  | Mmio of bool * value_type
  | Raw_pointer of bool * value_type
  (* [[N]T] whose length still has to be resolved to a number. *)
  | Array_pending of length_expression * value_type

type parameter = {
  name : string;
  typ : value_type option;
  mutable_parameter : bool;
  move_parameter : bool;
  span : Opal_span.t;
}

type expression =
  | Integer of integer_literal
  | Float of float_literal
  | Boolean of bool * Opal_span.t
  | Character of int * Opal_span.t
  | Unary_negate of expression * Opal_span.t
  | Unary of unary_operator * expression * Opal_span.t
  | Binary of {
      left : expression;
      operator : binary_operator;
      right : expression;
      operator_span : Opal_span.t;
      span : Opal_span.t;
    }
  | Grouped of expression * Opal_span.t
  | Format_string of string * Opal_span.t
  | Name of string * Opal_span.t
  | Mut_argument of expression * Opal_span.t
  | Call of string * expression list * Opal_span.t
  | If_expression of conditional
  | Loop_expression of loop
  | Convert of conversion_policy * expression * value_type * Opal_span.t
  | Float_constant of value_type * string * Opal_span.t
  | Tuple_expression of expression list * Opal_span.t
  | Tuple_access of expression * int * Opal_span.t
  | Field_access of expression * string * Opal_span.t
  | Struct_literal of struct_literal
  | Method_call of method_call
  | Enum_literal of enum_literal
  | Is_expression of is_expression
  | Match_expression of match_expression
  | Array_expression of expression list * Opal_span.t
  | Array_repeat of expression * expression * Opal_span.t
  | Index of expression * expression * Opal_span.t
  | Array_length of expression * Opal_span.t
  | View_expression of { operand : expression; mutable_view : bool; span : Opal_span.t }
  | Deref of expression * Opal_span.t
  | Move_expression of expression * Opal_span.t
  | Slice_expression of {
      base : expression;
      lower : expression option;
      upper : expression option;
      inclusive : bool;
      mutable_view : bool;
      span : Opal_span.t;
    }

(* [Type.Variant(a, b)], [Type.Variant { f: x }], [Type.Variant] or, with the type left to the
   context, [.Variant(...)]. *)
and enum_literal = {
  enum_type : string option;
  enum_variant : string;
  enum_payload : variant_payload;
  enum_span : Opal_span.t;
}

and variant_payload =
  | Payload_none
  | Payload_positional of expression list
  | Payload_named of (string * expression * Opal_span.t) list

(* A name a variant pattern binds, or [_]. [mut] makes the name a write-through alias of the data. *)
and binder =
  | Bind of { bind_name : string; bind_mutable : bool; bind_span : Opal_span.t }
  | Ignore of Opal_span.t

and variant_pattern_payload =
  | Pattern_unit
  | Pattern_positional of binder list
  | Pattern_fields of (string * binder * Opal_span.t) list * bool (* [true]: a bare [_] ends it *)

(* [.Variant], [.Variant(a, b)] or [.Variant { f, g: h, _ }]. *)
and variant_pattern = {
  pattern_variant : string;
  pattern_payload : variant_pattern_payload;
  pattern_variant_span : Opal_span.t;
}

(* [value is .Variant(x)]: true when [value] holds that variant; [x] names its data in the block
   that follows and to the right of an [and]. *)
and is_expression = { is_operand : expression; is_pattern : variant_pattern; is_span : Opal_span.t }
and match_mode = Match_read | Match_mutable | Match_move

and match_arm = {
  arm_pattern : variant_pattern option; (* [None]: the wildcard [_] *)
  arm_body : statement list;
  arm_result : expression option;
  arm_span : Opal_span.t;
}

(* [match e { .A(x) => ..., _ => ... }]; the semantic phase rewrites it to a chain of [is] tests
   and keeps the result in [match_resolved]. *)
and match_expression = {
  match_scrutinee : expression;
  match_mode : match_mode;
  match_arms : match_arm list;
  match_span : Opal_span.t;
  match_is_statement : bool; (* written as a statement: its arms do not [give] *)
  mutable match_resolved : expression option;
  mutable match_statements : statement list;
}

(* [receiver.name(args)] or [Type.name(args)]: the semantic phase resolves it, once the type of the
   receiver is known, to an ordinary [Call] of the function [Type.name] and stores it in
   [method_resolved]; every later phase reads that call. *)
and method_call = {
  method_receiver : expression;
  method_name : string;
  method_args : expression list;
  method_span : Opal_span.t;
  mutable method_resolved : expression option;
}

(* [Name { x: 1, y }] or the inferred [.{ x: 1 }]; a shorthand field carries [Name field]. *)
and struct_literal = {
  literal_type : string option;
  literal_fields : (string * expression * Opal_span.t) list;
  literal_span : Opal_span.t;
}

and binding_decl = {
  binding_kind : binding_kind;
  binding_name : string;
  binding_name_span : Opal_span.t;
  binding_type : value_type option;
  binding_initializer : expression option;
  binding_span : Opal_span.t;
}

and conditional_branch = {
  branch_condition : expression option;
  branch_body : statement list;
  branch_result : expression option;
  branch_span : Opal_span.t;
}

(* [conditional_total]: the branches cover every case (a [match]), so the last one needs no test. *)
and conditional = {
  conditional_branches : conditional_branch list;
  conditional_span : Opal_span.t;
  conditional_total : bool;
}

and loop_kind =
  | Infinite_loop
  | While_loop of expression
  | For_loop of {
      item_name : string;
      item_span : Opal_span.t;
      start_value : expression;
      inclusive : bool;
      end_value : expression;
      step_value : expression option;
    }

and loop = {
  loop_label : (string * Opal_span.t) option;
  loop_kind : loop_kind;
  loop_body : statement list;
  loop_body_span : Opal_span.t;
  loop_span : Opal_span.t;
}

(* One step from a name to the element an assignment or [mut] argument designates. *)
and step = Step_field of int | Step_name of string | Step_index of expression | Step_deref

(* Destructuring patterns for [val]/[var] definitions. *)
and pattern =
  | Pattern_name of string * Opal_span.t
  | Pattern_discard of Opal_span.t
  | Pattern_tuple of pattern list * Opal_span.t
  (* [{ x, y: py, centro: { a, b }, _ }]: fields by name; [true] when a bare [_] ignores the rest. *)
  | Pattern_struct of (string * pattern * Opal_span.t) list * bool * Opal_span.t

(* Targets of a tuple reassignment such as [(a, t.0, _) = ...]. *)
and assignment_target =
  | Target_discard of Opal_span.t
  | Target_place of expression
  | Target_tuple of assignment_target list * Opal_span.t

and statement =
  | Block of statement list * Opal_span.t
  | Return of expression option * Opal_span.t
  | Expression of expression * Opal_span.t
  | Define of binding_decl
  | Define_pattern of {
      pattern_kind : binding_kind;
      pattern : pattern;
      pattern_type : value_type option;
      pattern_initializer : expression;
      pattern_span : Opal_span.t;
    }
  | Assign_place of {
      place : expression;
      place_operator : assignment_operator;
      place_value : expression;
      place_span : Opal_span.t;
    }
  | Assign_tuple of {
      tuple_targets : assignment_target;
      tuple_value : expression;
      tuple_span : Opal_span.t;
    }
  | Nested_function of function_decl
  | Defer of statement list * Opal_span.t
  | If_statement of conditional
  | Loop_statement of loop
  | Break of {
      break_label : (string * Opal_span.t) option;
      break_value : expression option;
      break_span : Opal_span.t;
    }
  | Continue of { continue_label : (string * Opal_span.t) option; continue_span : Opal_span.t }
  | Assign of {
      assignment_name : string;
      assignment_name_span : Opal_span.t;
      assignment_operator : assignment_operator;
      assignment_value : expression;
      assignment_span : Opal_span.t;
    }

and function_decl = {
  name : string;
  symbol_name : string;
  parent_path : string list;
  name_span : Opal_span.t;
  permission : effect_permission;
  parameters : parameter list;
  return_type : value_type option;
  return_region : (string * Opal_span.t) option; (* [in reg]: the parameter that owns the result *)
  extern_abi : string option; (* [extern "C" fn!]: declared here, defined elsewhere, no body *)
  body : statement list;
  documentation : string list;
  span : Opal_span.t;
}

(* What a method call stands for: its resolved call, or (after an error) just its parts. *)
let method_expression (m : method_call) =
  match m.method_resolved with
  | Some call -> call
  | None -> Tuple_expression (m.method_receiver :: m.method_args, m.method_span)

(* What a [match] stands for once resolved; before that (or after an error) just its scrutinee. *)
let match_form (m : match_expression) =
  match m.match_resolved with Some e -> e | None -> Grouped (m.match_scrutinee, m.match_span)

(* The expressions a variant literal carries. *)
let enum_arguments (e : enum_literal) =
  match e.enum_payload with
  | Payload_none -> []
  | Payload_positional list -> list
  | Payload_named fields -> List.map (fun (_, value, _) -> value) fields

type program = function_decl list

type typed_expression =
  | Typed_integer of integer_literal * value_type
  | Typed_string of string * Opal_span.t (* a UTF-8 literal, escapes already decoded *)
  | Typed_float of float_literal * value_type
  | Typed_boolean of bool * Opal_span.t
  | Typed_character of int * Opal_span.t
  | Typed_unary_negate of typed_expression * value_type * Opal_span.t
  | Typed_unary of unary_operator * typed_expression * value_type * Opal_span.t
  | Typed_binary of typed_expression * binary_operator * typed_expression * value_type * Opal_span.t
  | Typed_parameter of string * value_type * Opal_span.t
  | Typed_local of int * string * value_type * Opal_span.t
  | Typed_call of string * typed_call_argument list * value_type * Opal_span.t
  | Typed_debug_print of string * typed_expression list * Opal_span.t
  | Typed_debug_read_i32 of Opal_span.t
  | Typed_convert of conversion_policy * typed_expression * value_type * Opal_span.t
  | Typed_float_constant of value_type * string * Opal_span.t
  | Typed_zero of value_type * Opal_span.t (* the all-zero value of a type *)
  | Typed_if_expression of typed_conditional
  | Typed_loop_expression of typed_loop
  | Typed_tuple of typed_expression list * value_type * Opal_span.t
  (* A struct whose fields are stored in another order than declared: the values are in storage
     order and the integers give the order they are evaluated in (the declared order). *)
  | Typed_struct of typed_expression list * int list * value_type * Opal_span.t
  | Typed_tuple_element of typed_expression * int * value_type * Opal_span.t
  | Typed_array of typed_expression list * value_type * Opal_span.t
  | Typed_array_repeat of typed_expression * int * value_type * Opal_span.t
  | Typed_index of typed_expression * typed_expression * value_type * Opal_span.t
  | Typed_array_length of typed_expression * int * Opal_span.t
  | Typed_slice of {
      slice_base : typed_expression;
      slice_lower : typed_expression option;
      slice_upper : typed_expression option;
      slice_inclusive : bool;
      slice_type : value_type;
      slice_span : Opal_span.t;
    }
  | Typed_slice_length of typed_expression * Opal_span.t
  | Typed_view of {
      view_operand : typed_expression;
      view_type : value_type;
      view_span : Opal_span.t;
    }
  | Typed_deref of typed_expression * value_type * Opal_span.t
  | Typed_move of typed_expression * Opal_span.t

(* One step of a typed place: a tuple field or an array element. *)
and typed_step = Typed_field of int | Typed_element of typed_expression | Typed_deref_step
and typed_call_argument = { typed_argument_mutable : bool; typed_argument_value : typed_expression }

and typed_conditional_branch = {
  typed_branch_condition : typed_expression option;
  typed_branch_body : typed_statement list;
  typed_branch_result : typed_expression option;
  typed_branch_span : Opal_span.t;
}

and typed_conditional = {
  typed_conditional_branches : typed_conditional_branch list;
  typed_conditional_type : value_type;
  typed_conditional_is_expression : bool;
  typed_conditional_span : Opal_span.t;
}

and typed_loop_kind =
  | Typed_infinite_loop
  | Typed_while_loop of typed_expression
  | Typed_for_loop of {
      typed_item_name : string;
      typed_item_id : int;
      typed_item_type : value_type;
      typed_start_value : typed_expression;
      typed_inclusive : bool;
      typed_end_value : typed_expression;
      typed_step_value : typed_expression;
    }

and typed_loop = {
  typed_loop_id : int;
  typed_loop_label : (string * Opal_span.t) option;
  typed_loop_kind : typed_loop_kind;
  typed_loop_body : typed_statement list;
  typed_loop_span : Opal_span.t;
  typed_loop_is_expression : bool;
  typed_loop_result_type : value_type;
}

and typed_statement =
  | Typed_block of typed_statement list * Opal_span.t
  | Typed_return of typed_expression option * Opal_span.t
  | Typed_expression of typed_expression * Opal_span.t
  | Typed_define of {
      local_id : int;
      local_name : string;
      local_kind : binding_kind;
      local_type : value_type;
      local_initializer : typed_expression option;
      local_span : Opal_span.t;
    }
  | Typed_assign of {
      target_id : int;
      target_path : typed_step list;
      target_name : string;
      target_operator : assignment_operator;
      target_value : typed_expression;
      target_type : value_type;
      target_span : Opal_span.t;
    }
  | Typed_if_statement of typed_conditional
  | Typed_loop_statement of typed_loop
  | Typed_break of {
      typed_break_target : int;
      typed_break_value : typed_expression option;
      typed_break_span : Opal_span.t;
    }
  | Typed_continue of { typed_continue_target : int; typed_continue_span : Opal_span.t }
  | Typed_defer of typed_statement list * Opal_span.t

type typed_parameter = {
  typed_name : string;
  typed_type : value_type;
  typed_mutable : bool;
  typed_move : bool;
  typed_local_id : int;
  typed_span : Opal_span.t;
}

type typed_function_decl = {
  typed_name : string;
  typed_name_span : Opal_span.t;
  typed_permission : effect_permission;
  typed_parameters : typed_parameter list;
  typed_return_type : value_type;
  typed_return_in : int option; (* index of the parameter named by [in] *)
  typed_extern : bool;
  typed_body : typed_statement list;
  typed_documentation : string list;
  typed_span : Opal_span.t;
}

type typed_constant = {
  constant_name : string;
  constant_name_span : Opal_span.t;
  constant_type : value_type;
  constant_value : typed_expression;
  constant_span : Opal_span.t;
}

type typed_program = {
  typed_constants : typed_constant list;
  typed_functions : typed_function_decl list;
}
