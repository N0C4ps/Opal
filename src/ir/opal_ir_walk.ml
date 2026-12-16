(* Generic traversal of the Opal IR. Backends use it instead of re-implementing
   the recursion over every expression and statement form. *)
open Opal_ir

(* [expression] and [statement] are called on each node before its children. *)
let rec iter_expression ~expression ~statement e =
  expression e;
  let again = iter_expression ~expression ~statement in
  match e with
  | Unary_negate { operand; _ } | Unary { operand; _ } | Convert { operand; _ } -> again operand
  | Binary { left; right; _ } ->
      again left;
      again right
  | Call { arguments; _ } -> List.iter (fun argument -> again argument.value) arguments
  | Debug_print { arguments; _ } -> List.iter again arguments
  | Tuple_construct { elements; _ } -> List.iter again elements
  | Tuple_element { tuple; _ } -> again tuple
  | Array_construct { elements; _ } -> List.iter again elements
  | Array_repeat { element; _ } -> again element
  | Array_index { array; index; _ } ->
      again array;
      again index
  | Array_length { array; _ } -> again array
  | Slice_make { base; lower; upper; _ } ->
      again base;
      Option.iter again lower;
      Option.iter again upper
  | Slice_length { slice; _ } -> again slice
  | View_make { place; _ } -> again place
  | Region_op { arguments; _ } | Hardware_op { arguments; _ } | String_op { arguments; _ } ->
      List.iter (fun (a : call_argument) -> again a.value) arguments
  | Deref { view; _ } -> again view
  | Conditional c -> iter_conditional ~expression ~statement c
  | Loop_expression l -> iter_loop ~expression ~statement l
  | Integer_constant _ | Float_constant _ | Boolean_constant _ | Character_constant _
  | Zero_value _ | String_constant _ | Parameter _ | Local_variable _ | Debug_read_i32 _ ->
      ()

and iter_conditional ~expression ~statement (c : conditional) =
  List.iter
    (fun (branch : conditional_branch) ->
      Option.iter (iter_expression ~expression ~statement) branch.condition;
      List.iter (iter_statement ~expression ~statement) branch.body;
      Option.iter (iter_expression ~expression ~statement) branch.result)
    c.branches

and iter_loop ~expression ~statement (l : loop) =
  let again = iter_expression ~expression ~statement in
  (match l.kind with
  | Infinite_loop -> ()
  | While_loop condition -> again condition
  | For_loop range ->
      again range.start_value;
      again range.end_value;
      again range.step_value);
  List.iter (iter_statement ~expression ~statement) l.loop_body

and iter_statement ~expression ~statement s =
  statement s;
  let again = iter_expression ~expression ~statement in
  match s with
  | Assign_local { path; value; _ } ->
      List.iter (function Path_index index -> again index | Path_field _ | Path_deref -> ()) path;
      again value
  | Return (Some e, _) | Expression (e, _) | Break { value = Some e; _ } -> again e
  | Define_local { initial_value; _ } -> Option.iter again initial_value
  | Block (body, _) -> List.iter (iter_statement ~expression ~statement) body
  | If c -> iter_conditional ~expression ~statement c
  | Loop l -> iter_loop ~expression ~statement l
  | Return (None, _) | Break { value = None; _ } | Continue _ -> ()

let iter_module ~expression ~statement (module_ : module_) =
  List.iter
    (fun (fn : function_) -> List.iter (iter_statement ~expression ~statement) fn.body)
    module_

let iter_function ~expression ~statement (fn : function_) =
  List.iter (iter_statement ~expression ~statement) fn.body

(* True when some expression or statement in the module satisfies the predicates. *)
let exists_in_module ?(expression = fun _ -> false) ?(statement = fun _ -> false) module_ =
  let found = ref false in
  iter_module
    ~expression:(fun e -> if expression e then found := true)
    ~statement:(fun s -> if statement s then found := true)
    module_;
  !found
