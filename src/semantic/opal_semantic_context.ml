open Opal_ast

type function_info = {
  declaration : function_decl;
  parameter_types : Opal_types.variable array;
  return_type : Opal_types.variable;
  captured_constants : binding_decl list;
  forbidden_captures : (string * Opal_span.t) list;
}

type local_info = {
  local_id : int;
  local_name : string;
  local_kind : binding_kind;
  local_type : Opal_types.term;
  mutable initialized : bool;
  mutable assigned : bool;
  mutable used : bool;
  local_span : Opal_span.t;
  is_parameter : bool;
  constant_value : Opal_ast.expression option;
  mutable constant_state : int;
}

type flow_event =
  | Flow_event of Opal_flow.event
  | Flow_terminate
  | Flow_branches of flow_event list list
  | Flow_loop of int * bool * bool * bool * flow_event list
  | Flow_break of int
  | Flow_continue of int

type loop_context = {
  context_id : int;
  context_label : string option;
  context_expression : bool;
  context_kind : Opal_ast.loop_kind;
  context_result_type : Opal_types.term;
  mutable context_has_break : bool;
  mutable context_break_types : Opal_types.term list;
}

type loop_semantic_info = {
  semantic_loop_id : int;
  semantic_item : local_info option;
  semantic_kind : Opal_ast.loop_kind;
  semantic_type : Opal_types.term;
  semantic_step : Opal_ast.expression option;
  semantic_cannot_fallthrough : bool;
  semantic_is_expression : bool;
}

module Expression_table = Hashtbl.Make (struct
  type t = Opal_ast.expression

  let equal a b = a == b
  let hash = Hashtbl.hash
end)

module Conditional_table = Hashtbl.Make (struct
  type t = Opal_ast.conditional

  let equal a b = a == b
  let hash = Hashtbl.hash
end)

module Loop_table = Hashtbl.Make (struct
  type t = Opal_ast.loop

  let equal a b = a == b
  let hash = Hashtbl.hash
end)

exception Compile_time_break of string option * Opal_ast.expression option
exception Compile_time_continue of string option
exception Compile_time_fuel_exhausted

(* What an [is] test found: the enum, the variant (by position) and the names it binds, each with
   the tuple element of the enum value that holds its data. *)
type is_result = {
  is_enum : string;
  is_variant : int;
  is_bound : (local_info * int) list;
  is_deref : bool;
}

(* A name bound by [is]: it reads, and (when [mut]) writes, [alias_expr], a place inside the
   tested value. [alias_root]/[alias_steps] describe that place for writes. *)
type is_alias = {
  alias_expr : Opal_ast.expression;
  alias_root : local_info;
  alias_steps : Opal_ast.step list;
}

(* Shared state of one semantic analysis. Each checking phase receives this record. *)
type t = {
  target : Opal_target.t;
  pointer_bits : int;
  constants : binding_decl list;
  program : function_decl list;
  infos : function_info list;
  signatures : (string, function_info) Hashtbl.t;
  diagnostics : Opal_diagnostic.t list ref;
  report : ?code:string -> ?span:Opal_span.t -> ?notes:string list -> string -> unit;
  warn : ?code:string -> ?span:Opal_span.t -> ?notes:string list -> string -> unit;
  solver : Opal_types.solver;
  fresh : unit -> Opal_types.variable;
  constrain : ?code:string -> Opal_span.t -> string -> Opal_types.term -> Opal_types.term -> unit;
  resolve_signature : function_info -> string -> function_info option;
  active_function : function_info option ref;
  literals : (Opal_types.variable * integer_literal) list ref;
  float_variables : (Opal_types.variable * float_literal) list ref;
  unary_constraints : (Opal_types.term * Opal_span.t) list ref;
  void_returns : (Opal_types.term * Opal_span.t) list ref;
  discarded_results : (Opal_types.term * Opal_span.t) list ref;
  operator_constraints :
    (binary_operator * Opal_types.term * Opal_types.term * expression * expression * Opal_span.t)
    list
    ref;
  unary_operator_constraints : (unary_operator * Opal_types.term * Opal_span.t) list ref;
  compound_zero_checks :
    (assignment_operator * expression * Opal_span.t * Opal_types.term) list ref;
  expression_types : Opal_types.term Expression_table.t;
  resolved_calls : string Expression_table.t;
  reachable_conditional_branches : conditional_branch list Conditional_table.t;
  checking_unreachable_branch : bool ref;
  local_references : local_info Expression_table.t;
  constant_references : expression Expression_table.t;
  conversion_constant_references : expression Expression_table.t;
  debug_print_calls : (string * expression list * Opal_debug_format.piece list) Expression_table.t;
  (* [.{ ... }] literals whose struct comes from the context, with the type they were given. *)
  inferred_literals : (Opal_types.term * Opal_ast.struct_literal * function_info) list ref;
  inferred_variants : (Opal_types.term * Opal_ast.enum_literal * function_info) list ref;
  (* The names the [is] tests of the condition being checked bind; per branch, once checked. *)
  is_bindings : (string * local_info) list ref;
  branch_bindings : (Opal_span.t, (string * local_info) list) Hashtbl.t;
  is_results : is_result Expression_table.t;
  is_aliases : (int, is_alias) Hashtbl.t;
  conversions :
    (conversion_policy * Opal_types.term * expression * value_type * Opal_span.t) list ref;
  all_locals : local_info list ref;
  assignment_targets : (int, local_info) Hashtbl.t;
  captured_parent_ids : (int, int) Hashtbl.t;
  current_flow_events : flow_event list ref;
  check_conditional_body :
    (function_info -> (string, local_info) Hashtbl.t -> statement list -> bool) ref;
  check_loop_body : (function_info -> (string, local_info) Hashtbl.t -> statement list -> bool) ref;
  loop_contexts : loop_context list ref;
  loop_metadata : loop_semantic_info Loop_table.t;
  loop_item_ids : (int, Opal_span.t) Hashtbl.t;
  jump_target_ids : (int, int) Hashtbl.t;
  next_loop_id : int ref;
  fresh_loop_id : unit -> int;
  emit_flow : Opal_flow.event -> unit;
  next_local_id : int ref;
  fresh_local_id : unit -> int;
  global_constants : (string, local_info) Hashtbl.t;
  constant_depth : int ref;
  constant_fuel : int ref;
  with_constant : 'a. (unit -> 'a) -> 'a;
  (* Forward references that tie the mutually recursive checkers together. *)
  match_hook :
    (function_info ->
    (string, local_info) Hashtbl.t ->
    Opal_ast.match_expression ->
    Opal_ast.statement list)
    ref;
  expression_hook :
    (function_info -> (string, local_info) Hashtbl.t -> expression -> Opal_types.term) ref;
  conditional_type_hook :
    (function_info -> (string, local_info) Hashtbl.t -> bool -> conditional -> Opal_types.term) ref;
  loop_type_hook :
    (function_info -> (string, local_info) Hashtbl.t -> bool -> loop -> Opal_types.term) ref;
  statements_hook :
    (function_info -> (string, local_info) Hashtbl.t -> bool -> statement list -> bool) ref;
}

let create ~pointer_bits ~target ~constants (program : Opal_ast.program) =
  let diagnostics = ref [] in
  let report ?(code = "S0001") ?span ?notes message =
    diagnostics := Opal_diagnostic.error ~code ?span ?notes message :: !diagnostics
  in
  let warn ?(code = "GEM0001") ?span ?notes message =
    diagnostics := Opal_diagnostic.warning ~code ?span ?notes message :: !diagnostics
  in
  let solver = Opal_types.create () in
  let fresh () =
    match Opal_types.fresh solver with Opal_types.Variable v -> v | _ -> assert false
  in
  let program, captured_constants, forbidden_captures = Opal_semantic_scopes.analyze program in
  let signatures = Hashtbl.create (List.length program) in
  let infos =
    List.map
      (fun declaration ->
        {
          declaration;
          parameter_types = Array.of_list (List.map (fun _ -> fresh ()) declaration.parameters);
          return_type = fresh ();
          captured_constants =
            Option.value ~default:[] (Hashtbl.find_opt captured_constants declaration.symbol_name);
          forbidden_captures =
            Option.value ~default:[] (Hashtbl.find_opt forbidden_captures declaration.symbol_name);
        })
      program
  in
  let active_function : function_info option ref = ref None in
  let resolve_signature caller name =
    let owner_path = caller.declaration.parent_path @ [ caller.declaration.name ] in
    let rec parent_scopes path =
      path :: (match path with [] -> [] | _ -> parent_scopes (List.rev (List.tl (List.rev path))))
    in
    let scopes = parent_scopes owner_path @ parent_scopes caller.declaration.parent_path in
    let rec lookup = function
      | [] -> None
      | scope :: rest -> (
          let key = if scope = [] then name else String.concat "$" (scope @ [ name ]) in
          match Hashtbl.find_opt signatures key with Some fn -> Some fn | None -> lookup rest)
    in
    lookup scopes
  in
  let constrain ?(code = "S0003") span context left right =
    match Opal_types.unify left right with
    | None -> ()
    | Some (a, b) ->
        (* A mismatch inside a tuple is reported with the whole tuple types. *)
        let a, b =
          if Opal_types.tuple_elements left <> None || Opal_types.tuple_elements right <> None then
            (Opal_types.approximate left, Opal_types.approximate right)
          else (a, b)
        in
        report ~code ~span
          (Printf.sprintf "%s: incompatible types %s and %s" context (Opal_integer.type_to_string a)
             (Opal_integer.type_to_string b))
  in
  let literals = ref []
  and float_variables = ref []
  and unary_constraints = ref []
  and void_returns = ref []
  and discarded_results = ref [] in
  let operator_constraints = ref [] and unary_operator_constraints = ref [] in
  let compound_zero_checks = ref [] in
  let expression_types = Expression_table.create 128 in
  let resolved_calls = Expression_table.create 32 in
  let reachable_conditional_branches = Conditional_table.create 16 in
  let checking_unreachable_branch = ref false in
  let local_references = Expression_table.create 128 in
  let constant_references = Expression_table.create 32 in
  let conversion_constant_references = Expression_table.create 32 in
  let debug_print_calls = Expression_table.create 16 in
  let inferred_literals = ref [] in
  let inferred_variants = ref [] in
  let is_bindings = ref [] in
  let branch_bindings = Hashtbl.create 16 in
  let is_results = Expression_table.create 16 in
  let is_aliases = Hashtbl.create 16 in
  let conversions = ref [] in
  let all_locals = ref [] in
  let assignment_targets = Hashtbl.create 32 in
  let captured_parent_ids = Hashtbl.create 16 in
  let current_flow_events = ref [] in
  let check_conditional_body :
      (function_info -> (string, local_info) Hashtbl.t -> statement list -> bool) ref =
    ref (fun _ _ _ -> false)
  in
  let check_loop_body :
      (function_info -> (string, local_info) Hashtbl.t -> statement list -> bool) ref =
    ref (fun _ _ _ -> false)
  in
  let loop_contexts : loop_context list ref = ref [] in
  let loop_metadata = Loop_table.create 32 in
  let loop_item_ids = Hashtbl.create 16 in
  let jump_target_ids = Hashtbl.create 32 in
  let next_loop_id = ref 0 in
  let fresh_loop_id () =
    let id = !next_loop_id in
    incr next_loop_id;
    id
  in
  let emit_flow event = current_flow_events := Flow_event event :: !current_flow_events in
  let next_local_id = ref 0 in
  let fresh_local_id () =
    let id = !next_local_id in
    incr next_local_id;
    id
  in
  let global_constants = Hashtbl.create (List.length constants) in
  let constant_depth = ref 0 and constant_fuel = ref 1_000_000 in
  let with_constant f =
    if !constant_depth = 0 then constant_fuel := 1_000_000;
    incr constant_depth;
    Fun.protect ~finally:(fun () -> decr constant_depth) f
  in
  let match_hook = ref (fun _ _ _ -> failwith "match checker was not installed") in
  let expression_hook = ref (fun _ _ _ -> failwith "expression checker was not installed") in
  let conditional_type_hook =
    ref (fun _ _ _ _ -> failwith "conditional checker was not installed")
  in
  let loop_type_hook = ref (fun _ _ _ _ -> failwith "loop checker was not installed") in
  let statements_hook = ref (fun _ _ _ _ -> failwith "statement checker was not installed") in
  {
    target;
    pointer_bits;
    constants;
    program;
    infos;
    signatures;
    diagnostics;
    report;
    warn;
    solver;
    fresh;
    constrain;
    resolve_signature;
    active_function;
    literals;
    float_variables;
    unary_constraints;
    void_returns;
    discarded_results;
    operator_constraints;
    unary_operator_constraints;
    compound_zero_checks;
    expression_types;
    resolved_calls;
    reachable_conditional_branches;
    checking_unreachable_branch;
    local_references;
    constant_references;
    conversion_constant_references;
    debug_print_calls;
    inferred_literals;
    inferred_variants;
    is_bindings;
    branch_bindings;
    is_results;
    is_aliases;
    conversions;
    all_locals;
    assignment_targets;
    captured_parent_ids;
    current_flow_events;
    check_conditional_body;
    check_loop_body;
    loop_contexts;
    loop_metadata;
    loop_item_ids;
    jump_target_ids;
    next_loop_id;
    fresh_loop_id;
    emit_flow;
    next_local_id;
    fresh_local_id;
    global_constants;
    constant_depth;
    constant_fuel;
    with_constant;
    expression_hook;
    match_hook;
    conditional_type_hook;
    loop_type_hook;
    statements_hook;
  }
