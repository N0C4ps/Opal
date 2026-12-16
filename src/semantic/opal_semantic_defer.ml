(* Expands [defer] on the typed program. A deferred block is copied to every exit of the scope
   that declared it, in reverse order of declaration:
   - the end of the scope, after the value of a block that produces one;
   - [return], after its operand is evaluated into a temporary;
   - [break] and [continue], for the scopes inside the loop they leave.
   Every copy gets its own local and loop ids. Later passes never see a [defer]. *)
open Opal_ast

let seen = ref false

let none_span : Opal_span.t =
  let origin = { Opal_span.offset = 0; line = 0; column = 0 } in
  { Opal_span.file = ""; start_pos = origin; end_pos = origin }

let counter = ref 1_000_000

let fresh () =
  incr counter;
  !counter

type hooks = {
  expr : typed_expression -> typed_expression;
  stmts : typed_statement list -> typed_statement list;
  conditional : typed_conditional -> typed_conditional;
  loop : typed_loop -> typed_loop;
}

(* Rebuilds [e] with [h] applied to its direct children. *)
let map_expression h e =
  let x = h.expr in
  match e with
  | Typed_integer _ | Typed_float _ | Typed_boolean _ | Typed_character _ | Typed_string _
  | Typed_parameter _ | Typed_local _ | Typed_debug_read_i32 _ | Typed_float_constant _
  | Typed_zero _ ->
      e
  | Typed_unary_negate (a, t, s) -> Typed_unary_negate (x a, t, s)
  | Typed_unary (o, a, t, s) -> Typed_unary (o, x a, t, s)
  | Typed_binary (a, o, b, t, s) ->
      let a = x a in
      let b = x b in
      Typed_binary (a, o, b, t, s)
  | Typed_call (name, arguments, t, s) ->
      Typed_call
        ( name,
          List.rev
            (List.fold_left
               (fun acc (a : typed_call_argument) ->
                 { a with typed_argument_value = x a.typed_argument_value } :: acc)
               [] arguments),
          t,
          s )
  | Typed_debug_print (f, arguments, s) ->
      Typed_debug_print (f, List.rev (List.fold_left (fun acc a -> x a :: acc) [] arguments), s)
  | Typed_convert (p, a, t, s) -> Typed_convert (p, x a, t, s)
  | Typed_if_expression c -> Typed_if_expression (h.conditional c)
  | Typed_loop_expression l -> Typed_loop_expression (h.loop l)
  | Typed_tuple (es, t, s) ->
      Typed_tuple (List.rev (List.fold_left (fun acc a -> x a :: acc) [] es), t, s)
  | Typed_struct (es, order, t, s) ->
      Typed_struct (List.rev (List.fold_left (fun acc a -> x a :: acc) [] es), order, t, s)
  | Typed_tuple_element (a, i, t, s) -> Typed_tuple_element (x a, i, t, s)
  | Typed_array (es, t, s) ->
      Typed_array (List.rev (List.fold_left (fun acc a -> x a :: acc) [] es), t, s)
  | Typed_array_repeat (a, n, t, s) -> Typed_array_repeat (x a, n, t, s)
  | Typed_index (a, b, t, s) ->
      let a = x a in
      let b = x b in
      Typed_index (a, b, t, s)
  | Typed_array_length (a, n, s) -> Typed_array_length (x a, n, s)
  | Typed_slice v ->
      let slice_base = x v.slice_base in
      let slice_lower = Option.map x v.slice_lower in
      let slice_upper = Option.map x v.slice_upper in
      Typed_slice { v with slice_base; slice_lower; slice_upper }
  | Typed_slice_length (a, s) -> Typed_slice_length (x a, s)
  | Typed_view v -> Typed_view { v with view_operand = x v.view_operand }
  | Typed_deref (a, t, s) -> Typed_deref (x a, t, s)
  | Typed_move (a, s) -> Typed_move (x a, s)

let map_statement h s =
  let x = h.expr in
  match s with
  | Typed_block (body, span) -> Typed_block (h.stmts body, span)
  | Typed_defer (body, span) -> Typed_defer (h.stmts body, span)
  | Typed_return (v, span) -> Typed_return (Option.map x v, span)
  | Typed_expression (e, span) -> Typed_expression (x e, span)
  | Typed_define d -> Typed_define { d with local_initializer = Option.map x d.local_initializer }
  | Typed_assign a ->
      let target_path =
        List.rev
          (List.fold_left
             (fun acc step ->
               (match step with Typed_element e -> Typed_element (x e) | other -> other) :: acc)
             [] a.target_path)
      in
      let target_value = x a.target_value in
      Typed_assign { a with target_path; target_value }
  | Typed_if_statement c -> Typed_if_statement (h.conditional c)
  | Typed_loop_statement l -> Typed_loop_statement (h.loop l)
  | Typed_break b -> Typed_break { b with typed_break_value = Option.map x b.typed_break_value }
  | Typed_continue _ -> s

(* Applies [stmts] to bodies and [x] to conditions and results, in evaluation order. *)
let map_conditional ~expr ~scope (c : typed_conditional) =
  let branches =
    List.rev
      (List.fold_left
         (fun acc (b : typed_conditional_branch) ->
           let typed_branch_condition = Option.map expr b.typed_branch_condition in
           let typed_branch_body, typed_branch_result =
             scope b.typed_branch_body b.typed_branch_result
           in
           { b with typed_branch_condition; typed_branch_body; typed_branch_result } :: acc)
         [] c.typed_conditional_branches)
  in
  { c with typed_conditional_branches = branches }

let map_loop_header ~expr (l : typed_loop) : typed_loop_kind =
  match l.typed_loop_kind with
  | Typed_for_loop f ->
      let typed_start_value = expr f.typed_start_value in
      let typed_end_value = expr f.typed_end_value in
      let typed_step_value = expr f.typed_step_value in
      Typed_for_loop { f with typed_start_value; typed_end_value; typed_step_value }
  | Typed_while_loop c -> Typed_while_loop (expr c)
  | Typed_infinite_loop -> Typed_infinite_loop

(* A copy of [statements] whose locals and loops have ids of their own. *)
let rename statements =
  let locals = Hashtbl.create 8 and loops = Hashtbl.create 4 in
  let bind table id =
    let id' = fresh () in
    Hashtbl.replace table id id';
    id'
  in
  let find table id = Option.value ~default:id (Hashtbl.find_opt table id) in
  let rec expr e =
    match map_expression hooks e with
    | Typed_local (id, name, t, s) -> Typed_local (find locals id, name, t, s)
    | other -> other
  and stmts list = List.rev (List.fold_left (fun acc s -> stmt s :: acc) [] list)
  and stmt s =
    match s with
    | Typed_define d ->
        let local_initializer = Option.map expr d.local_initializer in
        Typed_define { d with local_id = bind locals d.local_id; local_initializer }
    | Typed_assign a -> (
        match map_statement hooks s with
        | Typed_assign a' -> Typed_assign { a' with target_id = find locals a.target_id }
        | other -> other)
    | Typed_break b -> (
        match map_statement hooks s with
        | Typed_break b' ->
            Typed_break { b' with typed_break_target = find loops b.typed_break_target }
        | other -> other)
    | Typed_continue c ->
        Typed_continue { c with typed_continue_target = find loops c.typed_continue_target }
    | other -> map_statement hooks other
  and conditional c =
    map_conditional ~expr
      ~scope:(fun body result ->
        let body = stmts body in
        (body, Option.map expr result))
      c
  and loop l =
    let id = bind loops l.typed_loop_id in
    let kind =
      match l.typed_loop_kind with
      | Typed_for_loop f ->
          let typed_start_value = expr f.typed_start_value in
          let typed_end_value = expr f.typed_end_value in
          let typed_step_value = expr f.typed_step_value in
          Typed_for_loop
            {
              f with
              typed_item_id = bind locals f.typed_item_id;
              typed_start_value;
              typed_end_value;
              typed_step_value;
            }
      | _ -> map_loop_header ~expr l
    in
    { l with typed_loop_id = id; typed_loop_kind = kind; typed_loop_body = stmts l.typed_loop_body }
  and hooks = { expr; stmts; conditional; loop } in
  stmts statements

type frame = Marker of int | Scope of typed_statement list ref

let ends = function Typed_return _ | Typed_break _ | Typed_continue _ -> true | _ -> false

let rec expand_function_body statements = fst (scope [] statements None)

(* The statements and result of one scope, with its deferred blocks run at its end. *)
and scope frames statements result =
  let mine = ref [] in
  let frames = Scope mine :: frames in
  let out = ref [] in
  List.iter (fun s -> List.iter (fun x -> out := x :: !out) (statement frames mine s)) statements;
  let result = Option.map (expr frames) result in
  let finished = match !out with last :: _ -> ends last | [] -> false in
  if !mine = [] || finished then (List.rev !out, result)
  else
    let cleanup = rename !mine in
    match result with
    | None -> (List.rev !out @ cleanup, None)
    | Some value -> (
        match Opal_semantic_moves.type_of value with
        | Void -> (List.rev !out @ (Typed_expression (value, none_span) :: cleanup), None)
        | typ ->
            let id = fresh () in
            let hold = hand_over id typ in
            ( List.rev !out
              @ Typed_define
                  {
                    local_id = id;
                    local_name = "_deferred";
                    local_kind = Immutable;
                    local_type = typ;
                    local_initializer = Some value;
                    local_span = none_span;
                  }
                :: cleanup,
              Some hold ))

(* The value held in a temporary, handed over without copying when it cannot be copied. *)
and hand_over id typ =
  let local = Typed_local (id, "_deferred", typ, none_span) in
  if Opal_semantic_moves.category typ = Opal_semantic_moves.Copy then local
  else Typed_move (local, none_span)

and pending frames target =
  let rec go = function
    | [] -> []
    | Marker id :: rest -> if Some id = target then [] else go rest
    | Scope blocks :: rest -> !blocks @ go rest
  in
  go frames

and statement frames mine s =
  match s with
  | Typed_defer (body, span) ->
      let body, _ = scope [] body None in
      mine := Typed_block (body, span) :: !mine;
      []
  | Typed_return (value, span) -> (
      let value = Option.map (expr frames) value in
      match pending frames None with
      | [] -> [ Typed_return (value, span) ]
      | blocks -> (
          let cleanup = rename blocks in
          match value with
          | None -> cleanup @ [ Typed_return (None, span) ]
          | Some v -> (
              match Opal_semantic_moves.type_of v with
              | Void -> (Typed_expression (v, span) :: cleanup) @ [ Typed_return (None, span) ]
              | typ ->
                  let id = fresh () in
                  Typed_define
                    {
                      local_id = id;
                      local_name = "_deferred";
                      local_kind = Immutable;
                      local_type = typ;
                      local_initializer = Some v;
                      local_span = span;
                    }
                  :: cleanup
                  @ [ Typed_return (Some (hand_over id typ), span) ])))
  | Typed_break b -> (
      let value = Option.map (expr frames) b.typed_break_value in
      match pending frames (Some b.typed_break_target) with
      | [] -> [ Typed_break { b with typed_break_value = value } ]
      | blocks -> (
          let cleanup = rename blocks in
          match value with
          | None -> cleanup @ [ Typed_break b ]
          | Some v -> (
              match Opal_semantic_moves.type_of v with
              | Void ->
                  (Typed_expression (v, b.typed_break_span) :: cleanup)
                  @ [ Typed_break { b with typed_break_value = None } ]
              | typ ->
                  let id = fresh () in
                  Typed_define
                    {
                      local_id = id;
                      local_name = "_deferred";
                      local_kind = Immutable;
                      local_type = typ;
                      local_initializer = Some v;
                      local_span = b.typed_break_span;
                    }
                  :: cleanup
                  @ [ Typed_break { b with typed_break_value = Some (hand_over id typ) } ])))
  | Typed_continue c -> (
      match pending frames (Some c.typed_continue_target) with
      | [] -> [ s ]
      | blocks -> rename blocks @ [ s ])
  | other -> [ map_statement (hooks frames) other ]

and expr frames e = map_expression (hooks frames) e

and hooks frames =
  {
    expr = expr frames;
    stmts = (fun body -> fst (scope frames body None));
    conditional = conditional frames;
    loop = loop frames;
  }

and conditional frames c =
  map_conditional ~expr:(expr frames) ~scope:(fun body result -> scope frames body result) c

and loop frames l =
  let l = { l with typed_loop_kind = map_loop_header ~expr:(expr frames) l } in
  let body, _ = scope (Marker l.typed_loop_id :: frames) l.typed_loop_body None in
  { l with typed_loop_body = body }

let expand (program : typed_program) =
  if not !seen then program
  else
    {
      program with
      typed_functions =
        List.map
          (fun (f : typed_function_decl) ->
            { f with typed_body = expand_function_body f.typed_body })
          program.typed_functions;
    }
