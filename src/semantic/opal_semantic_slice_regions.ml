(* Lifetimes and aliasing of slices, checked on the typed program. A slice borrows its origin:
   the pass gives every slice-carrying value a region and rejects values that outlive the
   storage they point into.

   Regions are ranks; a larger rank dies sooner:
   0 static (constants), 1 the caller's storage (slice parameters), 2 + d storage of scope depth d
   (a parameter array has depth 0). Variable regions are the join of everything assigned to them. *)
open Opal_ast

let static_region = 0
let caller_region = 1
let local_region depth = 2 + depth

let rec carries_slice = function
  | Slice _ -> true
  | Tuple elements -> List.exists carries_slice elements
  | Array (_, element) -> carries_slice element
  | _ -> false

let type_of = function
  | Typed_integer (_, t)
  | Typed_float (_, t)
  | Typed_unary_negate (_, t, _)
  | Typed_unary (_, _, t, _)
  | Typed_binary (_, _, _, t, _)
  | Typed_parameter (_, t, _)
  | Typed_local (_, _, t, _)
  | Typed_call (_, _, t, _)
  | Typed_convert (_, _, t, _)
  | Typed_float_constant (t, _, _)
  | Typed_tuple (_, t, _)
  | Typed_tuple_element (_, _, t, _)
  | Typed_array (_, t, _)
  | Typed_array_repeat (_, _, t, _)
  | Typed_index (_, _, t, _) ->
      t
  | Typed_slice { slice_type; _ } -> slice_type
  | Typed_if_expression c -> c.typed_conditional_type
  | Typed_loop_expression l -> l.typed_loop_result_type
  | Typed_boolean _ -> Bool
  | Typed_character _ -> Char
  | Typed_array_length _ | Typed_slice_length _ -> Usize
  | Typed_debug_print _ -> Void
  | Typed_debug_read_i32 _ -> Signed 32

(* The storage a slice of [base] points into: a root variable, with the constant range
   when it is known. *)
type origin = { root : int; range : (int * int) option }

type scope = {
  rank : (int, int) Hashtbl.t; (* variable -> region rank *)
  origins : (int, origin list) Hashtbl.t; (* slice variable -> storage it may view *)
  depth : (int, int) Hashtbl.t; (* variable -> declaration depth *)
  mutable changed : bool;
}

let constant_value = function
  | Typed_integer ({ negative = false; digits; _ }, _) -> int_of_string_opt digits
  | _ -> None

let rec place_root = function
  | Typed_local (id, _, _, _) -> Some (`Local id)
  | Typed_parameter (name, _, _) -> Some (`Parameter name)
  | Typed_tuple_element (inner, _, _, _) | Typed_index (inner, _, _, _) -> place_root inner
  | _ -> None

let analyze_function
    ~(report : code:string -> span:Opal_span.t -> notes:string list -> string -> unit)
    (fn : typed_function_decl) =
  let scope =
    {
      rank = Hashtbl.create 16;
      origins = Hashtbl.create 16;
      depth = Hashtbl.create 16;
      changed = false;
    }
  in
  let parameter_ids = Hashtbl.create 8 in
  let mutable_parameters = Hashtbl.create 8 in
  List.iter
    (fun (p : typed_parameter) ->
      Hashtbl.replace parameter_ids p.typed_name p.typed_local_id;
      Hashtbl.replace scope.depth p.typed_local_id 0;
      if p.typed_mutable then Hashtbl.replace mutable_parameters p.typed_local_id ();
      if carries_slice p.typed_type then Hashtbl.replace scope.rank p.typed_local_id caller_region)
    fn.typed_parameters;
  let rank_of_variable id = Option.value ~default:static_region (Hashtbl.find_opt scope.rank id) in
  let join_rank id rank =
    if rank > rank_of_variable id then begin
      Hashtbl.replace scope.rank id rank;
      scope.changed <- true
    end
  in
  let join_origins id origins =
    let current = Option.value ~default:[] (Hashtbl.find_opt scope.origins id) in
    let merged =
      List.fold_left (fun all o -> if List.mem o all then all else o :: all) current origins
    in
    if List.length merged <> List.length current then begin
      Hashtbl.replace scope.origins id merged;
      scope.changed <- true
    end
  in
  let storage_depth = function
    | `Local id -> Option.value ~default:0 (Hashtbl.find_opt scope.depth id)
    | `Parameter _ -> 0
  in
  let parameter_origin_root name =
    match Hashtbl.find_opt parameter_ids name with Some id -> id | None -> -1
  in
  let root_id = function `Local id -> id | `Parameter name -> parameter_origin_root name in
  let rec region expr =
    match expr with
    | Typed_slice { slice_base; _ } -> (
        match type_of slice_base with
        | Slice _ -> region slice_base
        | _ -> (
            match place_root slice_base with
            | Some root -> local_region (storage_depth root)
            | None -> static_region))
    | Typed_local (id, _, t, _) -> if carries_slice t then rank_of_variable id else static_region
    | Typed_parameter (name, t, _) ->
        if carries_slice t then
          match Hashtbl.find_opt parameter_ids name with
          | Some id -> rank_of_variable id
          | None -> caller_region
        else static_region
    | Typed_call (_, arguments, _, _) ->
        List.fold_left
          (fun rank (a : typed_call_argument) -> max rank (region a.typed_argument_value))
          static_region arguments
    | Typed_tuple (elements, _, _) | Typed_array (elements, _, _) ->
        List.fold_left (fun rank e -> max rank (region e)) static_region elements
    | Typed_array_repeat (value, _, _, _) -> region value
    | Typed_tuple_element (inner, _, t, _) | Typed_index (inner, _, t, _) ->
        if carries_slice t then region inner else static_region
    | Typed_convert (_, inner, _, _) -> region inner
    | Typed_if_expression c ->
        List.fold_left
          (fun rank (b : typed_conditional_branch) ->
            match b.typed_branch_result with Some r -> max rank (region r) | None -> rank)
          static_region c.typed_conditional_branches
    | _ -> static_region
  in
  let rec origins_of expr =
    match expr with
    | Typed_slice { slice_base; slice_lower; slice_upper; slice_inclusive; _ } -> (
        match type_of slice_base with
        | Slice _ -> origins_of slice_base
        | Array (length, _) -> (
            match place_root slice_base with
            | Some root ->
                let low = match slice_lower with None -> Some 0 | Some e -> constant_value e in
                let high =
                  match slice_upper with
                  | None -> Some length
                  | Some e ->
                      Option.map (fun n -> if slice_inclusive then n + 1 else n) (constant_value e)
                in
                let range = match (low, high) with Some a, Some b -> Some (a, b) | _ -> None in
                [ { root = root_id root; range } ]
            | None -> [])
        | _ -> [])
    | Typed_local (id, _, t, _) ->
        if carries_slice t then Option.value ~default:[] (Hashtbl.find_opt scope.origins id) else []
    | Typed_parameter (name, t, _) ->
        if carries_slice t then [ { root = parameter_origin_root name; range = None } ] else []
    | Typed_call (_, arguments, _, _) ->
        List.concat_map
          (fun (a : typed_call_argument) -> origins_of a.typed_argument_value)
          arguments
    | Typed_tuple (elements, _, _) | Typed_array (elements, _, _) ->
        List.concat_map origins_of elements
    | Typed_convert (_, inner, _, _) -> origins_of inner
    | _ -> []
  in
  let overlap a b =
    a.root = b.root
    && match (a.range, b.range) with Some (x, y), Some (u, v) -> x < v && u < y | _ -> true
  in
  (* Storage being iterated by enclosing [for item in s] loops; the body may not write it. *)
  let iterating : origin list list ref = ref [] in
  let check_iteration_write span written =
    if
      List.exists
        (fun viewed -> List.exists (fun w -> List.exists (overlap w) viewed) written)
        !iterating
    then
      report ~code:"S0077" ~span
        ~notes:[ "the loop reads this storage through the iterated slice" ]
        "the loop body cannot write storage that the loop is iterating"
  in
  let check_call_aliasing span (arguments : typed_call_argument list) =
    let writable =
      List.mapi
        (fun i (a : typed_call_argument) ->
          let v = a.typed_argument_value in
          let mutable_slice = match type_of v with Slice (true, _) -> true | _ -> false in
          (i, v, mutable_slice))
        arguments
    in
    List.iter
      (fun (i, v, is_mutable) ->
        if is_mutable then
          List.iter
            (fun (j, w, _) ->
              if i <> j && carries_slice (type_of w) then
                let a = origins_of v and b = origins_of w in
                if List.exists (fun x -> List.exists (overlap x) b) a then
                  report ~code:"S0075" ~span
                    ~notes:[ "a mutable slice cannot overlap another argument of the same call" ]
                    "a mutable slice argument overlaps another argument")
            writable)
      writable
  in
  let rec walk_expression ~final depth expr =
    let again = walk_expression ~final depth in
    match expr with
    | Typed_call (_, arguments, _, span) ->
        List.iter (fun (a : typed_call_argument) -> again a.typed_argument_value) arguments;
        if final then begin
          check_call_aliasing span arguments;
          if !iterating <> [] then
            List.iter
              (fun (a : typed_call_argument) ->
                let v = a.typed_argument_value in
                let written =
                  match type_of v with
                  | Slice (true, _) -> origins_of v
                  | _ -> []
                in
                check_iteration_write span written)
              arguments
        end
    | Typed_unary_negate (e, _, _)
    | Typed_unary (_, e, _, _)
    | Typed_convert (_, e, _, _)
    | Typed_tuple_element (e, _, _, _)
    | Typed_array_repeat (e, _, _, _)
    | Typed_array_length (e, _, _)
    | Typed_slice_length (e, _) ->
        again e
    | Typed_binary (a, _, b, _, _) | Typed_index (a, b, _, _) ->
        again a;
        again b
    | Typed_tuple (es, _, _) | Typed_array (es, _, _) | Typed_debug_print (_, es, _) ->
        List.iter again es
    | Typed_slice s ->
        again s.slice_base;
        Option.iter again s.slice_lower;
        Option.iter again s.slice_upper
    | Typed_if_expression c -> walk_conditional ~final depth c
    | Typed_loop_expression l -> walk_statements ~final (depth + 1) l.typed_loop_body
    | _ -> ()
  and walk_conditional ~final depth (c : typed_conditional) =
    List.iter
      (fun (b : typed_conditional_branch) ->
        Option.iter (walk_expression ~final depth) b.typed_branch_condition;
        walk_statements ~final (depth + 1) b.typed_branch_body;
        Option.iter (walk_expression ~final (depth + 1)) b.typed_branch_result)
      c.typed_conditional_branches
  and walk_statements ~final depth statements = List.iter (walk_statement ~final depth) statements
  and walk_statement ~final depth statement =
    match statement with
    | Typed_block (body, _) -> walk_statements ~final (depth + 1) body
    | Typed_return (value, span) ->
        Option.iter
          (fun v ->
            walk_expression ~final depth v;
            if final && carries_slice (type_of v) && region v > caller_region then
              report ~code:"S0076" ~span
                ~notes:[ "a slice cannot outlive the array it views" ]
                "this slice refers to storage that ends with the function")
          value
    | Typed_expression (e, _) -> walk_expression ~final depth e
    | Typed_define d ->
        Hashtbl.replace scope.depth d.local_id depth;
        Option.iter
          (fun v ->
            walk_expression ~final depth v;
            if carries_slice d.local_type then begin
              join_rank d.local_id (region v);
              join_origins d.local_id (origins_of v)
            end)
          d.local_initializer
    | Typed_assign a ->
        List.iter
          (function Typed_element e -> walk_expression ~final depth e | Typed_field _ -> ())
          a.target_path;
        walk_expression ~final depth a.target_value;
        if final && !iterating <> [] then
          check_iteration_write a.target_span
            (match Hashtbl.find_opt scope.origins a.target_id with
            | Some origins when a.target_path <> [] -> origins
            | _ -> []);
        if carries_slice (type_of a.target_value) then begin
          let value_rank = region a.target_value in
          let cap =
            if Hashtbl.mem mutable_parameters a.target_id then caller_region
            else local_region (Option.value ~default:0 (Hashtbl.find_opt scope.depth a.target_id))
          in
          if final && value_rank > cap then
            report ~code:"S0076" ~span:a.target_span
              ~notes:[ "a slice cannot be stored in a variable that outlives its array" ]
              (Printf.sprintf "this slice refers to storage that ends before '%s' does"
                 a.target_name);
          join_rank a.target_id value_rank;
          join_origins a.target_id (origins_of a.target_value)
        end
    | Typed_if_statement c -> walk_conditional ~final depth c
    | Typed_loop_statement l ->
        (match l.typed_loop_kind with
        | Typed_for_loop f ->
            Hashtbl.replace scope.depth f.typed_item_id (depth + 1);
            walk_expression ~final depth f.typed_start_value;
            walk_expression ~final depth f.typed_end_value
        | Typed_while_loop c -> walk_expression ~final depth c
        | Typed_infinite_loop -> ());
        let viewed =
          match l.typed_loop_kind with
          | Typed_for_loop { typed_item_name = "_index"; typed_end_value; _ } -> (
              match typed_end_value with
              | Typed_slice_length (e, _) -> origins_of e
              | Typed_array_length (e, _, _) -> (
                  match place_root e with
                  | Some root -> [ { root = root_id root; range = None } ]
                  | None -> [])
              | _ -> [])
          | _ -> []
        in
        let saved = !iterating in
        if viewed <> [] then iterating := viewed :: saved;
        walk_statements ~final (depth + 1) l.typed_loop_body;
        iterating := saved
    | Typed_break b -> Option.iter (walk_expression ~final depth) b.typed_break_value
    | Typed_continue _ -> ()
  in
  let rec settle limit =
    scope.changed <- false;
    walk_statements ~final:false 0 fn.typed_body;
    if scope.changed && limit > 0 then settle (limit - 1)
  in
  settle 8;
  walk_statements ~final:true 0 fn.typed_body

let check (program : typed_program) =
  let diagnostics = ref [] in
  let report ?(code = "S0076") ?span ?notes message =
    diagnostics := Opal_diagnostic.error ~code ?span ?notes message :: !diagnostics
  in
  let report ~code ~span ~notes message = report ~code ~span ~notes message in
  List.iter (analyze_function ~report) program.typed_functions;
  List.rev !diagnostics
