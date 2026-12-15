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
  | Slice _ | View _ -> true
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
  | Typed_view { view_type; _ } -> view_type
  | Typed_deref (_, t, _) -> t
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

(* The state at one program point: the region and origins of each slice-carrying variable. *)
type state = {
  ranks : (int, int) Hashtbl.t;
  views : (int, origin list) Hashtbl.t;
  mutable dead : bool; (* the point cannot be reached, as after a [return] *)
}

type scope = { depth : (int, int) Hashtbl.t (* variable -> declaration depth *) }

let constant_value = function
  | Typed_integer ({ negative = false; digits; _ }, _) -> int_of_string_opt digits
  | _ -> None

let rec place_root = function
  | Typed_local (id, _, _, _) -> Some (`Local id)
  | Typed_parameter (name, _, _) -> Some (`Parameter name)
  | Typed_tuple_element (inner, _, _, _)
  | Typed_index (inner, _, _, _)
  | Typed_deref (inner, _, _) ->
      place_root inner
  | _ -> None

let analyze_function
    ~(report : code:string -> span:Opal_span.t -> notes:string list -> string -> unit)
    (fn : typed_function_decl) =
  let scope = { depth = Hashtbl.create 16 } in
  let current = ref { ranks = Hashtbl.create 16; views = Hashtbl.create 16; dead = false } in
  let copy_state st =
    { ranks = Hashtbl.copy st.ranks; views = Hashtbl.copy st.views; dead = st.dead }
  in
  (* [join_into target other]: the state where either path may have been taken. *)
  let join_into target other =
    if other.dead then ()
    else if target.dead then begin
      Hashtbl.reset target.ranks;
      Hashtbl.reset target.views;
      Hashtbl.iter (Hashtbl.replace target.ranks) other.ranks;
      Hashtbl.iter (Hashtbl.replace target.views) other.views;
      target.dead <- false
    end
    else begin
      Hashtbl.iter
        (fun id rank ->
          let mine = Option.value ~default:static_region (Hashtbl.find_opt target.ranks id) in
          Hashtbl.replace target.ranks id (max mine rank))
        other.ranks;
      Hashtbl.iter
        (fun id origins ->
          let mine = Option.value ~default:[] (Hashtbl.find_opt target.views id) in
          Hashtbl.replace target.views id
            (List.fold_left (fun all o -> if List.mem o all then all else o :: all) mine origins))
        other.views
    end
  in
  let same_state a b =
    let sorted table = List.sort compare (List.of_seq (Hashtbl.to_seq table)) in
    let norm table = List.map (fun (k, v) -> (k, List.sort compare v)) (sorted table) in
    a.dead = b.dead && sorted a.ranks = sorted b.ranks && norm a.views = norm b.views
  in
  let parameter_ids = Hashtbl.create 8 in
  let mutable_parameters = Hashtbl.create 8 in
  List.iter
    (fun (p : typed_parameter) ->
      Hashtbl.replace parameter_ids p.typed_name p.typed_local_id;
      Hashtbl.replace scope.depth p.typed_local_id 0;
      if p.typed_mutable then Hashtbl.replace mutable_parameters p.typed_local_id ();
      if carries_slice p.typed_type then
        Hashtbl.replace !current.ranks p.typed_local_id caller_region)
    fn.typed_parameters;
  let rank_of_variable id =
    Option.value ~default:static_region (Hashtbl.find_opt !current.ranks id)
  in
  (* A whole-variable assignment replaces what the variable may view; an element write adds. *)
  let set_variable ~replace id rank origins =
    let st = !current in
    if replace then begin
      Hashtbl.replace st.ranks id rank;
      Hashtbl.replace st.views id origins
    end
    else begin
      Hashtbl.replace st.ranks id (max rank (rank_of_variable id));
      let mine = Option.value ~default:[] (Hashtbl.find_opt st.views id) in
      Hashtbl.replace st.views id
        (List.fold_left (fun all o -> if List.mem o all then all else o :: all) mine origins)
    end
  in
  let parameter_origin_root name =
    match Hashtbl.find_opt parameter_ids name with Some id -> id | None -> -1
  in
  let root_id = function `Local id -> id | `Parameter name -> parameter_origin_root name in
  (* The region of the storage a place names: a variable's own scope, the caller for a [mut]
     parameter, or whatever a slice or view along the way points into. *)
  let rec place_region place =
    match place with
    | Typed_local (id, _, _, _) ->
        if Hashtbl.mem mutable_parameters id then caller_region
        else local_region (Option.value ~default:0 (Hashtbl.find_opt scope.depth id))
    | Typed_parameter _ -> local_region 0
    | Typed_tuple_element (inner, _, _, _) -> place_region inner
    | Typed_index (inner, _, _, _) -> (
        match type_of inner with Slice _ -> region inner | _ -> place_region inner)
    | Typed_deref (inner, _, _) -> region inner
    | _ -> static_region
  and region expr =
    match expr with
    | Typed_slice { slice_base; _ } -> (
        match type_of slice_base with Slice _ -> region slice_base | _ -> place_region slice_base)
    | Typed_view { view_operand; _ } -> place_region view_operand
    | Typed_deref (inner, _, _) -> region inner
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
    | Typed_view { view_operand; _ } -> (
        match place_root view_operand with
        | Some root -> [ { root = root_id root; range = None } ]
        | None -> [])
    | Typed_deref (inner, _, _) -> origins_of inner
    | Typed_local (id, _, t, _) ->
        if carries_slice t then Option.value ~default:[] (Hashtbl.find_opt !current.views id)
        else []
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
  let loop_exits : state ref list ref = ref [] in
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
                let written = match type_of v with Slice (true, _) -> origins_of v | _ -> [] in
                check_iteration_write span written)
              arguments
        end
    | Typed_unary_negate (e, _, _)
    | Typed_unary (_, e, _, _)
    | Typed_convert (_, e, _, _)
    | Typed_tuple_element (e, _, _, _)
    | Typed_array_repeat (e, _, _, _)
    | Typed_array_length (e, _, _)
    | Typed_slice_length (e, _)
    | Typed_deref (e, _, _)
    | Typed_view { view_operand = e; _ } ->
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
    | Typed_loop_expression l -> walk_loop_statement ~final depth l
    | _ -> ()
  and walk_conditional ~final depth (c : typed_conditional) =
    let entry = copy_state !current in
    let outcome = { ranks = Hashtbl.create 16; views = Hashtbl.create 16; dead = true } in
    let has_else = ref false in
    List.iter
      (fun (b : typed_conditional_branch) ->
        current := copy_state entry;
        (match b.typed_branch_condition with
        | Some condition -> walk_expression ~final depth condition
        | None -> has_else := true);
        walk_statements ~final (depth + 1) b.typed_branch_body;
        Option.iter (walk_expression ~final (depth + 1)) b.typed_branch_result;
        join_into outcome !current)
      c.typed_conditional_branches;
    if not !has_else then join_into outcome entry;
    current := outcome
  and walk_statements ~final depth statements = List.iter (walk_statement ~final depth) statements
  (* A loop body runs from the join of the entry and every way back to its head. The state is
     iterated to a fixed point without reports, then walked once more to report. *)
  and walk_loop ~final depth ~head ~infinite body =
    let entry = copy_state !current in
    let breaks = { ranks = Hashtbl.create 16; views = Hashtbl.create 16; dead = true } in
    let observed = ref (copy_state breaks) in
    let head_state = ref (copy_state entry) in
    let rec settle limit =
      current := copy_state !head_state;
      observed := copy_state breaks;
      loop_exits := observed :: !loop_exits;
      head ~final:false;
      walk_statements ~final:false (depth + 1) body;
      loop_exits := List.tl !loop_exits;
      let next = copy_state !head_state in
      join_into next !current;
      join_into next !observed;
      if (not (same_state next !head_state)) && limit > 0 then begin
        head_state := next;
        settle (limit - 1)
      end
      else head_state := next
    in
    settle 8;
    if final then begin
      current := copy_state !head_state;
      observed := copy_state breaks;
      loop_exits := observed :: !loop_exits;
      head ~final:true;
      walk_statements ~final:true (depth + 1) body;
      loop_exits := List.tl !loop_exits
    end;
    let after = copy_state breaks in
    join_into after !observed;
    if not infinite then join_into after !head_state;
    current := after
  and walk_statement ~final depth statement =
    match statement with
    | Typed_block (body, _) -> walk_statements ~final (depth + 1) body
    | Typed_return (value, span) ->
        Option.iter
          (fun v ->
            walk_expression ~final depth v;
            if final && carries_slice (type_of v) && region v > caller_region then
              report ~code:"S0076" ~span
                ~notes:[ "a slice or view cannot outlive the storage it refers to" ]
                "this slice or view refers to storage that ends with the function")
          value;
        !current.dead <- true
    | Typed_expression (e, _) -> walk_expression ~final depth e
    | Typed_define d ->
        Hashtbl.replace scope.depth d.local_id depth;
        Option.iter
          (fun v ->
            walk_expression ~final depth v;
            if carries_slice d.local_type then
              set_variable ~replace:true d.local_id (region v) (origins_of v))
          d.local_initializer
    | Typed_assign a ->
        List.iter
          (function
            | Typed_element e -> walk_expression ~final depth e
            | Typed_field _ | Typed_deref_step -> ())
          a.target_path;
        walk_expression ~final depth a.target_value;
        if final && !iterating <> [] then
          check_iteration_write a.target_span
            (match Hashtbl.find_opt !current.views a.target_id with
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
          set_variable ~replace:(a.target_path = []) a.target_id value_rank
            (origins_of a.target_value)
        end
    | Typed_if_statement c -> walk_conditional ~final depth c
    | Typed_loop_statement l -> walk_loop_statement ~final depth l
    | Typed_break b ->
        Option.iter (walk_expression ~final depth) b.typed_break_value;
        List.iter (fun target -> join_into !target !current) !loop_exits;
        !current.dead <- true
    | Typed_continue _ ->
        List.iter (fun target -> join_into !target !current) !loop_exits;
        !current.dead <- true
  and walk_loop_statement ~final depth (l : typed_loop) =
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
    let head ~final =
      match l.typed_loop_kind with
      | Typed_for_loop f ->
          Hashtbl.replace scope.depth f.typed_item_id (depth + 1);
          walk_expression ~final depth f.typed_start_value;
          walk_expression ~final depth f.typed_end_value
      | Typed_while_loop c -> walk_expression ~final depth c
      | Typed_infinite_loop -> ()
    in
    let saved = !iterating in
    if viewed <> [] then iterating := viewed :: saved;
    walk_loop ~final depth ~head
      ~infinite:(l.typed_loop_kind = Typed_infinite_loop)
      l.typed_loop_body;
    iterating := saved
  in
  walk_statements ~final:true 0 fn.typed_body

let check (program : typed_program) =
  let diagnostics = ref [] in
  let report ?(code = "S0076") ?span ?notes message =
    diagnostics := Opal_diagnostic.error ~code ?span ?notes message :: !diagnostics
  in
  let report ~code ~span ~notes message = report ~code ~span ~notes message in
  List.iter (analyze_function ~report) program.typed_functions;
  List.rev !diagnostics
