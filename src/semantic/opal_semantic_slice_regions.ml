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
  | Slice _ | View _ | Str -> true
  | Tuple elements -> List.exists carries_slice elements
  | Overlay (tag, variants) -> carries_slice (Tuple (overlay_elements tag variants))
  | Array (_, element) -> carries_slice element
  | _ -> false

let rec type_of = function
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
  | Typed_zero (t, _)
  | Typed_tuple (_, t, _)
  | Typed_struct (_, _, t, _)
  | Typed_tuple_element (_, _, t, _)
  | Typed_array (_, t, _)
  | Typed_array_repeat (_, _, t, _)
  | Typed_index (_, _, t, _) ->
      t
  | Typed_slice { slice_type; _ } -> slice_type
  | Typed_view { view_type; _ } -> view_type
  | Typed_deref (_, t, _) -> t
  | Typed_move (inner, _) -> type_of inner
  | Typed_if_expression c -> c.typed_conditional_type
  | Typed_loop_expression l -> l.typed_loop_result_type
  | Typed_boolean _ -> Bool
  | Typed_character _ -> Char
  | Typed_string _ -> Str
  | Typed_array_length _ | Typed_slice_length _ -> Usize
  | Typed_debug_print _ -> Void
  | Typed_debug_read_i32 _ -> Signed 32

(* The storage a slice of [base] points into: a root variable, with the constant range
   when it is known. *)
type origin = {
  root : int;
  fields : int list;
  range : (int * int) option;
  region : bool; (* storage handed out by a region: separate allocations never overlap *)
}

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

(* The variable a place is rooted in and the tuple fields leading to it. An array index closes
   the path: what lies below an element is not told apart. *)
let place_loc place =
  let rec go = function
    | Typed_local (id, _, _, _) -> Some (`Local id, [], false)
    | Typed_parameter (name, _, _) -> Some (`Parameter name, [], false)
    | Typed_tuple_element (inner, index, _, _) ->
        Option.map
          (fun (root, fields, closed) ->
            if closed then (root, fields, closed) else (root, fields @ [ index ], closed))
          (go inner)
    | Typed_index (inner, _, _, _) ->
        Option.map (fun (root, fields, _) -> (root, fields, true)) (go inner)
    | Typed_deref (inner, _, _) -> go inner
    | _ -> None
  in
  Option.map (fun (root, fields, _) -> (root, fields)) (go place)

let place_root place = Option.map fst (place_loc place)

let rec has_deref = function
  | Typed_deref _ -> true
  | Typed_tuple_element (inner, _, _, _) | Typed_index (inner, _, _, _) -> has_deref inner
  | _ -> false

let span_of = function
  | Typed_view { view_span; _ } -> view_span
  | Typed_slice { slice_span; _ } -> slice_span
  | _ -> invalid_arg "span_of: not a borrow"

(* A chain of tuple fields rooted at a plain variable: [p.0.1]. *)
let rec field_chain = function
  | Typed_local (id, _, _, _) -> Some (id, [])
  | Typed_tuple_element (inner, index, _, _) ->
      Option.map (fun (id, fields) -> (id, fields @ [ index ])) (field_chain inner)
  | _ -> None

type event = {
  t : int;
  path : (int * int) list; (* the branches taken: (conditional, branch) *)
  locs : origin list;
  actor : int option; (* the borrow variable the access goes through *)
  write : bool;
  shared : bool; (* an allocation: borrows its region without excluding other allocations *)
  span : Opal_span.t;
}

type holder = {
  id : int;
  name : string;
  mutable_borrow : bool;
  def_time : int;
  def_path : (int * int) list;
  origins : origin list;
  parents : int list; (* borrow variables this one was derived from *)
  mutable uses : (int * (int * int) list) list;
}

let analyze_function ~(bound : string -> int option)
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
        match type_of slice_base with
        | Slice _ | Str -> region slice_base
        | _ -> place_region slice_base)
    | Typed_view { view_operand; _ } -> place_region view_operand
    | Typed_deref (inner, _, _) -> region inner
    | Typed_move (inner, _) -> region inner
    | Typed_local (id, _, t, _) -> if carries_slice t then rank_of_variable id else static_region
    | Typed_parameter (name, t, _) ->
        if carries_slice t then
          match Hashtbl.find_opt parameter_ids name with
          | Some id -> rank_of_variable id
          | None -> caller_region
        else static_region
    | Typed_call (callee, arguments, _, _) ->
        (* The argument named by [in] is the region the result lives in. *)
        let owner = bound callee in
        List.fold_left
          (fun rank (i, (a : typed_call_argument)) ->
            let value = a.typed_argument_value in
            max rank (if owner = Some i then place_region value else region value))
          static_region
          (List.mapi (fun i a -> (i, a)) arguments)
    | Typed_tuple (elements, _, _) | Typed_struct (elements, _, _, _) | Typed_array (elements, _, _)
      ->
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
        | Slice _ | Str -> origins_of slice_base
        | Array (length, _) -> (
            match place_loc slice_base with
            | Some (root, fields) ->
                let low = match slice_lower with None -> Some 0 | Some e -> constant_value e in
                let high =
                  match slice_upper with
                  | None -> Some length
                  | Some e ->
                      Option.map (fun n -> if slice_inclusive then n + 1 else n) (constant_value e)
                in
                let range = match (low, high) with Some a, Some b -> Some (a, b) | _ -> None in
                [ { root = root_id root; fields; range; region = false } ]
            | None -> [])
        | _ -> [])
    | Typed_view { view_operand; _ } -> (
        match place_loc view_operand with
        | Some (root, fields) -> [ { root = root_id root; fields; range = None; region = false } ]
        | None -> [])
    | Typed_deref (inner, _, _) -> origins_of inner
    | Typed_move (inner, _) -> origins_of inner
    | Typed_local (id, _, t, _) ->
        if carries_slice t then Option.value ~default:[] (Hashtbl.find_opt !current.views id)
        else []
    | Typed_parameter (name, t, _) ->
        if carries_slice t then
          [ { root = parameter_origin_root name; fields = []; range = None; region = false } ]
        else []
    | Typed_call (callee, arguments, result, _) ->
        List.concat_map
          (fun (i, (a : typed_call_argument)) ->
            let value = a.typed_argument_value in
            (* A borrow returned from a call borrows what the call received as [mut]. *)
            let from_place =
              if
                a.typed_argument_mutable
                && match result with View _ | Slice _ | Str -> true | _ -> false
              then
                match (type_of value, place_loc value) with
                | (View _ | Slice _ | Str), _ | _, None -> []
                | _, Some (root, fields) ->
                    [
                      { root = root_id root; fields; range = None; region = bound callee = Some i };
                    ]
              else []
            in
            from_place @ origins_of value)
          (List.mapi (fun i a -> (i, a)) arguments)
    | Typed_tuple (elements, _, _) | Typed_struct (elements, _, _, _) | Typed_array (elements, _, _)
      ->
        List.concat_map origins_of elements
    | Typed_convert (_, inner, _, _) -> origins_of inner
    | _ -> []
  in
  let overlap a b =
    (* Two allocations from one region are different storage. *)
    if a.region && b.region then false
    else
      let rec prefix x y =
        match (x, y) with [], _ | _, [] -> true | i :: xs, j :: ys -> i = j && prefix xs ys
      in
      a.root = b.root && prefix a.fields b.fields
      && (a.fields <> b.fields
         || match (a.range, b.range) with Some (x, y), Some (u, v) -> x < v && u < y | _ -> true)
  in
  (* Lexical exclusivity of [mut view] and [mut []T]. Every access to storage is an event; a
     mutable borrow held in a variable is live from its definition to its last use, and any
     event on overlapping storage in between that is not made through the borrow itself (or
     through a borrow derived from it) is a conflict. *)
  let time = ref 0 in
  let branch_path : (int * int) list ref = ref [] in
  let condition_count = ref 0 in
  let events : event list ref = ref [] in
  let holders : (int, holder list ref) Hashtbl.t = Hashtbl.create 8 in
  let recent_holders : int list ref = ref [] in
  let tick () =
    incr time;
    !time
  in
  let is_borrow_type = function View _ | Slice _ | Str -> true | _ -> false in
  (* A [Region] built over a buffer holds that buffer, like a mutable borrow, until its last use. *)
  let holds_type t = is_borrow_type t || t = Region in
  let is_mut_borrow = function View (true, _) | Slice (true, _) -> true | _ -> false in
  let access ?(write = false) ?(shared = false) ~actor span locs =
    events := { t = tick (); path = !branch_path; locs; actor; write; shared; span } :: !events
  in
  let latest id =
    match Hashtbl.find_opt holders id with Some { contents = h :: _ } -> Some h | _ -> None
  in
  let use_holder ?(write = false) span id =
    match latest id with
    | None -> ()
    | Some h ->
        let locs = Option.value ~default:h.origins (Hashtbl.find_opt !current.views id) in
        access ~write ~actor:(Some id) span locs;
        h.uses <- (!time, !branch_path) :: h.uses;
        recent_holders := id :: !recent_holders
  in
  let register_holder id name typ origins parents =
    let record =
      {
        id;
        name;
        mutable_borrow = is_mut_borrow typ || typ = Region;
        def_time = tick ();
        def_path = !branch_path;
        origins;
        parents;
        uses = [];
      }
    in
    match Hashtbl.find_opt holders id with
    | Some list -> list := record :: !list
    | None -> Hashtbl.replace holders id (ref [ record ])
  in
  let ancestors id =
    let seen = Hashtbl.create 8 in
    let rec go id =
      if Hashtbl.mem seen id then []
      else begin
        Hashtbl.replace seen id ();
        match latest id with None -> [ id ] | Some h -> id :: List.concat_map go h.parents
      end
    in
    go id
  in
  let exclusive a b =
    List.exists (fun (c, i) -> List.exists (fun (c', j) -> c = c' && i <> j) b) a
  in
  let check_exclusivity () =
    let reported = Hashtbl.create 8 in
    Hashtbl.iter
      (fun _ list ->
        List.iter
          (fun h ->
            List.iter
              (fun e ->
                let through_borrow =
                  match e.actor with Some a -> List.mem h.id (ancestors a) | None -> false
                in
                if
                  (not e.shared) && (h.mutable_borrow || e.write) && (not through_borrow)
                  && e.t > h.def_time
                  && (not (exclusive e.path h.def_path))
                  && List.exists (fun o -> List.exists (overlap o) h.origins) e.locs
                  && List.exists (fun (t, p) -> t > e.t && not (exclusive e.path p)) h.uses
                  && not (Hashtbl.mem reported e.span.start_pos.offset)
                then begin
                  Hashtbl.replace reported e.span.start_pos.offset ();
                  report ~code:"S0082" ~span:e.span
                    ~notes:
                      [
                        Printf.sprintf "'%s' %s this storage and is used later" h.name
                          (if h.mutable_borrow then "holds a mutable borrow of"
                           else "holds a read-only borrow of");
                      ]
                    (if h.mutable_borrow then
                       "this storage is mutably borrowed and cannot be accessed meanwhile"
                     else "this storage is borrowed and cannot be written meanwhile")
                end)
              !events)
          !list)
      holders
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
    | Typed_call (callee, arguments, _, span) ->
        List.iteri
          (fun i (a : typed_call_argument) ->
            (* The region an allocation is made in is named, not read or written. *)
            match a.typed_argument_value with
            | Typed_local _ when bound callee = Some i -> ()
            | value -> again value)
          arguments;
        if final then
          List.iteri
            (fun i (a : typed_call_argument) ->
              let value = a.typed_argument_value in
              if a.typed_argument_mutable && not (is_borrow_type (type_of value)) then
                match place_loc value with
                | Some (root, fields) when not (has_deref value) ->
                    access ~write:true
                      ~shared:(bound callee = Some i)
                      ~actor:None span
                      [ { root = root_id root; fields; range = None; region = false } ]
                | _ -> ())
            arguments;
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
    | Typed_move (Typed_local (id, _, Region, span), _) when final ->
        access ~write:true ~actor:None span
          [ { root = id; fields = []; range = None; region = false } ];
        use_holder span id
    | Typed_move (Typed_local (id, _, t, span), _) when final && not (is_borrow_type t) ->
        (* Moving a variable ends it: nothing derived from it may still be in use. *)
        access ~write:true ~actor:None span
          [ { root = id; fields = []; range = None; region = false } ]
    | Typed_view { view_type = View (true, _); view_operand = place; _ } as creation when final ->
        again place;
        if
          (not (has_deref place))
          && match place_root place with Some (`Local id) -> latest id = None | _ -> true
        then access ~write:true ~actor:None (span_of creation) (origins_of creation)
    | Typed_slice { slice_type = Slice (true, _); slice_base; slice_lower; slice_upper; _ } as
      creation
      when final -> (
        again slice_base;
        Option.iter again slice_lower;
        Option.iter again slice_upper;
        match type_of slice_base with
        | Array _ when not (has_deref slice_base) ->
            access ~write:true ~actor:None (span_of creation) (origins_of creation)
        | _ -> ())
    | Typed_tuple_element (_, _, _, span) as chain when final && field_chain chain <> None ->
        let id, fields = Option.get (field_chain chain) in
        access ~actor:None span [ { root = id; fields; range = None; region = false } ]
    | Typed_unary_negate (e, _, _)
    | Typed_unary (_, e, _, _)
    | Typed_convert (_, e, _, _)
    | Typed_tuple_element (e, _, _, _)
    | Typed_array_repeat (e, _, _, _)
    | Typed_array_length (e, _, _)
    | Typed_slice_length (e, _)
    | Typed_deref (e, _, _)
    | Typed_move (e, _)
    | Typed_view { view_operand = e; _ } ->
        again e
    | Typed_index (Typed_local (id, _, (Array _ as array_type), span), position, _, _)
      when final && not (is_borrow_type array_type) ->
        again position;
        let range =
          Option.map
            (fun n -> (n, n + 1))
            (match position with Typed_integer _ -> constant_value position | _ -> None)
        in
        access ~actor:None span [ { root = id; fields = []; range; region = false } ]
    | Typed_local (id, _, t, span) when final ->
        if holds_type t then use_holder span id
        else access ~actor:None span [ { root = id; fields = []; range = None; region = false } ]
    | Typed_parameter (name, t, span) when final && not (is_borrow_type t) ->
        access ~actor:None span
          [ { root = parameter_origin_root name; fields = []; range = None; region = false } ]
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
    incr condition_count;
    let condition_id = !condition_count in
    let outer_path = !branch_path in
    List.iteri
      (fun index (b : typed_conditional_branch) ->
        branch_path := (condition_id, index) :: outer_path;
        current := copy_state entry;
        (match b.typed_branch_condition with
        | Some condition -> walk_expression ~final depth condition
        | None -> has_else := true);
        walk_statements ~final (depth + 1) b.typed_branch_body;
        Option.iter (walk_expression ~final (depth + 1)) b.typed_branch_result;
        join_into outcome !current)
      c.typed_conditional_branches;
    branch_path := outer_path;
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
    | Typed_block (body, _) | Typed_defer (body, _) -> walk_statements ~final (depth + 1) body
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
            let saved = !recent_holders in
            recent_holders := [];
            walk_expression ~final depth v;
            let parents = !recent_holders in
            recent_holders := saved;
            if final && holds_type d.local_type then
              register_holder d.local_id d.local_name d.local_type (origins_of v) parents;
            if carries_slice d.local_type then
              set_variable ~replace:true d.local_id (region v) (origins_of v))
          d.local_initializer
    | Typed_assign a ->
        List.iter
          (function
            | Typed_element e -> walk_expression ~final depth e
            | Typed_field _ | Typed_deref_step -> ())
          a.target_path;
        let saved_holders = !recent_holders in
        recent_holders := [];
        walk_expression ~final depth a.target_value;
        let parents = !recent_holders in
        recent_holders := saved_holders;
        if final then begin
          let target_borrow = holds_type a.target_type in
          if a.target_path = [] && target_borrow then
            register_holder a.target_id a.target_name a.target_type (origins_of a.target_value)
              parents
          else if latest a.target_id <> None then use_holder ~write:true a.target_span a.target_id
          else
            let rec leading = function
              | Typed_field i :: rest ->
                  let fields, remaining = leading rest in
                  (i :: fields, remaining)
              | rest -> ([], rest)
            in
            let fields, remaining = leading a.target_path in
            let range =
              match remaining with
              | [ Typed_element (Typed_integer _ as position) ] ->
                  Option.map (fun n -> (n, n + 1)) (constant_value position)
              | _ -> None
            in
            access ~write:true ~actor:None a.target_span
              [ { root = a.target_id; fields; range; region = false } ]
        end;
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
              match place_loc e with
              | Some (root, fields) ->
                  [ { root = root_id root; fields; range = None; region = false } ]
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
    let started = !time in
    walk_loop ~final depth ~head
      ~infinite:(l.typed_loop_kind = Typed_infinite_loop)
      l.typed_loop_body;
    iterating := saved;
    (* A borrow made before the loop and used inside it stays live until the loop ends. *)
    if final then begin
      let ended = tick () in
      Hashtbl.iter
        (fun _ list ->
          match !list with
          | h :: _ when h.def_time < started && List.exists (fun (t, _) -> t > started) h.uses ->
              h.uses <- (ended, !branch_path) :: h.uses
          | _ -> ())
        holders
    end
  in
  walk_statements ~final:true 0 fn.typed_body;
  check_exclusivity ()

let check (program : typed_program) =
  let diagnostics = ref [] in
  let report ?(code = "S0076") ?span ?notes message =
    diagnostics := Opal_diagnostic.error ~code ?span ?notes message :: !diagnostics
  in
  let report ~code ~span ~notes message = report ~code ~span ~notes message in
  let bound_table = Hashtbl.create 8 in
  Hashtbl.replace bound_table "opal.region.alloc" 0;
  Hashtbl.replace bound_table "opal.region.alloc_slice" 0;
  Hashtbl.replace bound_table "opal.str.concat" 0;
  List.iter
    (fun (f : typed_function_decl) ->
      Option.iter (Hashtbl.replace bound_table f.typed_name) f.typed_return_in)
    program.typed_functions;
  let bound name = Hashtbl.find_opt bound_table name in
  List.iter (analyze_function ~bound ~report) program.typed_functions;
  List.rev !diagnostics
