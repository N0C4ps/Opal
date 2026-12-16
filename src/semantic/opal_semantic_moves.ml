(* Ownership of values that cannot be copied, checked on the typed program.

   A type is Copy, Affine or Linear. [mut view] and [mut []T] are affine: they are never copied
   implicitly, so a bare variable of such a type may only be borrowed (passed as an argument or
   used as a place); handing it over needs an explicit [move]. A moved variable is invalid until
   it is assigned again. Branches join to "moved if moved in any branch", and a loop must leave
   every variable it moves in the state it entered with. Linear types (resources that must be
   consumed exactly once) share the machinery; no linear type exists yet. *)
open Opal_ast
module Ids = Map.Make (Int)
module Id_set = Set.Make (Int)

type category = Copy | Affine | Linear

let rec category = function
  | Region -> Linear
  | View (true, _) | Slice (true, _) -> Affine
  | Tuple elements -> List.fold_left (fun worst t -> max_category worst (category t)) Copy elements
  | Overlay (tag, variants) -> category (Tuple (overlay_elements tag variants))
  | Array (_, element) -> category element
  | _ -> Copy

and max_category a b =
  match (a, b) with Linear, _ | _, Linear -> Linear | Affine, _ | _, Affine -> Affine | _ -> Copy

(* Data that may live in a region: no view, slice or region inside. *)
let rec plain = function
  | View _ | Slice _ | Str | Region -> false
  | Tuple elements -> List.for_all plain elements
  | Overlay (tag, variants) -> plain (Tuple (overlay_elements tag variants))
  | Array (_, element) -> plain element
  | _ -> true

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
  | Typed_index (_, _, t, _)
  | Typed_deref (_, t, _) ->
      t
  | Typed_slice { slice_type; _ } -> slice_type
  | Typed_view { view_type; _ } -> view_type
  | Typed_move (inner, _) -> type_of inner
  | Typed_if_expression c -> c.typed_conditional_type
  | Typed_loop_expression l -> l.typed_loop_result_type
  | Typed_boolean _ -> Bool
  | Typed_character _ -> Char
  | Typed_string _ -> Str
  | Typed_array_length _ | Typed_slice_length _ -> Usize
  | Typed_debug_print _ -> Void
  | Typed_debug_read_i32 _ -> Signed 32

(* [None] is a point that cannot be reached; otherwise the variables moved so far, with where. *)
type state = Opal_span.t Ids.t option

let join (a : state) (b : state) : state =
  match (a, b) with
  | None, other | other, None -> other
  | Some x, Some y -> Some (Ids.union (fun _ first _ -> Some first) x y)

type loop_frame = {
  id : int;
  entry : Opal_span.t Ids.t;
  declared_before : Id_set.t;
  mutable continues : state;
  mutable breaks : state;
}

let analyze_function ~(target : Opal_target.t) ~(category : value_type -> category)
    ~(report : code:string -> span:Opal_span.t -> notes:string list -> string -> unit)
    (fn : typed_function_decl) =
  let report ?(notes = []) ~code ~span message = report ~code ~span ~notes message in
  let state : state ref = ref (Some Ids.empty) in
  let declared = ref Id_set.empty in
  let linear = ref [] in
  let frames : loop_frame list ref = ref [] in
  let parameter_ids = Hashtbl.create 8 in
  List.iter
    (fun (p : typed_parameter) ->
      Hashtbl.replace parameter_ids p.typed_name p;
      declared := Id_set.add p.typed_local_id !declared;
      if p.typed_move && category p.typed_type = Copy then
        report ~code:"S0089" ~span:p.typed_span
          ~notes:[ "only 'mut view', 'mut []T' and linear values change owner" ]
          (Printf.sprintf "'%s' can be copied, so it cannot be a 'move' parameter" p.typed_name);
      if category p.typed_type = Linear && not p.typed_mutable then
        linear := (p.typed_local_id, p.typed_name, p.typed_span) :: !linear)
    fn.typed_parameters;
  (* Constant addresses of the writable registers this function maps. *)
  let mapped_registers = Hashtbl.create 4 in
  let moved_now () = match !state with Some m -> m | None -> Ids.empty in
  let check_live id name span =
    match !state with
    | Some moved when Ids.mem id moved ->
        report ~code:"S0084" ~span
          ~notes:[ Printf.sprintf "'%s' was moved earlier and has not been assigned again" name ]
          (Printf.sprintf "use of moved value '%s'" name)
    | _ -> ()
  in
  let mark_moved id span =
    match !state with Some m -> state := Some (Ids.add id span m) | None -> ()
  in
  let revive id = match !state with Some m -> state := Some (Ids.remove id m) | None -> () in
  let consume_error span name =
    report ~code:"S0086" ~span
      ~notes:[ "a 'mut view' or 'mut []T' is never copied; borrow it or hand it over with 'move'" ]
      (Printf.sprintf "'%s' cannot be used as a value without 'move'" name)
  in
  let check_linear_exit span =
    List.iter
      (fun (id, name, _) ->
        match !state with
        | Some moved when not (Ids.mem id moved) ->
            report ~code:"S0088" ~span
              ~notes:[ "a linear value must be moved or consumed exactly once" ]
              (Printf.sprintf "'%s' is never consumed" name)
        | _ -> ())
      !linear
  in
  let rec walk ~consume expr =
    let value = walk ~consume:false in
    match expr with
    | Typed_local (id, name, t, span) ->
        check_live id name span;
        if consume && category t <> Copy then consume_error span name
    | Typed_parameter (name, t, span) ->
        (match Hashtbl.find_opt parameter_ids name with
        | Some p -> check_live p.typed_local_id name span
        | None -> ());
        if consume && category t <> Copy then consume_error span name
    | Typed_move (inner, span) -> (
        match inner with
        | Typed_local (id, name, t, lspan) ->
            check_live id name lspan;
            if category t = Copy then
              report ~code:"S0087" ~span
                ~notes:[ "only values that cannot be copied are moved" ]
                (Printf.sprintf "'%s' can be copied, so it cannot be moved" name)
            else if
              match Hashtbl.find_opt parameter_ids name with
              | Some p -> p.typed_local_id = id && p.typed_mutable
              | None -> false
            then
              report ~code:"S0087" ~span
                (Printf.sprintf "'%s' is a 'mut' parameter of the caller and cannot be moved" name)
            else mark_moved id span
        | Typed_parameter (name, t, _) -> (
            match Hashtbl.find_opt parameter_ids name with
            | Some p when p.typed_move ->
                check_live p.typed_local_id name span;
                if category t = Copy then
                  report ~code:"S0087" ~span
                    ~notes:[ "only values that cannot be copied are moved" ]
                    (Printf.sprintf "'%s' can be copied, so it cannot be moved" name)
                else mark_moved p.typed_local_id span
            | _ ->
                report ~code:"S0087" ~span
                  ~notes:[ Printf.sprintf "declare it 'move %s' to take ownership" name ]
                  (Printf.sprintf "'%s' is borrowed from the caller and cannot be moved" name))
        | _ ->
            walk ~consume:false inner;
            report ~code:"S0087" ~span
              ~notes:[ "a value is moved as a whole variable, never by parts" ]
              "only a whole variable can be moved")
    | Typed_call (callee, arguments, result, span) ->
        (match (callee, result) with
        | ("opal.region.alloc" | "opal.region.alloc_slice"), (View (_, stored) | Slice (_, stored))
          when not (plain stored) ->
            report ~code:"S0093" ~span
              ~notes:
                [
                  "a region holds plain data only: numbers, tuples and arrays of them; a view, a \
                   slice or a Region could outlive what it points to";
                ]
              (Printf.sprintf "a value of type %s cannot be allocated in a region"
                 (Opal_integer.type_to_string stored))
        | "opal.hw.port_in", Unsigned (8 | 16 | 32) -> ()
        | "opal.hw.port_in", other ->
            report ~code:"S0102" ~span
              ~notes:[ "a port access is 8, 16 or 32 bits wide: use a u8, u16 or u32 value" ]
              (Printf.sprintf "a port cannot be read as %s" (Opal_integer.type_to_string other))
        | "opal.hw.port_out", _ -> (
            match arguments with
            | [ _; { typed_argument_value; _ } ] -> (
                match type_of typed_argument_value with
                | Unsigned (8 | 16 | 32) -> ()
                | other ->
                    report ~code:"S0102" ~span
                      ~notes:
                        [ "a port access is 8, 16 or 32 bits wide: use a u8, u16 or u32 value" ]
                      (Printf.sprintf "a port cannot be written with %s"
                         (Opal_integer.type_to_string other)))
            | _ -> ())
        | "opal.hw.mmio_map", Mmio (writable, stored) -> (
            let pointer_bits = Opal_target.pointer_bits target in
            let width =
              match stored with
              | Signed n | Unsigned n -> Some n
              | Isize | Usize -> Some pointer_bits
              | _ -> None
            in
            match width with
            | None ->
                report ~code:"S0096" ~span
                  ~notes:[ "a register is an integer of at most one machine word" ]
                  (Printf.sprintf "a register cannot hold a value of type %s"
                     (Opal_integer.type_to_string stored))
            | Some n when n > pointer_bits ->
                report ~code:"S0096" ~span
                  ~notes:
                    [
                      "a wider access is not one bus transaction; map the low and high words as \
                       separate registers";
                    ]
                  (Printf.sprintf "a %d-bit register is wider than the %d-bit machine word" n
                     pointer_bits)
            | Some n -> (
                match arguments with
                | [ { typed_argument_value = Typed_integer (literal, _); _ } ]
                  when not literal.negative -> (
                    match int_of_string_opt literal.digits with
                    | Some 0 ->
                        report ~code:"S0097" ~span
                          "a register cannot be mapped at address 0: the null address is never \
                           valid"
                    | Some address when address mod max 1 (n / 8) <> 0 ->
                        report ~code:"S0097" ~span
                          (Printf.sprintf "address 0x%x is not aligned to the %d-byte register"
                             address
                             (max 1 (n / 8)))
                    | Some address when writable ->
                        if Hashtbl.mem mapped_registers address then
                          report ~code:"S0098" ~span
                            ~notes:[ "the same literal address is already mapped as writable here" ]
                            (Printf.sprintf "address 0x%x is mapped as a writable register twice"
                               address)
                        else Hashtbl.replace mapped_registers address ()
                    | _ -> ())
                | _ -> ()))
        | _ -> ());
        List.iter
          (fun (a : typed_call_argument) -> walk ~consume:false a.typed_argument_value)
          arguments
    | Typed_tuple (elements, _, _) | Typed_struct (elements, _, _, _) | Typed_array (elements, _, _)
      ->
        List.iter (walk ~consume:true) elements
    | Typed_debug_print (_, arguments, _) -> List.iter value arguments
    | Typed_unary_negate (e, _, _)
    | Typed_unary (_, e, _, _)
    | Typed_convert (_, e, _, _)
    | Typed_tuple_element (e, _, _, _)
    | Typed_array_repeat (e, _, _, _)
    | Typed_array_length (e, _, _)
    | Typed_slice_length (e, _)
    | Typed_deref (e, _, _)
    | Typed_view { view_operand = e; _ } ->
        value e
    | Typed_binary (a, _, b, _, _) | Typed_index (a, b, _, _) ->
        value a;
        value b
    | Typed_slice s ->
        value s.slice_base;
        Option.iter value s.slice_lower;
        Option.iter value s.slice_upper
    | Typed_if_expression c -> walk_conditional ~consume c
    | Typed_loop_expression l -> walk_loop l
    | Typed_integer _ | Typed_float _ | Typed_boolean _ | Typed_character _ | Typed_string _
    | Typed_float_constant _ | Typed_zero _ | Typed_debug_read_i32 _ ->
        ()
  and walk_conditional ~consume (c : typed_conditional) =
    let outcome = ref None in
    let ends = ref [] in
    List.iter
      (fun (b : typed_conditional_branch) ->
        Option.iter (walk ~consume:false) b.typed_branch_condition;
        let after_condition = !state in
        let linear_outside = !linear in
        walk_statements b.typed_branch_body;
        Option.iter (walk ~consume) b.typed_branch_result;
        (* A linear value declared inside the branch lives and dies there. *)
        List.iter
          (fun ((id, name, span) as entry) ->
            if not (List.memq entry linear_outside) then
              match !state with
              | Some moved when not (Ids.mem id moved) ->
                  report ~code:"S0088" ~span
                    ~notes:[ "a linear value must be moved or consumed exactly once" ]
                    (Printf.sprintf "'%s' is never consumed" name)
              | _ -> ())
          !linear;
        linear := linear_outside;
        outcome := join !outcome !state;
        ends := !state :: !ends;
        state := after_condition)
      c.typed_conditional_branches;
    let has_else =
      List.exists
        (fun (b : typed_conditional_branch) -> b.typed_branch_condition = None)
        c.typed_conditional_branches
    in
    if not has_else then ends := !state :: !ends;
    (* A linear value must be consumed on every path: all branches or none. *)
    let live = List.filter_map Fun.id !ends in
    List.iter
      (fun (id, name, _) ->
        let consumed = List.filter (Ids.mem id) live in
        if consumed <> [] && List.length consumed <> List.length live then
          report ~code:"S0088" ~span:c.typed_conditional_span
            ~notes:[ "a linear value must be moved or consumed exactly once on every path" ]
            (Printf.sprintf "'%s' is consumed in only some branches" name))
      !linear;
    state := if has_else then !outcome else join !outcome !state
  and walk_loop (l : typed_loop) =
    let entry = moved_now () in
    let frame =
      { id = l.typed_loop_id; entry; declared_before = !declared; continues = None; breaks = None }
    in
    (match l.typed_loop_kind with
    | Typed_for_loop f ->
        walk ~consume:false f.typed_start_value;
        walk ~consume:false f.typed_end_value;
        walk ~consume:false f.typed_step_value;
        declared := Id_set.add f.typed_item_id !declared
    | Typed_while_loop condition -> walk ~consume:false condition
    | Typed_infinite_loop -> ());
    let after_head = !state in
    frames := frame :: !frames;
    walk_statements l.typed_loop_body;
    frames := List.tl !frames;
    (* Each iteration must end as it began, at the end of the body and at every [continue]. *)
    let check_iteration (ending : state) =
      match ending with
      | None -> ()
      | Some moved ->
          Ids.iter
            (fun id span ->
              if Id_set.mem id frame.declared_before && not (Ids.mem id entry) then
                report ~code:"S0085" ~span
                  ~notes:[ "assign the variable again before the iteration ends" ]
                  "this value is moved in a loop and would be used again by the next iteration")
            moved
    in
    check_iteration !state;
    check_iteration frame.continues;
    let infinite = l.typed_loop_kind = Typed_infinite_loop in
    state := join frame.breaks (if infinite then None else after_head)
  and walk_statements statements = List.iter walk_statement statements
  and walk_statement = function
    | Typed_block (body, _) | Typed_defer (body, _) -> walk_statements body
    | Typed_return (value, span) ->
        Option.iter (walk ~consume:true) value;
        check_linear_exit span;
        state := None
    | Typed_expression (e, _) -> walk ~consume:false e
    | Typed_define d ->
        Option.iter (walk ~consume:true) d.local_initializer;
        declared := Id_set.add d.local_id !declared;
        revive d.local_id;
        (* The hidden temporary of a destructuring hands its parts to the new names. *)
        if category d.local_type = Linear && d.local_name <> "_tuple" then
          linear := (d.local_id, d.local_name, d.local_span) :: !linear
    | Typed_assign a ->
        List.iter (function Typed_element e -> walk ~consume:false e | _ -> ()) a.target_path;
        walk ~consume:true a.target_value;
        if a.target_path = [] then revive a.target_id
        else check_live a.target_id a.target_name a.target_span
    | Typed_if_statement c -> walk_conditional ~consume:false c
    | Typed_loop_statement l -> walk_loop l
    | Typed_break b ->
        Option.iter (walk ~consume:true) b.typed_break_value;
        (match List.find_opt (fun f -> f.id = b.typed_break_target) !frames with
        | Some frame -> frame.breaks <- join frame.breaks !state
        | None -> ());
        state := None
    | Typed_continue c ->
        (match List.find_opt (fun f -> f.id = c.typed_continue_target) !frames with
        | Some frame -> frame.continues <- join frame.continues !state
        | None -> ());
        state := None
  in
  walk_statements fn.typed_body;
  check_linear_exit fn.typed_span

(* [category] is a parameter so the linear rules can be exercised before a linear type exists. *)
let check ?(target = Opal_target.Hosted) ?(category = category) (program : typed_program) =
  let diagnostics = ref [] in
  let report ~code ~span ~notes message =
    diagnostics := Opal_diagnostic.error ~code ~span ~notes message :: !diagnostics
  in
  List.iter (analyze_function ~target ~category ~report) program.typed_functions;
  List.rev !diagnostics
