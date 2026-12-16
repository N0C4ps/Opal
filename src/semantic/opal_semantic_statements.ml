(* Checking of statements: returns, bindings, assignments, branches and jumps. *)
open Opal_ast
open Opal_semantic_context

let install (ctx : Opal_semantic_context.t) =
  let {
    report;
    warn;
    fresh;
    constrain;
    void_returns;
    discarded_results;
    operator_constraints;
    compound_zero_checks;
    reachable_conditional_branches;
    branch_bindings;
    checking_unreachable_branch;
    all_locals;
    assignment_targets;
    current_flow_events;
    check_conditional_body;
    check_loop_body;
    loop_contexts;
    loop_metadata;
    jump_target_ids;
    emit_flow;
    fresh_local_id;
    global_constants;
    with_constant;
    expression_hook;
    conditional_type_hook;
    loop_type_hook;
    statements_hook;
    match_hook;
    _;
  } =
    ctx
  in
  let expression caller environment expr = !expression_hook caller environment expr in
  let conditional_type caller environment is_expression conditional =
    !conditional_type_hook caller environment is_expression conditional
  in
  let loop_type caller environment is_expression loop =
    !loop_type_hook caller environment is_expression loop
  in
  let fold_integer_constant = Opal_semantic_constants.fold_integer_constant in
  let compile_time_argument = Opal_semantic_constants.compile_time_argument ctx in
  let expression_span = Opal_semantic_syntax.expression_span in
  let statement_span = Opal_semantic_syntax.statement_span in
  let read_only_write access binding span =
    match access.Opal_types.via with
    | `View ->
        report ~code:"S0078" ~span
          (Printf.sprintf "'%s' is a read-only view; the value behind it cannot be assigned"
             binding.local_name)
          ~notes:[ "take a 'mut view' to write through it" ]
    | _ ->
        report ~code:"S0074" ~span
          (Printf.sprintf "'%s' is a read-only slice; its elements cannot be assigned"
             binding.local_name)
          ~notes:[ "take a 'mut []T' slice to write through it" ]
  in
  (* [val { x, y: py, _ } = s]: once the type of each struct pattern is known, give every named
     field the type of the field. A pattern must name every field or end with a bare [_], and a
     linear field cannot be dropped. *)
  let struct_patterns info shape pending =
    let progress = ref true in
    while !progress && !pending <> [] do
      progress := false;
      let work = List.rev !pending in
      pending := [];
      List.iter
        (fun ((term, fields, rest, span) as entry) ->
          let found =
            match Option.map Opal_nominal.unalias (Opal_types.resolve term) with
            | Some (Named name) ->
                Option.map (fun decls -> (name, decls)) (Opal_nominal.find_struct name)
            | _ -> None
          in
          match found with
          | None -> pending := entry :: !pending
          | Some (name, decls) ->
              progress := true;
              let given = Hashtbl.create 8 in
              List.iter
                (fun (field, sub, field_span) ->
                  if Hashtbl.mem given field then
                    report ~code:"S0109" ~span:field_span
                      (Printf.sprintf "field '%s' is given twice" field)
                  else Hashtbl.add given field ();
                  match Opal_nominal.field_index decls field with
                  | None ->
                      report ~code:"S0108" ~span:field_span
                        (Printf.sprintf "struct '%s' has no field '%s'" name field)
                  | Some (_, typ) ->
                      let private_field =
                        List.exists
                          (fun (f : Opal_nominal.field) -> f.field_name = field && f.field_private)
                          decls
                      in
                      if
                        private_field
                        && (not (Opal_semantic_types.inside info name))
                        && match sub with Pattern_discard _ -> false | _ -> true
                      then
                        report ~code:"S0128" ~span:field_span
                          ~notes:
                            [ "outside its methods a private field can only be ignored with '_'" ]
                          (Printf.sprintf "field '%s' of '%s' is private" field name);
                      let sub_term = shape sub in
                      constrain ~code:"S0112" field_span
                        (Printf.sprintf "field '%s'" field)
                        sub_term
                        (Opal_types.normalize (Opal_types.Primitive typ)))
                fields;
              let dropped =
                List.filter
                  (fun (f : Opal_nominal.field) ->
                    match List.find_opt (fun (n, _, _) -> n = f.field_name) fields with
                    | None -> true
                    | Some (_, Pattern_discard _, _) -> true
                    | Some _ -> false)
                  decls
              in
              let unnamed =
                List.filter
                  (fun (f : Opal_nominal.field) ->
                    not (List.exists (fun (n, _, _) -> n = f.field_name) fields))
                  decls
              in
              if unnamed <> [] && not rest then
                report ~code:"S0125" ~span
                  ~notes:[ "name every field, or end the pattern with '_' to ignore the rest" ]
                  (Printf.sprintf "the pattern leaves out %s of '%s'"
                     (String.concat ", "
                        (List.map
                           (fun (f : Opal_nominal.field) -> "'" ^ f.field_name ^ "'")
                           unnamed))
                     name);
              List.iter
                (fun (f : Opal_nominal.field) ->
                  if Opal_nominal.is_linear f.field_type then
                    report ~code:"S0126" ~span
                      ~notes:[ "bind it to a name so it can be moved or consumed" ]
                      (Printf.sprintf "field '%s' of '%s' is linear and cannot be dropped"
                         f.field_name name))
                dropped)
        work
    done;
    List.iter
      (fun (_, _, _, span) ->
        report ~code:"S0127" ~span
          ~notes:[ "add a type annotation to the value" ]
          "cannot destructure a value whose struct type is not known here")
      !pending
  in
  (* Shared by [x = v], [t.0 = v], [t.0 += v] and the writes of a tuple assignment. *)
  let assign_to ~caller ~check_type ~binding ~path ~place_type ~place ~operator ~rhs ~value
      ~root_span ~span =
    Hashtbl.replace assignment_targets root_span.Opal_span.start_pos.offset binding;
    (match Opal_types.private_step binding.local_type path with
    | Some (name, field) when not (Opal_semantic_types.inside caller name) ->
        report ~code:"S0119" ~span (Printf.sprintf "field '%s' of '%s' is private" field name)
    | _ -> ());
    let access =
      Opal_types.place_access ~root_mutable:(binding.local_kind = Mutable) binding.local_type path
    in
    (match operator with
    | Divide_assign | Remainder_assign ->
        compound_zero_checks := (operator, value, span, place_type) :: !compound_zero_checks
    | _ -> ());
    if operator = Set then begin
      if binding.local_kind = Constant then
        report ~code:"V0006" ~span "const cannot be assigned after its definition"
      else if access.indirect && not access.writable then read_only_write access binding span
      else if path <> [] && (not access.indirect) && binding.local_kind <> Mutable then
        report ~code:"V0009" ~span
          (Printf.sprintf "an element of '%s' can only be assigned when it is a var"
             binding.local_name)
      else begin
        if check_type then
          constrain ~code:"V0008" span ("assignment to '" ^ binding.local_name ^ "'") rhs place_type;
        if not access.indirect then begin
          if binding.local_kind = Mutable && binding.initialized then binding.assigned <- true;
          binding.initialized <- true;
          emit_flow (Opal_flow.Write { id = binding.local_id; name = binding.local_name; span })
        end
      end
    end
    else if access.indirect && not access.writable then read_only_write access binding span
    else if binding.local_kind <> Mutable && not access.indirect then
      report ~code:"V0009" ~span "compound assignment requires a var"
    else begin
      let binary =
        match operator with
        | Add_assign -> Add
        | Subtract_assign -> Subtract
        | Multiply_assign -> Multiply
        | Divide_assign -> Divide
        | Remainder_assign -> Remainder
        | Bitwise_and_assign -> Bitwise_and
        | Bitwise_or_assign -> Bitwise_or
        | Bitwise_xor_assign -> Bitwise_xor
        | Shift_left_assign -> Shift_left
        | Shift_right_assign -> Shift_right
        | Set -> assert false
      in
      operator_constraints := (binary, place_type, rhs, place, value, span) :: !operator_constraints;
      (match operator with
      | Shift_left_assign | Shift_right_assign -> ()
      | _ ->
          constrain ~code:"V0008" span
            ("compound assignment to '" ^ binding.local_name ^ "'")
            rhs place_type);
      if not access.indirect then begin
        binding.assigned <- true;
        emit_flow (Opal_flow.Write { id = binding.local_id; name = binding.local_name; span })
      end
    end
  in
  let check_style kind name span =
    let rec doubled i =
      i + 1 < String.length name && ((name.[i] = '_' && name.[i + 1] = '_') || doubled (i + 1))
    in
    let valid_name style =
      String.length name > 0
      && name.[String.length name - 1] <> '_'
      && (not (doubled 0))
      && ((name.[0] >= 'A' && name.[0] <= 'Z')
         || (name.[0] >= 'a' && name.[0] <= 'z')
         || name.[0] = '_')
      && String.for_all (fun c -> style c || (c >= '0' && c <= '9') || c = '_') name
    in
    let style_ok =
      if kind = Constant then valid_name (fun c -> c >= 'A' && c <= 'Z')
      else valid_name (fun c -> c >= 'a' && c <= 'z')
    in
    if (not style_ok) && not (String.length name > 0 && name.[0] = '_') then
      warn ~span
        (if kind = Constant then
           Printf.sprintf
             "constant name '%s' does not follow the GEMlang SCREAMING_SNAKE_CASE standard" name
         else Printf.sprintf "value name '%s' does not follow the GEMlang snake_case standard" name)
  in
  let rec statements info environment unreachable list =
    let terminated = ref false in
    List.iter
      (fun statement ->
        if unreachable || !terminated then
          warn ~code:"W0003" ~span:(statement_span statement)
            "unreachable statement after an unconditional return";
        match statement with
        | Nested_function _ -> ()
        | Defer (body, span) ->
            (match Opal_semantic_syntax.defer_escape body with
            | Some (escape_span, keyword) ->
                report ~code:"S0090" ~span:escape_span
                  ~notes:
                    [ "a deferred block runs when its scope ends and cannot change how it ends" ]
                  (Printf.sprintf "'%s' cannot leave a 'defer' block" keyword)
            | None -> ());
            ignore span;
            ignore (statements info (Hashtbl.copy environment) false body)
        | Return (value, span) ->
            (match value with
            | None ->
                constrain ~code:"S0024" span "empty return" (Opal_types.Primitive Void)
                  (Opal_types.Variable info.return_type)
            | Some value ->
                let actual = expression info environment value in
                constrain ~code:"S0020" span
                  ("return from '" ^ info.declaration.name ^ "'")
                  actual (Opal_types.Variable info.return_type);
                void_returns := (actual, span) :: !void_returns);
            current_flow_events := Flow_terminate :: !current_flow_events;
            terminated := true
        | Expression (Match_expression ({ match_is_statement = true; _ } as m), _) ->
            let stmts = !match_hook info environment m in
            m.match_statements <- stmts;
            if statements info environment (unreachable || !terminated) stmts then terminated := true
        | Expression (value, span) ->
            let actual = expression info environment value in
            discarded_results := (actual, span) :: !discarded_results
        | Block (body, _) ->
            if statements info (Hashtbl.copy environment) (unreachable || !terminated) body then
              terminated := true
        | If_statement conditional ->
            ignore (conditional_type info environment false conditional);
            let outer_events = !current_flow_events in
            let live =
              Option.value ~default:conditional.conditional_branches
                (Conditional_table.find_opt reachable_conditional_branches conditional)
            in
            let branch_live branch =
              List.exists (fun candidate -> candidate.branch_span = branch.branch_span) live
            in
            let branch_results =
              List.map
                (fun branch ->
                  current_flow_events := [];
                  let prior_unreachable = !checking_unreachable_branch in
                  checking_unreachable_branch := not (branch_live branch);
                  let scoped = Hashtbl.copy environment in
                  List.iter
                    (fun (name, binding) -> Hashtbl.replace scoped name binding)
                    (Option.value ~default:[]
                       (Hashtbl.find_opt branch_bindings branch.branch_span));
                  let exits =
                    statements info scoped (unreachable || !terminated) branch.branch_body
                  in
                  let branch_events = List.rev !current_flow_events in
                  checking_unreachable_branch := prior_unreachable;
                  if branch_live branch then (branch_events, exits) else ([], false))
                conditional.conditional_branches
            in
            let branch_events =
              List.filter_map
                (fun (branch, result) -> if branch_live branch then Some (fst result) else None)
                (List.combine conditional.conditional_branches branch_results)
            in
            let branch_returns =
              List.filter_map
                (fun (branch, result) -> if branch_live branch then Some (snd result) else None)
                (List.combine conditional.conditional_branches branch_results)
            in
            let has_else =
              conditional.conditional_total
              || match List.rev live with { branch_condition = None; _ } :: _ -> true | _ -> false
            in
            current_flow_events :=
              Flow_branches (if has_else then branch_events else branch_events @ [ [] ])
              :: outer_events;
            if has_else && branch_returns <> [] && List.for_all Fun.id branch_returns then
              terminated := true
        | Loop_statement loop -> (
            ignore (loop_type info environment false loop);
            match Loop_table.find_opt loop_metadata loop with
            | Some metadata when metadata.semantic_cannot_fallthrough -> terminated := true
            | _ -> ())
        | Break transfer ->
            let target =
              match transfer.break_label with
              | None -> ( match !loop_contexts with context :: _ -> Some context | [] -> None)
              | Some (name, span) -> (
                  match
                    List.find_opt (fun context -> context.context_label = Some name) !loop_contexts
                  with
                  | Some context -> Some context
                  | None ->
                      report ~code:"L0007" ~span
                        (Printf.sprintf "loop label '@%s' is not active here" name);
                      None)
            in
            (match target with
            | None ->
                if transfer.break_label = None then
                  report ~code:"L0008" ~span:transfer.break_span "break is only valid inside a loop"
            | Some context ->
                Hashtbl.replace jump_target_ids transfer.break_span.start_pos.offset
                  context.context_id;
                if (not unreachable) && (not !terminated) && not !checking_unreachable_branch then
                  context.context_has_break <- true;
                (match transfer.break_value with
                | Some value ->
                    if (not context.context_expression) || context.context_kind <> Infinite_loop
                    then
                      report ~code:"L0009" ~span:transfer.break_span
                        "'break give' must target a loop expression";
                    let actual = expression info environment value in
                    if context.context_expression then
                      constrain ~code:"L0010" (expression_span value) "loop expression result"
                        actual context.context_result_type;
                    (match context.context_break_types with
                    | first :: _ ->
                        constrain ~code:"L0010" (expression_span value) "loop break result" actual
                          first
                    | [] -> ());
                    context.context_break_types <- actual :: context.context_break_types
                | None when context.context_expression ->
                    report ~code:"L0011" ~span:transfer.break_span
                      "every break from a loop expression must use 'give'"
                | None -> ());
                current_flow_events := Flow_break context.context_id :: !current_flow_events);
            terminated := true
        | Continue transfer ->
            let target =
              match transfer.continue_label with
              | None -> ( match !loop_contexts with context :: _ -> Some context | [] -> None)
              | Some (name, span) -> (
                  match
                    List.find_opt (fun context -> context.context_label = Some name) !loop_contexts
                  with
                  | Some context -> Some context
                  | None ->
                      report ~code:"L0007" ~span
                        (Printf.sprintf "loop label '@%s' is not active here" name);
                      None)
            in
            (match target with
            | None ->
                if transfer.continue_label = None then
                  report ~code:"L0012" ~span:transfer.continue_span
                    "continue is only valid inside a loop"
            | Some context ->
                Hashtbl.replace jump_target_ids transfer.continue_span.start_pos.offset
                  context.context_id;
                current_flow_events := Flow_continue context.context_id :: !current_flow_events);
            terminated := true
        | Define declaration ->
            let old = Hashtbl.find_opt environment declaration.binding_name in
            if
              declaration.binding_kind = Constant
              && (old <> None || Hashtbl.mem global_constants declaration.binding_name)
            then
              report ~code:"V0003" ~span:declaration.binding_name_span
                "const declarations cannot shadow an existing constant name";
            let initial_value =
              Option.map
                (if declaration.binding_kind = Constant then fold_integer_constant else Fun.id)
                declaration.binding_initializer
            in
            (match (declaration.binding_type, initial_value) with
            | None, Some (Array_expression ([], span)) ->
                report ~code:"S0067" ~span
                  ~notes:[ "write the type, for example: val empty: [0]i32 = []" ]
                  "an empty array needs a type annotation"
            | _ -> ());
            let init_term =
              Option.map
                (fun init ->
                  if declaration.binding_kind = Constant then
                    with_constant (fun () -> expression info environment init)
                  else expression info environment init)
                initial_value
            in
            let typ =
              match (declaration.binding_type, init_term) with
              | Some typ, _ -> Opal_types.Primitive typ
              | None, Some term -> term
              | None, None -> Opal_types.Primitive (Signed 32)
            in
            (match (declaration.binding_type, init_term) with
            | Some expected, Some actual ->
                constrain ~code:"V0004" declaration.binding_span
                  ("initializer for '" ^ declaration.binding_name ^ "'")
                  actual (Opal_types.Primitive expected)
            | _ -> ());
            let initialized = init_term <> None in
            let binding =
              {
                local_id = fresh_local_id ();
                local_name = declaration.binding_name;
                local_kind = declaration.binding_kind;
                local_type = typ;
                initialized;
                assigned = false;
                used = false;
                local_span = declaration.binding_name_span;
                is_parameter = false;
                constant_value =
                  (if
                     declaration.binding_kind = Constant
                     || declaration.binding_kind = Immutable
                        && Option.fold ~none:false
                             ~some:(compile_time_argument environment)
                             initial_value
                   then initial_value
                   else None);
                constant_state =
                  (if
                     declaration.binding_kind = Constant
                     || declaration.binding_kind = Immutable
                        && Option.fold ~none:false
                             ~some:(compile_time_argument environment)
                             initial_value
                   then 2
                   else 0);
              }
            in
            all_locals := binding :: !all_locals;
            if binding.local_kind <> Constant then
              emit_flow
                (Opal_flow.Declare
                   {
                     id = binding.local_id;
                     kind = (if binding.local_kind = Mutable then Opal_flow.Var else Opal_flow.Val);
                     initialized;
                     span = declaration.binding_span;
                   });
            Hashtbl.replace environment declaration.binding_name binding;
            check_style declaration.binding_kind declaration.binding_name
              declaration.binding_name_span
        | Assign assignment -> (
            let target_before = Hashtbl.find_opt environment assignment.assignment_name in
            Option.iter (fun binding -> binding.used <- true) target_before;
            (match (assignment.assignment_operator, target_before) with
            | ( ( Add_assign | Subtract_assign | Multiply_assign | Divide_assign | Remainder_assign
                | Bitwise_and_assign | Bitwise_or_assign | Bitwise_xor_assign | Shift_left_assign
                | Shift_right_assign ),
                Some binding )
              when binding.local_kind = Mutable ->
                emit_flow
                  (Opal_flow.Read
                     {
                       id = binding.local_id;
                       name = binding.local_name;
                       span = assignment.assignment_name_span;
                     })
            | _ -> ());
            let rhs = expression info environment assignment.assignment_value in
            match target_before with
            | None ->
                report ~code:"V0005" ~span:assignment.assignment_name_span
                  (Printf.sprintf "cannot assign to unknown name '%s'" assignment.assignment_name)
            | Some binding ->
                assign_to ~caller:info ~check_type:true ~binding ~path:[]
                  ~place_type:binding.local_type
                  ~place:(Name (binding.local_name, assignment.assignment_name_span))
                  ~operator:assignment.assignment_operator ~rhs ~value:assignment.assignment_value
                  ~root_span:assignment.assignment_name_span ~span:assignment.assignment_span)
        | Assign_place assignment -> (
            match Opal_semantic_syntax.place_path assignment.place with
            | None -> ()
            | Some (name, name_span, path) -> (
                let target_before = Hashtbl.find_opt environment name in
                Option.iter (fun binding -> binding.used <- true) target_before;
                match target_before with
                | None ->
                    ignore (expression info environment assignment.place_value);
                    report ~code:"V0005" ~span:name_span
                      (Printf.sprintf "cannot assign to unknown name '%s'" name)
                | Some binding ->
                    (* Evaluating the place types it, checks its indices and reads the root, which
                       must already hold a value. *)
                    let place_type = expression info environment assignment.place in
                    let rhs = expression info environment assignment.place_value in
                    assign_to ~caller:info ~check_type:true ~binding ~path ~place_type
                      ~place:assignment.place ~operator:assignment.place_operator ~rhs
                      ~value:assignment.place_value ~root_span:name_span ~span:assignment.place_span
                ))
        | Assign_tuple assignment ->
            let rhs = expression info environment assignment.tuple_value in
            let claimed = ref [] in
            let overlaps = Opal_semantic_syntax.steps_overlap in
            (* Resolves every target first; the writes happen after the right side is evaluated. *)
            let rec resolve = function
              | Target_discard _ -> (Opal_types.Variable (fresh ()), fun () -> ())
              | Target_tuple (parts, _) ->
                  let resolved = List.map resolve parts in
                  ( Opal_types.Tuple_term (List.map fst resolved),
                    fun () -> List.iter (fun (_, write) -> write ()) resolved )
              | Target_place place -> (
                  match Opal_semantic_syntax.place_path place with
                  | None -> (Opal_types.Variable (fresh ()), fun () -> ())
                  | Some (name, name_span, path) -> (
                      match Hashtbl.find_opt environment name with
                      | None ->
                          report ~code:"V0005" ~span:name_span
                            (Printf.sprintf "cannot assign to unknown name '%s'" name);
                          (Opal_types.Variable (fresh ()), fun () -> ())
                      | Some binding ->
                          binding.used <- true;
                          if
                            List.exists
                              (fun (id, other) -> id = binding.local_id && overlaps path other)
                              !claimed
                          then
                            report ~code:"S0058"
                              ~span:(Opal_semantic_syntax.expression_span place)
                              "this target is assigned more than once in the same assignment";
                          claimed := (binding.local_id, path) :: !claimed;
                          let place_type = expression info environment place in
                          ( place_type,
                            fun () ->
                              assign_to ~caller:info ~check_type:false ~binding ~path ~place_type
                                ~place ~operator:Set ~rhs:place_type ~value:assignment.tuple_value
                                ~root_span:name_span ~span:assignment.tuple_span )))
            in
            let shape, write = resolve assignment.tuple_targets in
            constrain ~code:"V0008" assignment.tuple_span "tuple assignment" rhs shape;
            let temporary =
              {
                local_id = fresh_local_id ();
                local_name = "_tuple";
                local_kind = Immutable;
                local_type = rhs;
                initialized = true;
                assigned = false;
                used = true;
                local_span = assignment.tuple_span;
                is_parameter = false;
                constant_value = None;
                constant_state = 0;
              }
            in
            all_locals := temporary :: !all_locals;
            emit_flow
              (Opal_flow.Declare
                 {
                   id = temporary.local_id;
                   kind = Opal_flow.Val;
                   initialized = true;
                   span = assignment.tuple_span;
                 });
            write ()
        | Define_pattern declaration ->
            let initial = expression info environment declaration.pattern_initializer in
            Option.iter
              (fun expected ->
                constrain ~code:"V0004" declaration.pattern_span "initializer for the tuple pattern"
                  initial (Opal_types.Primitive expected))
              declaration.pattern_type;
            let seen = Hashtbl.create 4 and names = ref [] in
            let pending_structs = ref [] in
            let rec shape = function
              | Pattern_discard _ -> Opal_types.Variable (fresh ())
              | Pattern_name (name, span) ->
                  let term = Opal_types.Variable (fresh ()) in
                  if Hashtbl.mem seen name then
                    report ~code:"S0056" ~span
                      (Printf.sprintf "the name '%s' is bound more than once in this pattern" name)
                  else begin
                    Hashtbl.add seen name ();
                    names := (name, span, term) :: !names
                  end;
                  term
              | Pattern_tuple (parts, _) -> Opal_types.Tuple_term (List.map shape parts)
              | Pattern_struct (fields, rest, span) ->
                  (* The fields are known only once the struct type is: see [struct_patterns]. *)
                  let term = Opal_types.Variable (fresh ()) in
                  pending_structs := (term, fields, rest, span) :: !pending_structs;
                  term
            in
            let pattern_term = shape declaration.pattern in
            constrain ~code:"S0057" declaration.pattern_span "tuple pattern" initial pattern_term;
            struct_patterns info shape pending_structs;
            let make name span local_type kind =
              let binding =
                {
                  local_id = fresh_local_id ();
                  local_name = name;
                  local_kind = kind;
                  local_type;
                  initialized = true;
                  assigned = false;
                  used = false;
                  local_span = span;
                  is_parameter = false;
                  constant_value = None;
                  constant_state = 0;
                }
              in
              all_locals := binding :: !all_locals;
              emit_flow
                (Opal_flow.Declare
                   {
                     id = binding.local_id;
                     kind = (if kind = Mutable then Opal_flow.Var else Opal_flow.Val);
                     initialized = true;
                     span;
                   });
              binding
            in
            let temporary = make "_tuple" declaration.pattern_span initial Immutable in
            temporary.used <- true;
            List.iter
              (fun (name, span, term) ->
                let binding = make name span term declaration.pattern_kind in
                Hashtbl.replace environment name binding;
                check_style declaration.pattern_kind name span)
              (List.rev !names))
      list;
    !terminated
  in
  (check_conditional_body := fun info environment body -> statements info environment false body);
  (check_loop_body := fun info environment body -> statements info environment false body);
  statements_hook := statements
