(* Checking of statements: returns, bindings, assignments, branches and jumps. *)
open Opal_ast
open Opal_semantic_context

let install (ctx : Opal_semantic_context.t) =
  let {
    report;
    warn;
    constrain;
    void_returns;
    discarded_results;
    operator_constraints;
    compound_zero_checks;
    reachable_conditional_branches;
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
  let rec statements info environment unreachable list =
    let terminated = ref false in
    List.iter
      (fun statement ->
        if unreachable || !terminated then
          warn ~code:"W0003" ~span:(statement_span statement)
            "unreachable statement after an unconditional return";
        match statement with
        | Nested_function _ -> ()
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
                  let exits =
                    statements info (Hashtbl.copy environment) (unreachable || !terminated)
                      branch.branch_body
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
              match List.rev live with { branch_condition = None; _ } :: _ -> true | _ -> false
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
            let name = declaration.binding_name in
            let rec doubled i =
              i + 1 < String.length name
              && ((name.[i] = '_' && name.[i + 1] = '_') || doubled (i + 1))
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
              if declaration.binding_kind = Constant then valid_name (fun c -> c >= 'A' && c <= 'Z')
              else valid_name (fun c -> c >= 'a' && c <= 'z')
            in
            if (not style_ok) && not (String.length name > 0 && name.[0] = '_') then
              warn ~span:declaration.binding_name_span
                (if declaration.binding_kind = Constant then
                   Printf.sprintf
                     "constant name '%s' does not follow the GEMlang SCREAMING_SNAKE_CASE standard"
                     name
                 else
                   Printf.sprintf "value name '%s' does not follow the GEMlang snake_case standard"
                     name)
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
            match Hashtbl.find_opt environment assignment.assignment_name with
            | None ->
                report ~code:"V0005" ~span:assignment.assignment_name_span
                  (Printf.sprintf "cannot assign to unknown name '%s'" assignment.assignment_name)
            | Some binding ->
                Hashtbl.replace assignment_targets assignment.assignment_span.start_pos.offset
                  binding;
                (match assignment.assignment_operator with
                | Divide_assign | Remainder_assign ->
                    compound_zero_checks :=
                      ( assignment.assignment_operator,
                        assignment.assignment_value,
                        assignment.assignment_span,
                        binding.local_type )
                      :: !compound_zero_checks
                | _ -> ());
                if assignment.assignment_operator = Set then begin
                  if binding.local_kind = Constant then
                    report ~code:"V0006" ~span:assignment.assignment_span
                      "const cannot be assigned after its definition"
                  else begin
                    constrain ~code:"V0008" assignment.assignment_span
                      ("assignment to '" ^ binding.local_name ^ "'")
                      rhs binding.local_type;
                    if binding.local_kind = Mutable && binding.initialized then
                      binding.assigned <- true;
                    binding.initialized <- true;
                    emit_flow
                      (Opal_flow.Write
                         {
                           id = binding.local_id;
                           name = binding.local_name;
                           span = assignment.assignment_span;
                         })
                  end
                end
                else begin
                  if binding.local_kind <> Mutable then
                    report ~code:"V0009" ~span:assignment.assignment_span
                      "compound assignment requires a var"
                  else begin
                    let operator =
                      match assignment.assignment_operator with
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
                    let left = binding.local_type in
                    operator_constraints :=
                      ( operator,
                        left,
                        rhs,
                        Name (binding.local_name, assignment.assignment_name_span),
                        assignment.assignment_value,
                        assignment.assignment_span )
                      :: !operator_constraints;
                    (match assignment.assignment_operator with
                    | Shift_left_assign | Shift_right_assign -> ()
                    | _ ->
                        constrain ~code:"V0008" assignment.assignment_span
                          ("compound assignment to '" ^ binding.local_name ^ "'")
                          rhs binding.local_type);
                    binding.assigned <- true;
                    emit_flow
                      (Opal_flow.Write
                         {
                           id = binding.local_id;
                           name = binding.local_name;
                           span = assignment.assignment_span;
                         })
                  end
                end))
      list;
    !terminated
  in
  (check_conditional_body := fun info environment body -> statements info environment false body);
  (check_loop_body := fun info environment body -> statements info environment false body);
  statements_hook := statements
