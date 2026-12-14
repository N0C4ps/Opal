(* Checking of loop, while and for loops. *)
open Opal_ast
open Opal_semantic_context

let install (ctx : Opal_semantic_context.t) =
  let {
    report;
    warn;
    fresh;
    constrain;
    checking_unreachable_branch;
    constant_references;
    all_locals;
    current_flow_events;
    check_loop_body;
    loop_contexts;
    loop_metadata;
    loop_item_ids;
    fresh_loop_id;
    emit_flow;
    fresh_local_id;
    with_constant;
    expression_hook;
    _;
  } =
    ctx
  in
  let expression caller environment expr = !expression_hook caller environment expr in
  let fold_integer_constant = Opal_semantic_constants.fold_integer_constant in
  let compile_time_argument = Opal_semantic_constants.compile_time_argument ctx in
  let expand_known_constants = Opal_semantic_constants.expand_known_constants ctx in
  let expression_span = Opal_semantic_syntax.expression_span in
  let loop_type caller environment is_expression loop =
    let id = fresh_loop_id () in
    let label_name = Option.map fst loop.loop_label in
    (match label_name with
    | Some name when List.exists (fun active -> active.context_label = Some name) !loop_contexts ->
        report ~code:"L0001"
          ~span:(Option.get loop.loop_label |> snd)
          (Printf.sprintf "loop label '@%s' is already active" name)
    | _ -> ());
    if is_expression && loop.loop_kind <> Infinite_loop then
      report ~code:"L0002" ~span:loop.loop_span "only 'loop' can be used as an expression";
    let result_type =
      if is_expression then Opal_types.Variable (fresh ()) else Opal_types.Primitive Void
    in
    let static_condition = ref None
    and static_empty = ref false
    and static_range_known = ref false
    and static_iterations = ref None
    and item = ref None
    and typed_kind = ref loop.loop_kind in
    (match loop.loop_kind with
    | Infinite_loop -> ()
    | While_loop condition ->
        let actual = expression caller environment condition in
        constrain ~code:"T0010" (expression_span condition) "while condition" actual
          (Opal_types.Primitive Bool);
        (match condition with
        | Boolean (true, _) ->
            warn ~code:"W0008" ~span:(expression_span condition)
              "while true is an infinite loop; use 'loop'"
        | Boolean (false, _) ->
            warn ~code:"W0009" ~span:(expression_span condition)
              "while false never executes its body"
        | _ -> ());
        (match condition with
        | Call _ when compile_time_argument environment condition ->
            ignore (with_constant (fun () -> expression caller environment condition))
        | _ -> ());
        let rec evaluate_bool = function
          | Boolean (value, _) -> Some value
          | Grouped (value, _) -> evaluate_bool value
          | Name _ as value ->
              Option.bind (Expression_table.find_opt constant_references value) evaluate_bool
          | Unary (Logical_not, value, _) -> Option.map not (evaluate_bool value)
          | Binary node when node.operator = Logical_and -> (
              match evaluate_bool node.left with
              | Some false -> Some false
              | Some true -> evaluate_bool node.right
              | None -> None)
          | Binary node when node.operator = Logical_or -> (
              match evaluate_bool node.left with
              | Some true -> Some true
              | Some false -> evaluate_bool node.right
              | None -> None)
          | Binary node
            when List.mem node.operator
                   [ Equal; Not_equal; Less_than; Less_equal; Greater_than; Greater_equal ] -> (
              let value expr =
                match fold_integer_constant expr with
                | Integer literal -> Some (literal.negative, Opal_integer.literal_value literal)
                | _ -> None
              in
              match (value node.left, value node.right) with
              | Some (ln, lv), Some (rn, rv) ->
                  let cmp =
                    if ln <> rn then if ln then -1 else 1
                    else
                      let c = Opal_integer.compare lv rv in
                      if ln then -c else c
                  in
                  Some
                    (match node.operator with
                    | Equal -> cmp = 0
                    | Not_equal -> cmp <> 0
                    | Less_than -> cmp < 0
                    | Less_equal -> cmp <= 0
                    | Greater_than -> cmp > 0
                    | Greater_equal -> cmp >= 0
                    | _ -> false)
              | _ ->
                  Option.bind
                    (Expression_table.find_opt constant_references condition)
                    evaluate_bool)
          | _ -> Option.bind (Expression_table.find_opt constant_references condition) evaluate_bool
        in
        static_condition := evaluate_bool condition
    | For_loop range ->
        let start_type = expression caller environment range.start_value in
        let end_type = expression caller environment range.end_value in
        constrain ~code:"L0003" (expression_span range.end_value) "for-loop bounds" start_type
          end_type;
        if Opal_types.resolve start_type = None && Opal_types.resolve end_type = None then
          constrain ~code:"L0003"
            (expression_span range.start_value)
            "default for-loop bound type" start_type (Opal_types.Primitive (Signed 32));
        let bound_type =
          match Opal_types.resolve start_type with Some typ -> typ | None -> Signed 32
        in
        let integer_type =
          match bound_type with Signed _ | Unsigned _ | Isize | Usize -> true | _ -> false
        in
        if not integer_type then
          report ~code:"L0003"
            ~span:(expression_span range.start_value)
            "for-loop bounds must have an integer type";
        let step_type =
          match bound_type with Unsigned bits -> Signed bits | Usize -> Isize | typ -> typ
        in
        let step_expr =
          Option.value
            ~default:(Integer { negative = false; digits = "1"; span = loop.loop_span })
            range.step_value
        in
        let actual_step = expression caller environment step_expr in
        constrain ~code:"L0004" (expression_span step_expr) "for-loop step" actual_step
          (Opal_types.Primitive step_type);
        (match fold_integer_constant (expand_known_constants environment step_expr) with
        | Integer { negative = _; digits = "0"; _ } ->
            report ~code:"L0005" ~span:(expression_span step_expr) "for-loop step cannot be zero"
        | _ -> ());
        let item_binding =
          {
            local_id = fresh_local_id ();
            local_name = range.item_name;
            local_kind = Immutable;
            local_type = start_type;
            initialized = true;
            assigned = false;
            used = false;
            local_span = range.item_span;
            is_parameter = false;
            constant_value = None;
            constant_state = 0;
          }
        in
        item := Some item_binding;
        if range.item_name <> "_" then (
          all_locals := item_binding :: !all_locals;
          Hashtbl.replace loop_item_ids item_binding.local_id range.item_span);
        let body_environment = Hashtbl.copy environment in
        if range.item_name <> "_" then Hashtbl.replace body_environment range.item_name item_binding;
        let start_value =
          match fold_integer_constant (expand_known_constants environment range.start_value) with
          | Integer n -> Some (n.negative, Opal_integer.literal_value n)
          | _ -> None
        in
        let end_value =
          match fold_integer_constant (expand_known_constants environment range.end_value) with
          | Integer n -> Some (n.negative, Opal_integer.literal_value n)
          | _ -> None
        in
        let step_value =
          match fold_integer_constant (expand_known_constants environment step_expr) with
          | Integer n -> Some (n.negative, Opal_integer.literal_value n)
          | _ -> None
        in
        (match (start_value, end_value, step_value) with
        | Some (sn, sv), Some (en, ev), Some (pn, _pv) ->
            static_range_known := true;
            let compare_signed (an, av) (bn, bv) =
              if an <> bn then if an then -1 else 1
              else
                let c = Opal_integer.compare av bv in
                if an then -c else c
            in
            let direction = if pn then -1 else 1 in
            let comparison = compare_signed (sn, sv) (en, ev) in
            static_empty :=
              if direction > 0 then comparison > 0 || (comparison = 0 && not range.inclusive)
              else
                comparison < 0
                || (comparison = 0 && not range.inclusive)
                || (direction > 0 && comparison = 0 && not range.inclusive);
            if !static_empty then static_iterations := Some 0
            else if _pv <> "0" then begin
              let distance =
                if direction > 0 then Opal_integer.signed_sub (en, ev) (sn, sv)
                else Opal_integer.signed_sub (sn, sv) (en, ev)
              in
              let quotient, remainder = Opal_integer.divide_magnitude (snd distance) _pv in
              let cardinality =
                if range.inclusive then if quotient = "0" then 1 else 2
                else if quotient = "0" then if remainder = "0" then 0 else 1
                else if quotient = "1" && remainder = "0" then 1
                else 2
              in
              static_iterations := Some cardinality
            end;
            if !static_empty then
              warn ~code:"W0010" ~span:loop.loop_span
                "for-loop interval is empty; its body never executes"
        | _ -> ());
        typed_kind := For_loop { range with step_value = Some step_expr };
        ignore body_environment);
    let context =
      {
        context_id = id;
        context_label = label_name;
        context_expression = is_expression;
        context_kind = loop.loop_kind;
        context_result_type = result_type;
        context_has_break = false;
        context_break_types = [];
      }
    in
    let outer_events = !current_flow_events in
    current_flow_events := [];
    let body_environment = Hashtbl.copy environment in
    (match !item with
    | Some binding when binding.local_name <> "_" ->
        Hashtbl.replace body_environment binding.local_name binding
    | _ -> ());
    (match !item with
    | Some binding when binding.local_name <> "_" ->
        emit_flow
          (Opal_flow.Declare
             {
               id = binding.local_id;
               kind = Opal_flow.Val;
               initialized = true;
               span = binding.local_span;
             })
    | _ -> ());
    loop_contexts := context :: !loop_contexts;
    let prior_unreachable = !checking_unreachable_branch in
    if !static_empty || !static_condition = Some false then checking_unreachable_branch := true;
    let body_terminates =
      Fun.protect
        ~finally:(fun () ->
          loop_contexts := List.tl !loop_contexts;
          checking_unreachable_branch := prior_unreachable)
        (fun () -> !check_loop_body caller body_environment loop.loop_body)
    in
    let body_events = List.rev !current_flow_events in
    let can_skip =
      match loop.loop_kind with
      | Infinite_loop -> false
      | While_loop _ -> !static_condition <> Some true
      | For_loop _ -> ( match !static_iterations with Some count -> count = 0 | None -> true)
    in
    let can_repeat =
      match loop.loop_kind with
      | Infinite_loop -> true
      | While_loop _ -> !static_condition <> Some false
      | For_loop _ -> ( match !static_iterations with Some count -> count > 1 | None -> true)
    in
    let body_reachable = (not !static_empty) && !static_condition <> Some false in
    current_flow_events :=
      Flow_loop (id, can_skip, can_repeat, body_reachable, body_events) :: outer_events;
    let loop_cannot_fallthrough =
      match loop.loop_kind with
      | Infinite_loop -> not context.context_has_break
      | While_loop _ -> !static_condition = Some true && not context.context_has_break
      | For_loop _ -> false
    in
    Loop_table.replace loop_metadata loop
      {
        semantic_loop_id = id;
        semantic_item = !item;
        semantic_kind = !typed_kind;
        semantic_type = result_type;
        semantic_step = (match !typed_kind with For_loop r -> r.step_value | _ -> None);
        semantic_cannot_fallthrough = loop_cannot_fallthrough;
        semantic_is_expression = is_expression;
      };
    if loop.loop_kind = Infinite_loop && not context.context_has_break then
      warn ~code:"W0003" ~span:loop.loop_span
        "loop does not reach a normal exit; following code is unreachable";
    if loop.loop_kind = Infinite_loop && body_terminates && context.context_has_break then
      warn ~code:"W0012" ~span:loop.loop_span
        "loop exits during its first iteration and never repeats";
    if
      loop_cannot_fallthrough
      && match loop.loop_kind with Infinite_loop | While_loop _ -> true | _ -> false
    then current_flow_events := Flow_terminate :: !current_flow_events;
    if is_expression then result_type else Opal_types.Primitive Void
  in
  ctx.loop_type_hook := loop_type
