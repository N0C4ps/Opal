(* Compile-time evaluation of calls to pure functions. *)
open Opal_ast
open Opal_semantic_context

let call (ctx : Opal_semantic_context.t) ~expression ~compile_time_argument ~expand_known_constants
    caller environment ~expr ~name ~span ~args ~arguments (callee : function_info) =
  let {
    report;
    constrain;
    expression_types;
    constant_references;
    constant_depth;
    constant_fuel;
    with_constant;
    _;
  } =
    ctx
  in
  let fold_integer_constant = Opal_semantic_constants.fold_integer_constant in
  if !constant_depth > 0 && callee.declaration.permission = Pure then begin
    if not (List.for_all (compile_time_argument environment) args) then
      report ~code:"V0014" ~span
        (Printf.sprintf "arguments to pure function '%s' are not compile-time constants" name);
    if List.length args <> List.length callee.declaration.parameters then
      Opal_types.Variable callee.return_type
    else
      let values = Hashtbl.create (List.length args) in
      List.iter2
        (fun (parameter : Opal_ast.parameter) (_, argument) ->
          let value = expand_known_constants environment argument |> fold_integer_constant in
          Hashtbl.replace values parameter.name (ref (Some value)))
        callee.declaration.parameters arguments;
      let active_values = ref values and fuel_exhausted = ref false in
      let tick () =
        if !constant_fuel = 0 then raise Compile_time_fuel_exhausted else decr constant_fuel
      in
      let rec substitute = function
        | Name (name, _) as original -> (
            match Hashtbl.find_opt !active_values name with
            | Some value -> Option.value ~default:original !value
            | None -> original)
        | Grouped (value, sp) -> Grouped (substitute value, sp)
        | Unary_negate (value, sp) -> Unary_negate (substitute value, sp)
        | Unary (op, value, sp) -> Unary (op, substitute value, sp)
        | Binary node ->
            Binary { node with left = substitute node.left; right = substitute node.right }
        | If_expression conditional ->
            If_expression
              {
                conditional with
                conditional_branches =
                  List.map
                    (fun branch ->
                      {
                        branch with
                        branch_condition = Option.map substitute branch.branch_condition;
                        branch_result = Option.map substitute branch.branch_result;
                      })
                    conditional.conditional_branches;
              }
        | Call (fn, args, sp) -> Call (fn, List.map substitute args, sp)
        | Enum_literal e ->
            Enum_literal
              {
                e with
                enum_payload =
                  (match e.enum_payload with
                  | Payload_none -> Payload_none
                  | Payload_positional l -> Payload_positional (List.map substitute l)
                  | Payload_named l ->
                      Payload_named (List.map (fun (n, v, s) -> (n, substitute v, s)) l));
              }
        | Method_call m ->
            Method_call
              {
                m with
                method_receiver = substitute m.method_receiver;
                method_args = List.map substitute m.method_args;
                method_resolved = Option.map substitute m.method_resolved;
              }
        | Tuple_expression (elements, sp) -> Tuple_expression (List.map substitute elements, sp)
        | Convert (policy, value, typ, sp) -> Convert (policy, substitute value, typ, sp)
        | Array_expression (elements, sp) -> Array_expression (List.map substitute elements, sp)
        | Array_repeat (value, count, sp) -> Array_repeat (substitute value, substitute count, sp)
        | Index (array, position, sp) -> Index (substitute array, substitute position, sp)
        | Array_length (array, sp) -> Array_length (substitute array, sp)
        | Slice_expression s ->
            Slice_expression
              {
                s with
                base = substitute s.base;
                lower = Option.map substitute s.lower;
                upper = Option.map substitute s.upper;
              }
        | View_expression v -> View_expression { v with operand = substitute v.operand }
        | Deref (inner, sp) -> Deref (substitute inner, sp)
        | Move_expression (inner, sp) -> Move_expression (substitute inner, sp)
        | Tuple_access (value, index, sp) -> (
            match substitute value with
            | Tuple_expression (elements, _) when index < List.length elements ->
                List.nth elements index
            | value -> Tuple_access (value, index, sp))
        | other -> other
      in
      (* The elements of a known array value, expanding a repetition. *)
      let array_elements = function
        | Array_expression (elements, _) -> Some elements
        | Array_repeat (value, Integer { negative = false; digits; _ }, _) ->
            Option.map (fun count -> List.init count (fun _ -> value)) (int_of_string_opt digits)
        | _ -> None
      in
      (* Replaces the element at [path] of a known tuple or array value, applying a compound
         operator. [position] evaluates an index expression. *)
      let rec assign_element position current path operator rhs span =
        match path with
        | [] -> (
            match (operator, current) with
            | Set, _ -> Some (fold_integer_constant rhs)
            | _, Some left ->
                let operator =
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
                Some
                  (fold_integer_constant
                     (Binary { left; operator; right = rhs; operator_span = span; span }))
            | _, None -> None)
        | (Step_deref | Step_name _) :: _ -> None
        | Step_field index :: rest -> (
            match current with
            | Some (Tuple_expression (elements, tuple_span)) when index < List.length elements ->
                Option.map
                  (fun updated ->
                    Tuple_expression
                      ( List.mapi (fun i element -> if i = index then updated else element) elements,
                        tuple_span ))
                  (assign_element position (Some (List.nth elements index)) rest operator rhs span)
            | _ -> None)
        | Step_index index_expression :: rest -> (
            match (current, position index_expression) with
            | Some array, Some index -> (
                match array_elements array with
                | Some elements when index < List.length elements ->
                    Option.map
                      (fun updated ->
                        Array_expression
                          ( List.mapi
                              (fun i element -> if i = index then updated else element)
                              elements,
                            span ))
                      (assign_element position
                         (Some (List.nth elements index))
                         rest operator rhs span)
                | Some elements ->
                    report ~code:"S0063" ~span
                      (Printf.sprintf "index %d is out of range for an array of %d elements" index
                         (List.length elements));
                    None
                | None -> None)
            | _ -> None)
      in
      let evaluate_condition condition =
        Opal_semantic_condition_eval.evaluate
          ~lookup:(function
            | Name (name, _) -> Option.bind (Hashtbl.find_opt !active_values name) ( ! ) | _ -> None)
          ~integer:(fun expr ->
            match fold_integer_constant (substitute expr) with
            | Integer literal -> Some (literal.negative, Opal_integer.literal_value literal)
            | _ -> None)
          condition
      in
      let rec evaluate_expression local_values expr_value =
        tick ();
        active_values := local_values;
        match substitute expr_value with
        | Loop_expression loop -> evaluate_loop local_values loop
        | Tuple_expression (elements, span) ->
            let values = List.map (evaluate_expression local_values) elements in
            if List.for_all Option.is_some values then
              Some (Tuple_expression (List.map Option.get values, span))
            else None
        | Array_expression (elements, span) ->
            let values = List.map (evaluate_expression local_values) elements in
            if List.for_all Option.is_some values then
              Some (Array_expression (List.map Option.get values, span))
            else None
        | Array_repeat (value, count, span) -> (
            match
              (evaluate_expression local_values value, evaluate_expression local_values count)
            with
            | Some value, Some count -> (
                match fold_integer_constant count with
                | Integer { negative = false; _ } as count ->
                    Some (Array_repeat (value, count, span))
                | _ -> None)
            | _ -> None)
        | Index (array, position, span) -> (
            match
              (evaluate_expression local_values array, evaluate_expression local_values position)
            with
            | Some array, Some position -> (
                match (array_elements array, fold_integer_constant position) with
                | Some elements, Integer { negative = false; digits; _ } -> (
                    match int_of_string_opt digits with
                    | Some index when index < List.length elements -> Some (List.nth elements index)
                    | _ ->
                        report ~code:"S0063" ~span
                          (Printf.sprintf "index %s is out of range for an array of %d elements"
                             digits (List.length elements));
                        None)
                | _ -> None)
            | _ -> None)
        | Array_length (array, span) -> (
            match evaluate_expression local_values array with
            | Some array ->
                Option.map
                  (fun elements ->
                    Integer
                      { negative = false; digits = string_of_int (List.length elements); span })
                  (array_elements array)
            | None -> None)
        | Tuple_access (value, index, _) -> (
            match evaluate_expression local_values value with
            | Some (Tuple_expression (elements, _)) when index < List.length elements ->
                Some (List.nth elements index)
            | _ -> None)
        | Call _ as call -> (
            let call = substitute call in
            ignore (with_constant (fun () -> expression caller environment call));
            match Expression_table.find_opt constant_references call with
            | Some value -> Some (fold_integer_constant value)
            | None -> None)
        | If_expression conditional -> (
            let rec choose = function
              | [] -> None
              | branch :: rest -> (
                  match branch.branch_condition with
                  | None -> Some branch
                  | Some condition -> (
                      match evaluate_condition condition with
                      | Some true -> Some branch
                      | Some false -> choose rest
                      | None -> None))
            in
            match choose conditional.conditional_branches with
            | None -> None
            | Some branch -> (
                match evaluate_statements local_values branch.branch_body with
                | Some returned -> Some returned
                | None -> Option.bind branch.branch_result (evaluate_expression local_values)))
        | Binary node ->
            Some
              (fold_integer_constant
                 (Binary
                    {
                      node with
                      left =
                        Option.value ~default:node.left (evaluate_expression local_values node.left);
                      right =
                        Option.value ~default:node.right
                          (evaluate_expression local_values node.right);
                    }))
        | Unary (op, value, span) ->
            Option.map
              (fun value -> Unary (op, value, span))
              (evaluate_expression local_values value)
        | Unary_negate (value, span) ->
            Option.map
              (fun value -> Unary_negate (value, span))
              (evaluate_expression local_values value)
        | Grouped (value, span) ->
            Option.map (fun value -> Grouped (value, span)) (evaluate_expression local_values value)
        | value -> Some value
      and index_position local_values index_expression =
        match
          Option.map fold_integer_constant (evaluate_expression local_values index_expression)
        with
        | Some (Integer { negative = false; digits; _ }) -> int_of_string_opt digits
        | _ -> None
      and evaluate_statements local_values statements =
        let previous = !active_values in
        active_values := local_values;
        Fun.protect
          ~finally:(fun () -> active_values := previous)
          (fun () -> evaluate_statement_sequence local_values statements)
      and evaluate_statement_sequence local_values = function
        | [] -> None
        | Return (Some value, _) :: _ ->
            evaluate_expression local_values value |> Option.map fold_integer_constant
        | Return (None, _) :: _ -> None
        | Define declaration :: rest ->
            tick ();
            let initial =
              Option.map
                (fun value ->
                  Option.value
                    ~default:(fold_integer_constant (substitute value))
                    (evaluate_expression local_values value))
                declaration.binding_initializer
            in
            Hashtbl.replace local_values declaration.binding_name (ref initial);
            evaluate_statements local_values rest
        | Assign assignment :: rest ->
            tick ();
            (match Hashtbl.find_opt local_values assignment.assignment_name with
            | None -> ()
            | Some target ->
                let rhs =
                  Option.value
                    ~default:(substitute assignment.assignment_value)
                    (evaluate_expression local_values assignment.assignment_value)
                in
                let next =
                  match (assignment.assignment_operator, !target) with
                  | Set, _ -> Some (fold_integer_constant rhs)
                  | _, Some left ->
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
                      Some
                        (fold_integer_constant
                           (Binary
                              {
                                left;
                                operator;
                                right = rhs;
                                operator_span = assignment.assignment_name_span;
                                span = assignment.assignment_span;
                              }))
                  | _, None -> None
                in
                target := next);
            evaluate_statements local_values rest
        | Define_pattern declaration :: rest ->
            tick ();
            let initial = evaluate_expression local_values declaration.pattern_initializer in
            let rec bind pattern value =
              match (pattern, value) with
              | Pattern_name (name, _), value -> Hashtbl.replace local_values name (ref value)
              | Pattern_discard _, _ -> ()
              | Pattern_tuple (parts, _), Some (Tuple_expression (elements, _))
                when List.length parts = List.length elements ->
                  List.iter2 (fun part element -> bind part (Some element)) parts elements
              | Pattern_tuple (parts, _), _ -> List.iter (fun part -> bind part None) parts
              | Pattern_struct (fields, _, _), _ ->
                  List.iter (fun (_, part, _) -> bind part None) fields
            in
            bind declaration.pattern initial;
            evaluate_statements local_values rest
        | Assign_place assignment :: rest ->
            tick ();
            (match Opal_semantic_syntax.place_path assignment.place with
            | Some (name, _, path) -> (
                match Hashtbl.find_opt local_values name with
                | Some target ->
                    let rhs =
                      Option.value
                        ~default:(substitute assignment.place_value)
                        (evaluate_expression local_values assignment.place_value)
                    in
                    target :=
                      assign_element (index_position local_values) !target path
                        assignment.place_operator rhs assignment.place_span
                | None -> ())
            | None -> ());
            evaluate_statements local_values rest
        | Assign_tuple assignment :: rest ->
            tick ();
            let value = evaluate_expression local_values assignment.tuple_value in
            let rec assign target value =
              match (target, value) with
              | Target_discard _, _ -> ()
              | Target_place place, value -> (
                  match Opal_semantic_syntax.place_path place with
                  | Some (name, _, path) -> (
                      match (Hashtbl.find_opt local_values name, value) with
                      | Some cell, Some value ->
                          cell :=
                            assign_element (index_position local_values) !cell path Set value
                              assignment.tuple_span
                      | Some cell, None -> cell := None
                      | None, _ -> ())
                  | None -> ())
              | Target_tuple (parts, _), Some (Tuple_expression (elements, _))
                when List.length parts = List.length elements ->
                  List.iter2 (fun part element -> assign part (Some element)) parts elements
              | Target_tuple (parts, _), _ -> List.iter (fun part -> assign part None) parts
            in
            assign assignment.tuple_targets value;
            evaluate_statements local_values rest
        | Expression (value, _) :: rest ->
            ignore (with_constant (fun () -> expression caller environment (substitute value)));
            evaluate_statements local_values rest
        | Block (body, _) :: rest -> (
            match evaluate_statements (Hashtbl.copy local_values) body with
            | Some value -> Some value
            | None -> evaluate_statements local_values rest)
        | If_statement conditional :: rest -> (
            let rec choose = function
              | [] -> None
              | branch :: branches -> (
                  match branch.branch_condition with
                  | None -> Some branch
                  | Some condition -> (
                      match evaluate_condition condition with
                      | Some true -> Some branch
                      | Some false -> choose branches
                      | None -> None))
            in
            match choose conditional.conditional_branches with
            | Some branch -> (
                match evaluate_statements local_values branch.branch_body with
                | Some value -> Some value
                | None -> evaluate_statements local_values rest)
            | None -> evaluate_statements local_values rest)
        | Loop_statement loop :: rest -> (
            match evaluate_loop local_values loop with
            | Some returned -> Some returned
            | None -> evaluate_statements local_values rest)
        | Break transfer :: _ ->
            let label = Option.map fst transfer.break_label in
            let value =
              Option.map
                (fun value -> Option.value ~default:value (evaluate_expression local_values value))
                transfer.break_value
            in
            raise (Compile_time_break (label, value))
        | Continue transfer :: _ ->
            raise (Compile_time_continue (Option.map fst transfer.continue_label))
        | Nested_function _ :: rest -> evaluate_statement_sequence local_values rest
        | Defer _ :: _ -> None
      and evaluate_loop local_values loop =
        let own_label = Option.map fst loop.loop_label in
        let catches label = label = None || label = own_label in
        let item_state =
          match loop.loop_kind with
          | For_loop range -> Some (range.item_name, Hashtbl.find_opt local_values range.item_name)
          | _ -> None
        in
        Fun.protect
          ~finally:(fun () ->
            match item_state with
            | Some (name, Some prior) -> Hashtbl.replace local_values name prior
            | Some (name, None) -> Hashtbl.remove local_values name
            | None -> ())
          (fun () ->
            let for_range =
              match loop.loop_kind with
              | For_loop range -> (
                  let get_integer expr =
                    Option.bind (evaluate_expression local_values expr) (fun value ->
                        match fold_integer_constant (substitute value) with
                        | Integer lit -> Some (lit.negative, Opal_integer.literal_value lit)
                        | _ -> None)
                  in
                  match
                    ( get_integer range.start_value,
                      get_integer range.end_value,
                      get_integer
                        (Option.value
                           ~default:
                             (Integer { negative = false; digits = "1"; span = loop.loop_span })
                           range.step_value) )
                  with
                  | Some first, Some last, Some step ->
                      Some (range.item_name, range.item_span, range.inclusive, ref first, last, step)
                  | _ -> None)
              | _ -> None
            in
            let range_continue inclusive current last step =
              let compare = Opal_semantic_condition_eval.compare_signed in
              let c = compare current last in
              if snd step = "0" then false
              else if fst step then if inclusive then c >= 0 else c > 0
              else if inclusive then c <= 0
              else c < 0
            in
            let rec iterate () =
              tick ();
              active_values := local_values;
              let allowed =
                match (loop.loop_kind, for_range) with
                | Infinite_loop, _ -> true
                | While_loop condition, _ -> evaluate_condition (substitute condition) = Some true
                | For_loop _, Some (_, _, inclusive, current, last, step) ->
                    range_continue inclusive !current last step
                | For_loop _, None -> false
              in
              if not allowed then None
              else begin
                (match for_range with
                | Some (item_name, item_span, _, current, _, _) ->
                    let lit =
                      { negative = fst !current; digits = snd !current; span = item_span }
                    in
                    Hashtbl.replace local_values item_name (ref (Some (Integer lit)))
                | None -> ());
                let body_result =
                  try
                    match evaluate_statements (Hashtbl.copy local_values) loop.loop_body with
                    | Some returned -> `Return returned
                    | None -> `Normal
                  with
                  | Compile_time_break (label, value) when catches label -> `Break value
                  | Compile_time_continue label when catches label -> `Continue
                in
                match body_result with
                | `Return returned -> Some returned
                | `Break value -> Option.bind value (evaluate_expression local_values)
                | `Continue | `Normal -> (
                    match (loop.loop_kind, for_range) with
                    | For_loop range, Some (_, item_span, _, current, _, step) ->
                        let next = Opal_integer.signed_add !current step in
                        let item_type =
                          match Expression_table.find_opt expression_types range.start_value with
                          | Some term -> (
                              match Opal_types.resolve term with
                              | Some typ -> typ
                              | None -> Signed 32)
                          | None -> Signed 32
                        in
                        let fits =
                          match item_type with
                          | Signed _ | Unsigned _ ->
                              Opal_integer.literal_fits item_type
                                { negative = fst next; digits = snd next; span = item_span }
                          | _ -> true
                        in
                        if fits then (
                          current := next;
                          iterate ())
                        else None
                    | _ -> iterate ())
              end
            in
            try iterate () with
            | Compile_time_break (label, value) when catches label ->
                Option.bind value (evaluate_expression local_values)
            | Compile_time_continue label when catches label -> iterate ())
      in
      match
        try evaluate_statements values callee.declaration.body
        with Compile_time_fuel_exhausted ->
          fuel_exhausted := true;
          report ~code:"V0017" ~span
            ("compile-time evaluation exceeded its 1,000,000-step budget while evaluating '" ^ name
           ^ "'");
          None
      with
      | Some expanded ->
          let actual = with_constant (fun () -> expression caller environment expanded) in
          constrain ~code:"V0015" span
            (Printf.sprintf "compile-time result of '%s'" name)
            actual (Opal_types.Variable callee.return_type);
          Expression_table.replace constant_references expr expanded;
          actual
      | None when not !fuel_exhausted ->
          report ~code:"V0016" ~span
            (Printf.sprintf "pure function '%s' did not produce a compile-time value" name);
          Opal_types.Variable callee.return_type
      | None -> Opal_types.Variable callee.return_type
  end
  else Opal_types.Variable callee.return_type
