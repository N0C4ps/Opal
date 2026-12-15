(* Checks every function body and evaluates constants that were never referenced. *)
open Opal_ast
open Opal_semantic_context

let check (ctx : Opal_semantic_context.t) =
  let {
    infos;
    report;
    fresh;
    constrain;
    active_function;
    all_locals;
    captured_parent_ids;
    current_flow_events;
    emit_flow;
    fresh_local_id;
    statements_hook;
    _;
  } =
    ctx
  in
  let statements info environment unreachable list =
    !statements_hook info environment unreachable list
  in
  List.iter
    (fun info ->
      let f = info.declaration and environment = Hashtbl.create 16 in
      active_function := Some info;
      current_flow_events := [];
      (match f.return_region with
      | None -> ()
      | Some (name, span) -> (
          let owner = List.find_opt (fun (p : Opal_ast.parameter) -> p.name = name) f.parameters in
          (match owner with
          | None ->
              report ~code:"S0094" ~span
                (Printf.sprintf "'in %s' does not name a parameter of '%s'" name f.name)
          | Some { typ = Some (Region | View (_, Region)); mutable_parameter = false; _ }
          | Some { typ = Some Region; _ } ->
              ()
          | Some _ ->
              report ~code:"S0094" ~span
                (Printf.sprintf "'in %s' needs a parameter of type Region or view Region" name));
          match f.return_type with
          | Some (View _ | Slice _ | Str) -> ()
          | _ ->
              report ~code:"S0094" ~span
                ~notes:[ "'in' binds a returned view or slice to a region" ]
                (Printf.sprintf "'%s' returns no view or slice, so it cannot be 'in %s'" f.name name)
          ));
      (* A C function crosses the boundary with machine scalars and raw pointers only. *)
      if f.extern_abi <> None then begin
        let c_type = function
          | Opal_ast.Signed _ | Unsigned _ | Isize | Usize | F32 | F64 | Bool | Char | Raw_pointer _
            ->
              true
          | _ -> false
        in
        List.iter
          (fun (p : Opal_ast.parameter) ->
            (match p.typ with
            | Some t when not (c_type t) ->
                report ~code:"S0099" ~span:p.span
                  ~notes:[ "numbers, bool, char and raw_ptr cross the C boundary" ]
                  (Printf.sprintf "parameter '%s' of extern '%s' has type %s, which has no C layout"
                     p.name f.name (Opal_integer.type_to_string t))
            | _ -> ());
            if p.mutable_parameter || p.move_parameter then
              report ~code:"S0099" ~span:p.span
                (Printf.sprintf "parameter '%s' of extern '%s' cannot be 'mut' or 'move'" p.name
                   f.name))
          f.parameters;
        match f.return_type with
        | Some t when t <> Void && not (c_type t) ->
            report ~code:"S0099" ~span:f.name_span
              (Printf.sprintf "extern '%s' returns %s, which has no C layout" f.name
                 (Opal_integer.type_to_string t))
        | _ -> ()
      end;
      List.iter
        (fun (capture : Opal_ast.binding_decl) ->
          let local_type =
            match capture.binding_type with
            | Some typ -> Opal_types.Primitive typ
            | None -> Opal_types.Variable (fresh ())
          in
          let parent =
            List.find_opt
              (fun outer ->
                outer.local_name = capture.binding_name
                && outer.local_span = capture.binding_name_span
                && not outer.is_parameter)
              !all_locals
          in
          let binding =
            {
              local_id = fresh_local_id ();
              local_name = "_capture_" ^ capture.binding_name;
              local_kind = Constant;
              local_type;
              initialized = true;
              assigned = false;
              used = false;
              local_span = capture.binding_name_span;
              is_parameter = false;
              constant_value = capture.binding_initializer;
              constant_state = 0;
            }
          in
          all_locals := binding :: !all_locals;
          Option.iter
            (fun parent -> Hashtbl.replace captured_parent_ids binding.local_id parent.local_id)
            parent;
          Hashtbl.replace environment capture.binding_name binding)
        info.captured_constants;
      List.iteri
        (fun i (parameter : Opal_ast.parameter) ->
          if Hashtbl.mem environment parameter.name then
            report ~code:"S0021" ~span:parameter.span
              (Printf.sprintf "duplicate parameter '%s'" parameter.name)
          else
            let binding =
              {
                local_id = fresh_local_id ();
                local_name = parameter.name;
                local_kind =
                  (if parameter.mutable_parameter || parameter.move_parameter then Mutable
                   else Immutable);
                local_type = Opal_types.Variable info.parameter_types.(i);
                initialized = true;
                assigned = false;
                used = f.extern_abi <> None;
                local_span = parameter.span;
                is_parameter = true;
                constant_value = None;
                constant_state = 0;
              }
            in
            all_locals := binding :: !all_locals;
            Hashtbl.add environment parameter.name binding;
            emit_flow
              (Opal_flow.Declare
                 {
                   id = binding.local_id;
                   kind =
                     (if parameter.mutable_parameter || parameter.move_parameter then Opal_flow.Var
                      else Opal_flow.Val);
                   initialized = true;
                   span = parameter.span;
                 }))
        f.parameters;
      let rec contains_value_return statements =
        List.exists
          (function
            | Return (Some _, _) -> true
            | Block (body, _) | Loop_statement { loop_body = body; _ } -> contains_value_return body
            | If_statement conditional ->
                List.exists
                  (fun branch -> contains_value_return branch.branch_body)
                  conditional.conditional_branches
            | _ -> false)
          statements
      in
      let has_value_return = contains_value_return f.body in
      let returns = statements info environment false f.body in
      let must_return_value =
        match f.return_type with
        | Some Void -> false
        | Some _ -> true
        | None when f.name = "main" && f.parent_path = [] -> true
        | None -> has_value_return
      in
      if must_return_value then begin
        if (not returns) && f.extern_abi = None then
          report ~code:"S0022" ~span:f.span
            (Printf.sprintf "not every path in function '%s' returns a value" f.name)
      end
      else
        constrain ~code:"S0026" f.name_span
          ("inferred return type of '" ^ f.name ^ "'")
          (Opal_types.Variable info.return_type) (Opal_types.Primitive Void);
      let graph = Opal_semantic_flow_graph.build (List.rev !current_flow_events) in
      List.iter
        (fun issue ->
          let code =
            match issue.Opal_flow.code with
            | "FL0010" -> "V0001"
            | "FL0011" -> "V0007"
            | code -> code
          in
          report ~code ~span:issue.span issue.message)
        (Opal_flow.analyze graph))
    infos;
  ()

let check_unevaluated_constants (ctx : Opal_semantic_context.t) =
  let { infos; constrain; all_locals; with_constant; expression_hook; _ } = ctx in
  let expression caller environment expr = !expression_hook caller environment expr in
  (match infos with
  | caller :: _ ->
      List.iter
        (fun binding ->
          match binding.constant_value with
          | None -> ()
          | Some value when binding.constant_state = 0 ->
              binding.constant_state <- 1;
              let actual = with_constant (fun () -> expression caller (Hashtbl.create 0) value) in
              constrain ~code:"V0004" binding.local_span
                ("constant '" ^ binding.local_name ^ "'")
                actual binding.local_type;
              binding.constant_state <- 2
          | Some _ -> ())
        (List.rev !all_locals)
  | [] -> ());
  ()
