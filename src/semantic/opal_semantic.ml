type result = { diagnostics : Opal_diagnostic.t list; typed_program : Opal_ast.typed_program }

let compare_diagnostic a b =
  match (a.Opal_diagnostic.span, b.Opal_diagnostic.span) with
  | Some x, Some y ->
      let by_file = String.compare x.file y.file in
      if by_file <> 0 then by_file
      else
        let by_line = Int.compare x.start_pos.line y.start_pos.line in
        if by_line <> 0 then by_line else Int.compare x.start_pos.column y.start_pos.column
  | None, None -> 0
  | None, Some _ -> -1
  | Some _, None -> 1

let analyze ?category ?(pointer_bits = Sys.word_size) ?(target = Opal_target.Hosted)
    ?(constants = []) ?(types = []) (program : Opal_ast.program) =
  Opal_nominal.install types;
  (* A [self] that reads or mutates a linear value cannot take it by value: it is a view. *)
  let program =
    List.map
      (fun (f : Opal_ast.function_decl) ->
        match (String.index_opt f.name '.', f.parameters) with
        | Some _, ({ name = "self"; typ = Some (Named owner as self_type); _ } as self) :: rest
          when Opal_nominal.is_linear self_type && not self.move_parameter ->
            let view = Opal_ast.View (self.mutable_parameter, Named owner) in
            { f with parameters = { self with typ = Some view; mutable_parameter = false } :: rest }
        | _ -> f)
      program
  in
  let program, constants, length_errors = Opal_semantic_array_lengths.resolve ~constants program in
  Opal_semantic_defer.seen := false;
  let ctx = Opal_semantic_context.create ~pointer_bits ~target ~constants program in
  ctx.diagnostics := List.rev_append length_errors !(ctx.diagnostics);
  Opal_semantic_expressions.install ctx;
  Opal_semantic_conditionals.install ctx;
  Opal_semantic_loops.install ctx;
  Opal_semantic_statements.install ctx;
  Opal_semantic_declarations.check ctx;
  Opal_semantic_types.check ctx types;
  Opal_semantic_constants.declare_globals ctx;
  Opal_semantic_functions.check ctx;
  Opal_semantic_types.resolve_inferred ctx;
  Opal_semantic_functions.check_unevaluated_constants ctx;
  Opal_semantic_usage.warn_unused ctx;
  Opal_semantic_literals.infer_defaults ctx;
  Opal_semantic_literals.check_float_literals ctx;
  Opal_semantic_literals.check_unary_negation ctx;
  Opal_semantic_operators.check_operators ctx;
  Opal_semantic_conversions.check ctx;
  Opal_semantic_operators.check_compound_zero ctx;
  Opal_semantic_operators.inspect_constants ctx;
  Opal_semantic_results.check_void_returns ctx;
  Opal_semantic_results.check_discarded_results ctx;
  Opal_semantic_literals.check_integer_literals ctx;
  Opal_semantic_results.check_debug_print_arguments ctx;
  Opal_semantic_results.check_unresolved_inference ctx;
  let diagnostics = List.stable_sort compare_diagnostic (List.rev !(ctx.diagnostics)) in
  let typed_program =
    if Opal_diagnostic.has_errors diagnostics then
      { Opal_ast.typed_constants = []; typed_functions = [] }
    else Opal_semantic_typed.build ctx
  in
  let typed_program = Opal_semantic_defer.expand typed_program in
  let region_errors =
    if Opal_diagnostic.has_errors diagnostics then []
    else
      Opal_semantic_slice_regions.check typed_program
      @ Opal_semantic_moves.check ~target:ctx.target ?category typed_program
  in
  (* A deferred block is checked once per exit it is copied to; report each problem once. *)
  let region_errors =
    let seen = Hashtbl.create 8 in
    List.filter
      (fun (d : Opal_diagnostic.t) ->
        let key =
          (d.code, Option.map (fun (s : Opal_span.t) -> s.start_pos.offset) d.span, d.message)
        in
        if Hashtbl.mem seen key then false
        else begin
          Hashtbl.replace seen key ();
          true
        end)
      region_errors
  in
  let diagnostics = List.stable_sort compare_diagnostic (diagnostics @ region_errors) in
  let typed_program =
    if region_errors = [] then typed_program
    else { Opal_ast.typed_constants = []; typed_functions = [] }
  in
  { diagnostics; typed_program }
