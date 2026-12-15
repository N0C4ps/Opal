(* Diagnostics derived from fully resolved types. *)
open Opal_ast
open Opal_semantic_context

let check_void_returns (ctx : Opal_semantic_context.t) =
  let { report; void_returns; _ } = ctx in
  List.iter
    (fun (term, span) ->
      if Opal_types.resolve term = Some Void then
        report ~code:"S0026" ~span "a void function must use 'return' without an expression")
    !void_returns;
  ()

let check_discarded_results (ctx : Opal_semantic_context.t) =
  let { warn; discarded_results; _ } = ctx in
  List.iter
    (fun (term, span) ->
      match Opal_types.resolve term with
      | Some Void -> ()
      | Some _ ->
          warn ~code:"W0014" ~span
            ~notes:
              [ "write 'val _ = function_call(...)' when discarding the result is intentional" ]
            "function result is discarded; bind it or discard it explicitly"
      | None -> ())
    !discarded_results;
  ()

let check_debug_print_arguments (ctx : Opal_semantic_context.t) =
  let { report; expression_types; debug_print_calls; _ } = ctx in
  let expression_span = Opal_semantic_syntax.expression_span in
  Expression_table.iter
    (fun _ (_format, args, _pieces) ->
      List.iter
        (fun arg ->
          match Expression_table.find_opt expression_types arg with
          | Some term -> (
              match Opal_types.resolve term with
              | Some (Signed n | Unsigned n) when n <= 64 -> ()
              | Some (Isize | Usize | F32 | F64 | Bool | Char | Str) -> ()
              | Some typ ->
                  report ~code:"S0034" ~span:(expression_span arg)
                    ("debug_print does not support values of type "
                   ^ Opal_integer.type_to_string typ)
              | None -> ())
          | None -> ())
        args)
    debug_print_calls;
  ()

let check_unresolved_inference (ctx : Opal_semantic_context.t) =
  let { infos; report; _ } = ctx in
  let unresolved = Hashtbl.create 16 in
  List.iter
    (fun info ->
      List.iteri
        (fun i (parameter : Opal_ast.parameter) ->
          let variable = info.parameter_types.(i) in
          if (Opal_types.root variable).binding = None then
            let root = Opal_types.root variable in
            Hashtbl.replace unresolved (Opal_types.root_id root)
              ( parameter.span,
                Printf.sprintf "cannot infer type of parameter '%s' in function '%s'" parameter.name
                  info.declaration.name ))
        info.declaration.parameters;
      let variable = info.return_type in
      if (Opal_types.root variable).binding = None then
        let root = Opal_types.root variable in
        Hashtbl.replace unresolved (Opal_types.root_id root)
          ( info.declaration.name_span,
            Printf.sprintf
              "cannot infer return type of function '%s'; add a return type annotation or \
               constrain it through calls"
              info.declaration.name ))
    infos;
  Hashtbl.iter (fun _ (span, message) -> report ~code:"T0001" ~span message) unresolved;
  ()
