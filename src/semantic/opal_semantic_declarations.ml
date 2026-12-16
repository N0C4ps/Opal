(* Function declarations: signatures, naming style, entry point contract and recursion rules. *)
open Opal_ast
open Opal_semantic_context

let check (ctx : Opal_semantic_context.t) =
  let { infos; signatures; report; warn; constrain; resolve_signature; _ } = ctx in
  List.iter
    (fun info ->
      let f = info.declaration in
      if f.name = "debug_print" then
        report ~code:"S0004" ~span:f.name_span
          "'debug_print' is a compiler intrinsic and cannot be declared as a function";
      if f.name = "debug_read_i32" then
        report ~code:"S0004" ~span:f.name_span
          "'debug_read_i32' is a compiler intrinsic and cannot be declared as a function";
      if Hashtbl.mem signatures f.symbol_name then
        report ~code:"S0002" ~span:f.name_span
          (Printf.sprintf
             "duplicate function name '%s' in the same scope; function overloading is not supported"
             f.name)
      else Hashtbl.add signatures f.symbol_name info;
      let lower c = c >= 'a' && c <= 'z' and digit c = c >= '0' && c <= '9' in
      (* A method is checked by its own name, without the type before the dot. *)
      let bare =
        match String.rindex_opt f.name '.' with
        | Some i -> String.sub f.name (i + 1) (String.length f.name - i - 1)
        | None -> f.name
      in
      let rec has_double_underscore i =
        i + 1 < String.length bare
        && ((bare.[i] = '_' && bare.[i + 1] = '_') || has_double_underscore (i + 1))
      in
      let style_ok =
        String.length bare > 0
        && bare.[0] <> '_'
        && bare.[String.length bare - 1] <> '_'
        && (not (has_double_underscore 0))
        && String.for_all (fun c -> lower c || digit c || c = '_') bare
      in
      if not style_ok then
        warn ~span:f.name_span
          ~notes:[ "function names use lowercase ASCII words separated by single underscores" ]
          (Printf.sprintf "function name '%s' does not follow the GEMlang snake_case standard"
             f.name))
    infos;
  List.iter
    (fun info ->
      let f = info.declaration in
      List.iteri
        (fun i parameter ->
          match parameter.typ with
          | None -> ()
          | Some typ ->
              constrain parameter.span
                ("parameter '" ^ parameter.name ^ "'")
                (Opal_types.Variable info.parameter_types.(i))
                (Opal_types.Primitive typ))
        f.parameters;
      match f.return_type with
      | None -> ()
      | Some typ ->
          constrain f.name_span
            ("return type of '" ^ f.name ^ "'")
            (Opal_types.Variable info.return_type) (Opal_types.Primitive typ))
    infos;
  (match
     List.filter (fun i -> i.declaration.name = "main" && i.declaration.parent_path = []) infos
   with
  | [] -> report "program must define fn! main()"
  | info :: _ -> (
      let f = info.declaration in
      if f.permission <> General_effects then
        report ~span:f.name_span
          ~notes:
            [
              "the program entry point may perform I/O and other effects, so it must declare \
               general effect permission with 'fn!'";
            ]
          "the program entry point must be declared with 'fn!'";
      if f.parameters <> [] then
        report ~span:f.name_span "main must not take parameters in the first version";
      match f.return_type with
      | Some typ when typ <> Unsigned 8 -> report ~span:f.name_span "main must return u8"
      | Some _ -> ()
      | None ->
          constrain f.name_span "inferred return type of main"
            (Opal_types.Variable info.return_type) (Opal_types.Primitive (Unsigned 8))));
  let rec calls_in_expression = function
    | Call (name, args, _) -> name :: List.concat_map calls_in_expression args
    | Enum_literal e -> List.concat_map calls_in_expression (enum_arguments e)
    | Method_call m ->
        (* Not resolved yet: any function [Type.name] might be the callee. *)
        let suffix = "." ^ m.method_name in
        List.filter_map
          (fun i ->
            if String.ends_with ~suffix i.declaration.name then Some i.declaration.name else None)
          infos
        @ List.concat_map calls_in_expression (m.method_receiver :: m.method_args)
    | Mut_argument (value, _)
    | Grouped (value, _)
    | Unary_negate (value, _)
    | Unary (_, value, _)
    | Convert (_, value, _, _) ->
        calls_in_expression value
    | Tuple_expression (elements, _) -> List.concat_map calls_in_expression elements
    | Tuple_access (value, _, _) | Array_length (value, _) -> calls_in_expression value
    | Array_expression (elements, _) -> List.concat_map calls_in_expression elements
    | Array_repeat (value, count, _) -> calls_in_expression value @ calls_in_expression count
    | Index (array, position, _) -> calls_in_expression array @ calls_in_expression position
    | Slice_expression s ->
        calls_in_expression s.base
        @ Option.fold ~none:[] ~some:calls_in_expression s.lower
        @ Option.fold ~none:[] ~some:calls_in_expression s.upper
    | Binary node -> calls_in_expression node.left @ calls_in_expression node.right
    | If_expression conditional ->
        List.concat_map
          (fun branch ->
            Option.fold ~none:[] ~some:calls_in_expression branch.branch_condition
            @ calls_in_statements branch.branch_body
            @ Option.fold ~none:[] ~some:calls_in_expression branch.branch_result)
          conditional.conditional_branches
    | Loop_expression loop -> calls_in_statements loop.loop_body
    | _ -> []
  and calls_in_statements statements =
    List.concat_map
      (function
        | Nested_function _ -> []
        | Return (value, _) -> Option.fold ~none:[] ~some:calls_in_expression value
        | Expression (value, _) -> calls_in_expression value
        | Block (body, _) | Defer (body, _) | Loop_statement { loop_body = body; _ } ->
            calls_in_statements body
        | Define declaration ->
            Option.fold ~none:[] ~some:calls_in_expression declaration.binding_initializer
        | Assign assignment -> calls_in_expression assignment.assignment_value
        | Define_pattern declaration -> calls_in_expression declaration.pattern_initializer
        | Assign_place assignment -> calls_in_expression assignment.place_value
        | Assign_tuple assignment -> calls_in_expression assignment.tuple_value
        | If_statement conditional ->
            List.concat_map
              (fun branch ->
                Option.fold ~none:[] ~some:calls_in_expression branch.branch_condition
                @ calls_in_statements branch.branch_body)
              conditional.conditional_branches
        | Break transfer -> Option.fold ~none:[] ~some:calls_in_expression transfer.break_value
        | Continue _ -> [])
      statements
  in
  let call_graph = Hashtbl.create (List.length infos) in
  List.iter
    (fun info ->
      Hashtbl.replace call_graph info.declaration.symbol_name
        (List.filter_map
           (fun name ->
             Option.map (fun target -> target.declaration.symbol_name) (resolve_signature info name))
           (calls_in_statements info.declaration.body)))
    infos;
  let rec reaches_self origin current visited =
    let next = Option.value ~default:[] (Hashtbl.find_opt call_graph current) in
    List.exists
      (fun callee ->
        callee = origin
        || ((not (List.mem callee visited)) && reaches_self origin callee (current :: visited)))
      next
  in
  List.iter
    (fun info ->
      let name = info.declaration.symbol_name in
      if info.declaration.return_type = None && reaches_self name name [] then
        report ~code:"S0044" ~span:info.declaration.name_span
          (Printf.sprintf "recursive function '%s' must declare its return type explicitly" name))
    infos;
  ()
