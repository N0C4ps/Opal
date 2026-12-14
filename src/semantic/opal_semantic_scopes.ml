open Opal_ast

(* Flattens nested functions and records which enclosing constants and values
   each nested function may or may not capture. *)
let analyze (program : Opal_ast.program) =
  let rec nested_in_statement = function
    | Nested_function function_ -> [ function_ ]
    | Block (body, _) | Loop_statement { loop_body = body; _ } -> nested_in_statements body
    | If_statement conditional ->
        List.concat_map
          (fun branch -> nested_in_statements branch.branch_body)
          conditional.conditional_branches
    | _ -> []
  and nested_in_statements statements = List.concat_map nested_in_statement statements in
  let rec flatten_function function_ =
    function_ :: List.concat_map flatten_function (nested_in_statements function_.body)
  in
  let program = List.concat_map flatten_function program in
  let captured_constants = Hashtbl.create 16 and forbidden_captures = Hashtbl.create 16 in
  let rec capture_nested inherited_constants inherited_values function_ =
    let inherited_values =
      inherited_values
      @ List.map
          (fun (parameter : Opal_ast.parameter) -> (parameter.name, parameter.span))
          function_.parameters
    in
    let rec visit constants values = function
      | [] -> ()
      | Define ({ binding_kind = Constant; _ } as declaration) :: rest ->
          visit (constants @ [ declaration ]) values rest
      | Define declaration :: rest ->
          visit constants
            (values @ [ (declaration.binding_name, declaration.binding_name_span) ])
            rest
      | Nested_function child :: rest ->
          Hashtbl.replace captured_constants child.symbol_name constants;
          Hashtbl.replace forbidden_captures child.symbol_name values;
          capture_nested constants values child;
          visit constants values rest
      | Block (body, _) :: rest ->
          visit constants values body;
          visit constants values rest
      | If_statement conditional :: rest ->
          List.iter
            (fun branch -> visit constants values branch.branch_body)
            conditional.conditional_branches;
          visit constants values rest
      | Loop_statement loop :: rest ->
          visit constants values loop.loop_body;
          visit constants values rest
      | _ :: rest -> visit constants values rest
    in
    visit inherited_constants inherited_values function_.body
  in
  List.iter (capture_nested [] [])
    (List.filter (fun function_ -> function_.parent_path = []) program);
  (program, captured_constants, forbidden_captures)
