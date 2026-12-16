(* Resolves array lengths written as constant expressions, such as [[N]i32] or [[N * 2]u8],
   to numbers before any type checking. The length may name a global constant or a constant
   declared in an enclosing block. *)
open Opal_ast

let largest_length = 0x7FFF_FFFF

let resolve ~(constants : binding_decl list) (program : program) =
  let errors = ref [] in
  let report span message =
    errors := Opal_diagnostic.error ~code:"S0059" ~span message :: !errors
  in
  (* Evaluates a constant integer expression over named constants. *)
  let rec evaluate environment visiting span = function
    | Integer { negative = false; digits; _ } -> int_of_string_opt digits
    | Integer { negative = true; digits; _ } -> Option.map (fun n -> -n) (int_of_string_opt digits)
    | Grouped (inner, _) -> evaluate environment visiting span inner
    | Unary_negate (inner, _) -> Option.map (fun n -> -n) (evaluate environment visiting span inner)
    | Name (name, _) when not (List.mem name visiting) -> (
        match List.assoc_opt name environment with
        | Some { binding_initializer = Some value; _ } ->
            evaluate environment (name :: visiting) span value
        | _ -> None)
    | Binary { left; operator; right; _ } -> (
        match
          (evaluate environment visiting span left, evaluate environment visiting span right)
        with
        | Some a, Some b -> (
            match operator with
            | Add -> Some (a + b)
            | Subtract -> Some (a - b)
            | Multiply -> Some (a * b)
            | Divide -> if b = 0 then None else Some (a / b)
            | Remainder -> if b = 0 then None else Some (a mod b)
            | _ -> None)
        | _ -> None)
    | _ -> None
  in
  let rec length_value environment = function
    | Length_integer literal -> evaluate environment [] literal.span (Integer literal)
    | Length_name (name, span) -> evaluate environment [] span (Name (name, span))
    | Length_binary (left, operator, right, span) ->
        Option.bind (length_value environment left) (fun a ->
            Option.bind (length_value environment right) (fun b ->
                evaluate environment [] span
                  (Binary
                     {
                       left = Integer { negative = false; digits = string_of_int a; span };
                       operator;
                       right = Integer { negative = false; digits = string_of_int b; span };
                       operator_span = span;
                       span;
                     })))
  in
  let length_span = function
    | Length_integer { span; _ } | Length_name (_, span) | Length_binary (_, _, _, span) -> span
  in
  let rec map_type environment = function
    | Array_pending (length, element) ->
        let element = map_type environment element in
        let span = length_span length in
        let value =
          match length_value environment length with
          | Some n when n >= 0 && n <= largest_length -> n
          | Some _ ->
              report span "an array length must be between 0 and 2147483647";
              0
          | None ->
              report span
                "an array length must be a constant integer expression built from literals and \
                 constants";
              0
        in
        Array (value, element)
    | Array (length, element) -> Array (length, map_type environment element)
    | Tuple elements -> Tuple (List.map (map_type environment) elements)
    | typ -> typ
  in
  (* Constants declared directly in a statement list are visible in all of it and below. *)
  let rec map_statements environment statements =
    let environment =
      List.fold_left
        (fun environment -> function
          | Define ({ binding_kind = Constant; _ } as declaration) ->
              (declaration.binding_name, declaration) :: environment
          | _ -> environment)
        environment statements
    in
    List.map (map_statement environment) statements
  and map_statement environment = function
    | Define declaration ->
        Define
          {
            declaration with
            binding_type = Option.map (map_type environment) declaration.binding_type;
            binding_initializer =
              Option.map (map_expression environment) declaration.binding_initializer;
          }
    | Define_pattern declaration ->
        Define_pattern
          {
            declaration with
            pattern_type = Option.map (map_type environment) declaration.pattern_type;
            pattern_initializer = map_expression environment declaration.pattern_initializer;
          }
    | Block (body, span) -> Block (map_statements environment body, span)
    | Return (value, span) -> Return (Option.map (map_expression environment) value, span)
    | Expression (value, span) -> Expression (map_expression environment value, span)
    | Assign assignment ->
        Assign
          {
            assignment with
            assignment_value = map_expression environment assignment.assignment_value;
          }
    | Assign_place assignment ->
        Assign_place
          {
            assignment with
            place = map_expression environment assignment.place;
            place_value = map_expression environment assignment.place_value;
          }
    | Assign_tuple assignment ->
        Assign_tuple
          { assignment with tuple_value = map_expression environment assignment.tuple_value }
    | Nested_function declaration -> Nested_function (map_function environment declaration)
    | Defer (body, span) -> Defer (List.map (map_statement environment) body, span)
    | If_statement conditional -> If_statement (map_conditional environment conditional)
    | Loop_statement loop -> Loop_statement (map_loop environment loop)
    | Break transfer ->
        Break
          {
            transfer with
            break_value = Option.map (map_expression environment) transfer.break_value;
          }
    | Continue _ as statement -> statement
  and map_conditional environment conditional =
    {
      conditional with
      conditional_branches =
        List.map
          (fun branch ->
            {
              branch with
              branch_condition = Option.map (map_expression environment) branch.branch_condition;
              branch_body = map_statements environment branch.branch_body;
              branch_result = Option.map (map_expression environment) branch.branch_result;
            })
          conditional.conditional_branches;
    }
  and map_loop environment loop =
    { loop with loop_body = map_statements environment loop.loop_body }
  and map_expression environment expression =
    let again = map_expression environment in
    match expression with
    | If_expression conditional -> If_expression (map_conditional environment conditional)
    | Loop_expression loop -> Loop_expression (map_loop environment loop)
    | Grouped (inner, span) -> Grouped (again inner, span)
    | Call (name, arguments, span) -> Call (name, List.map again arguments, span)
    | Enum_literal e ->
        Enum_literal
          {
            e with
            enum_payload =
              (match e.enum_payload with
              | Payload_none -> Payload_none
              | Payload_positional l -> Payload_positional (List.map again l)
              | Payload_named l -> Payload_named (List.map (fun (n, v, s) -> (n, again v, s)) l));
          }
    | Method_call m ->
        Method_call
          {
            m with
            method_receiver = again m.method_receiver;
            method_args = List.map again m.method_args;
            method_resolved = Option.map again m.method_resolved;
          }
    | Mut_argument (inner, span) -> Mut_argument (again inner, span)
    | Binary node -> Binary { node with left = again node.left; right = again node.right }
    | Unary_negate (inner, span) -> Unary_negate (again inner, span)
    | Unary (operator, inner, span) -> Unary (operator, again inner, span)
    | Convert (policy, inner, typ, span) ->
        Convert (policy, again inner, map_type environment typ, span)
    | Tuple_expression (elements, span) -> Tuple_expression (List.map again elements, span)
    | Tuple_access (inner, index, span) -> Tuple_access (again inner, index, span)
    | Array_expression (elements, span) -> Array_expression (List.map again elements, span)
    | Array_repeat (value, count, span) -> Array_repeat (again value, again count, span)
    | Index (array, position, span) -> Index (again array, again position, span)
    | Array_length (inner, span) -> Array_length (again inner, span)
    | Slice_expression s ->
        Slice_expression
          {
            s with
            base = again s.base;
            lower = Option.map again s.lower;
            upper = Option.map again s.upper;
          }
    | expression -> expression
  and map_function environment declaration =
    {
      declaration with
      parameters =
        List.map
          (fun (parameter : parameter) ->
            { parameter with typ = Option.map (map_type environment) parameter.typ })
          declaration.parameters;
      return_type = Option.map (map_type environment) declaration.return_type;
      body = map_statements environment declaration.body;
    }
  in
  let globals = List.map (fun declaration -> (declaration.binding_name, declaration)) constants in
  let constants =
    List.map
      (fun declaration ->
        { declaration with binding_type = Option.map (map_type globals) declaration.binding_type })
      constants
  in
  let program = List.map (map_function globals) program in
  (program, constants, List.rev !errors)
