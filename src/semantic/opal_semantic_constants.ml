open Opal_ast
open Opal_semantic_context

(* Compile-time constant support: folding, eligibility and global constant declarations. *)
let rec fold_integer_constant expr =
  let mk value span =
    Integer
      {
        negative = String.length value > 0 && value.[0] = '-';
        digits =
          (if String.length value > 0 && value.[0] = '-' then
             String.sub value 1 (String.length value - 1)
           else value);
        span;
      }
  in
  match expr with
  | Grouped (inner, span) -> (
      match fold_integer_constant inner with
      | Integer _ as value -> value
      | _ -> Grouped (inner, span))
  | Mut_argument (inner, span) -> Mut_argument (fold_integer_constant inner, span)
  | Tuple_expression (elements, span) ->
      Tuple_expression (List.map fold_integer_constant elements, span)
  | Tuple_access (inner, index, span) -> Tuple_access (fold_integer_constant inner, index, span)
  | Array_expression (elements, span) ->
      Array_expression (List.map fold_integer_constant elements, span)
  | Array_repeat (value, count, span) ->
      Array_repeat (fold_integer_constant value, fold_integer_constant count, span)
  | Index (array, position, span) ->
      Index (fold_integer_constant array, fold_integer_constant position, span)
  | Array_length (inner, span) -> Array_length (fold_integer_constant inner, span)
  | Slice_expression view ->
      Slice_expression
        {
          view with
          base = fold_integer_constant view.base;
          lower = Option.map fold_integer_constant view.lower;
          upper = Option.map fold_integer_constant view.upper;
        }
  | Unary_negate (Integer literal, _span) ->
      Integer { literal with negative = not literal.negative }
  | Binary node -> (
      match (fold_integer_constant node.left, fold_integer_constant node.right) with
      | Integer left, Integer right
        when node.operator = Add || node.operator = Subtract || node.operator = Multiply
             || node.operator = Divide || node.operator = Remainder -> (
          try
            let a = (left.negative, Opal_integer.literal_value left)
            and b = (right.negative, Opal_integer.literal_value right) in
            let negative, digits =
              match node.operator with
              | Add -> Opal_integer.signed_add a b
              | Subtract -> Opal_integer.signed_sub a b
              | Multiply -> Opal_integer.signed_multiply a b
              | Divide -> Opal_integer.signed_divide a b |> fst
              | Remainder -> Opal_integer.signed_divide a b |> snd
              | _ -> raise Exit
            in
            mk ((if negative && digits <> "0" then "-" else "") ^ digits) node.span
          with _ ->
            Binary
              {
                node with
                left = fold_integer_constant node.left;
                right = fold_integer_constant node.right;
              })
      | left, right -> Binary { node with left; right })
  | _ -> expr

let compile_time_argument (ctx : Opal_semantic_context.t) =
  let { resolve_signature; active_function; global_constants; _ } = ctx in
  let rec compile_time_argument environment = function
    | Integer _ | Float _ | Boolean _ | Character _ | Float_constant _ -> true
    | Format_string _ -> false
    | Method_call m -> compile_time_argument environment (method_expression m)
    | Is_expression _ | Match_expression _ -> false
    | Enum_literal e -> List.for_all (compile_time_argument environment) (enum_arguments e)
    | Mut_argument _ -> false
    | Tuple_expression (elements, _) -> List.for_all (compile_time_argument environment) elements
    | Tuple_access (inner, _, _) | Field_access (inner, _, _) | Array_length (inner, _) ->
        compile_time_argument environment inner
    | Struct_literal { literal_fields; _ } ->
        List.for_all (fun (_, value, _) -> compile_time_argument environment value) literal_fields
    | Array_expression (elements, _) -> List.for_all (compile_time_argument environment) elements
    | Array_repeat (value, count, _) ->
        compile_time_argument environment value && compile_time_argument environment count
    | Index (array, position, _) ->
        compile_time_argument environment array && compile_time_argument environment position
    | Slice_expression _ | View_expression _ | Deref _ | Move_expression _ -> false
    | Name (name, _) -> (
        match Hashtbl.find_opt environment name with
        | Some binding ->
            binding.local_kind = Constant
            || (binding.local_kind = Immutable && binding.constant_value <> None)
        | None -> Hashtbl.mem global_constants name)
    | Grouped (inner, _) | Unary_negate (inner, _) | Unary (_, inner, _) ->
        compile_time_argument environment inner
    | Binary node ->
        compile_time_argument environment node.left && compile_time_argument environment node.right
    | Convert (_, operand, _, _) -> compile_time_argument environment operand
    | If_expression conditional ->
        List.for_all
          (fun branch ->
            Option.fold ~none:true ~some:(compile_time_argument environment) branch.branch_condition
            && Option.fold ~none:true ~some:(compile_time_argument environment) branch.branch_result)
          conditional.conditional_branches
    | Loop_expression loop ->
        (match loop.loop_kind with Infinite_loop -> true | _ -> false)
        && List.for_all (compile_time_statement environment) loop.loop_body
    | Call (name, args, _) -> (
        match !active_function with
        | Some caller -> (
            match resolve_signature caller name with
            | Some target ->
                target.declaration.permission = Pure
                && List.for_all (compile_time_argument environment) args
            | None -> false)
        | None -> false)
  and compile_time_statement environment = function
    | Nested_function _ -> true
    | Return (value, _) -> Option.fold ~none:true ~some:(compile_time_argument environment) value
    | Block (body, _) -> List.for_all (compile_time_statement environment) body
    | Defer _ -> false
    | Define declaration ->
        Option.fold ~none:true
          ~some:(compile_time_argument environment)
          declaration.binding_initializer
    | Assign assignment -> compile_time_argument environment assignment.assignment_value
    | Define_pattern declaration ->
        compile_time_argument environment declaration.pattern_initializer
    | Assign_place assignment -> compile_time_argument environment assignment.place_value
    | Assign_tuple assignment -> compile_time_argument environment assignment.tuple_value
    | If_statement conditional ->
        List.for_all
          (fun branch ->
            Option.fold ~none:true ~some:(compile_time_argument environment) branch.branch_condition
            && List.for_all (compile_time_statement environment) branch.branch_body
            && Option.fold ~none:true ~some:(compile_time_argument environment) branch.branch_result)
          conditional.conditional_branches
    | Loop_statement loop ->
        (match loop.loop_kind with Infinite_loop -> true | _ -> false)
        && List.for_all (compile_time_statement environment) loop.loop_body
    | Break value ->
        Option.fold ~none:true ~some:(compile_time_argument environment) value.break_value
    | Continue _ | Expression _ -> false
  in
  compile_time_argument

let expand_known_constants (ctx : Opal_semantic_context.t) =
  let { global_constants; _ } = ctx in
  let expand_known_constants environment expr =
    let rec aux seen = function
      | Name (name, _) as expr -> (
          let binding =
            match Hashtbl.find_opt environment name with
            | Some local when local.local_kind = Constant -> Some local
            | _ -> Hashtbl.find_opt global_constants name
          in
          match binding with
          | Some ({ constant_value = Some value; _ } as local) when not (List.memq local seen) ->
              aux (local :: seen) value
          | _ -> expr)
      | Grouped (value, span) -> Grouped (aux seen value, span)
      | Mut_argument (value, span) -> Mut_argument (aux seen value, span)
      | Tuple_expression (elements, span) -> Tuple_expression (List.map (aux seen) elements, span)
      | Tuple_access (value, index, span) -> Tuple_access (aux seen value, index, span)
      | Array_expression (elements, span) -> Array_expression (List.map (aux seen) elements, span)
      | Array_repeat (value, count, span) -> Array_repeat (aux seen value, aux seen count, span)
      | Index (array, position, span) -> Index (aux seen array, aux seen position, span)
      | Array_length (value, span) -> Array_length (aux seen value, span)
      | Slice_expression view ->
          Slice_expression
            {
              view with
              base = aux seen view.base;
              lower = Option.map (aux seen) view.lower;
              upper = Option.map (aux seen) view.upper;
            }
      | Convert (policy, value, typ, span) -> Convert (policy, aux seen value, typ, span)
      | Unary_negate (value, span) -> Unary_negate (aux seen value, span)
      | Unary (op, value, span) -> Unary (op, aux seen value, span)
      | Binary node -> Binary { node with left = aux seen node.left; right = aux seen node.right }
      | Call (name, args, span) -> Call (name, List.map (aux seen) args, span)
      | Enum_literal e ->
          Enum_literal
            {
              e with
              enum_payload =
                (match e.enum_payload with
                | Payload_none -> Payload_none
                | Payload_positional l -> Payload_positional (List.map (aux seen) l)
                | Payload_named l ->
                    Payload_named (List.map (fun (n, v, s) -> (n, (aux seen) v, s)) l));
            }
      | Method_call m ->
          Method_call
            {
              m with
              method_receiver = (aux seen) m.method_receiver;
              method_args = List.map (aux seen) m.method_args;
              method_resolved = Option.map (aux seen) m.method_resolved;
            }
      | Loop_expression loop ->
          Loop_expression
            {
              loop with
              loop_body = List.map (fun statement -> aux_statement seen statement) loop.loop_body;
            }
      | expr -> expr
    and aux_statement seen = function
      | (Nested_function _ | Defer _) as statement -> statement
      | Return (value, span) -> Return (Option.map (aux seen) value, span)
      | Expression (value, span) -> Expression (aux seen value, span)
      | Block (body, span) -> Block (List.map (aux_statement seen) body, span)
      | Define declaration ->
          Define
            {
              declaration with
              binding_initializer = Option.map (aux seen) declaration.binding_initializer;
            }
      | Assign assignment ->
          Assign { assignment with assignment_value = aux seen assignment.assignment_value }
      | Define_pattern declaration ->
          Define_pattern
            { declaration with pattern_initializer = aux seen declaration.pattern_initializer }
      | Assign_place assignment ->
          Assign_place { assignment with place_value = aux seen assignment.place_value }
      | Assign_tuple assignment ->
          Assign_tuple { assignment with tuple_value = aux seen assignment.tuple_value }
      | If_statement conditional ->
          If_statement
            {
              conditional with
              conditional_branches =
                List.map
                  (fun branch ->
                    {
                      branch with
                      branch_condition = Option.map (aux seen) branch.branch_condition;
                      branch_body = List.map (aux_statement seen) branch.branch_body;
                      branch_result = Option.map (aux seen) branch.branch_result;
                    })
                  conditional.conditional_branches;
            }
      | Loop_statement nested ->
          Loop_statement { nested with loop_body = List.map (aux_statement seen) nested.loop_body }
      | Break transfer ->
          Break { transfer with break_value = Option.map (aux seen) transfer.break_value }
      | Continue _ as statement -> statement
    in
    aux [] expr
  in
  expand_known_constants

let declare_globals (ctx : Opal_semantic_context.t) =
  let { constants; program; report; warn; fresh; all_locals; fresh_local_id; global_constants; _ } =
    ctx
  in
  let fold_integer_constant = fold_integer_constant in
  List.iter
    (fun declaration ->
      if
        Hashtbl.mem global_constants declaration.binding_name
        || List.exists (fun fn -> fn.parent_path = [] && fn.name = declaration.binding_name) program
      then
        report ~code:"V0012" ~span:declaration.binding_name_span
          (Printf.sprintf "duplicate name '%s' in module scope" declaration.binding_name)
      else
        let name = declaration.binding_name in
        let rec doubled i =
          i + 1 < String.length name && ((name.[i] = '_' && name.[i + 1] = '_') || doubled (i + 1))
        in
        if
          String.exists (fun c -> c >= 'a' && c <= 'z') name
          || (String.length name > 0 && (name.[0] = '_' || name.[String.length name - 1] = '_'))
          || doubled 0
        then
          warn ~span:declaration.binding_name_span
            (Printf.sprintf
               "constant name '%s' does not follow the GEMlang SCREAMING_SNAKE_CASE standard" name);
        let typ =
          match declaration.binding_type with
          | Some typ -> Opal_types.Primitive typ
          | None -> Opal_types.Variable (fresh ())
        in
        let binding =
          {
            local_id = fresh_local_id ();
            local_name = declaration.binding_name;
            local_kind = Constant;
            local_type = typ;
            initialized = true;
            assigned = false;
            used = false;
            local_span = declaration.binding_name_span;
            is_parameter = false;
            constant_value = Option.map fold_integer_constant declaration.binding_initializer;
            constant_state = 0;
          }
        in
        all_locals := binding :: !all_locals;
        Hashtbl.add global_constants declaration.binding_name binding)
    constants;
  ()
