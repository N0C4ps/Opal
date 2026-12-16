(* Builds the typed AST once every type has been resolved. *)
open Opal_ast
open Opal_semantic_context

(* Every type that leaves this module is structural: a struct is the tuple of its fields and an
   alias is its target, so the passes after the semantic phase never see [Named]. *)
module Opal_types = struct
  include Opal_types

  let resolve_nominal = resolve
  let resolve term = Option.map Opal_nominal.expand (resolve term)
end

let build (ctx : Opal_semantic_context.t) : Opal_ast.typed_program =
  let {
    pointer_bits;
    infos;
    expression_types;
    resolved_calls;
    reachable_conditional_branches;
    local_references;
    constant_references;
    debug_print_calls;
    all_locals;
    assignment_targets;
    loop_metadata;
    jump_target_ids;
    is_results;
    is_aliases;
    _;
  } =
    ctx
  in
  let fold_constant = Opal_constant_fold.make ~pointer_bits in
  let local_index = Hashtbl.create 64 in
  List.iter
    (fun local ->
      let key = (local.local_name, local.local_span, local.is_parameter) in
      if not (Hashtbl.mem local_index key) then Hashtbl.add local_index key local)
    !all_locals;
  let resolve variable =
    Option.value ~default:(Signed 32) (Opal_types.resolve (Opal_types.Variable variable))
  in
  let resolved_type term = Option.value ~default:(Signed 32) (Opal_types.resolve term) in
  let place_path = Opal_semantic_syntax.place_path in
  let type_of_place place =
    match Expression_table.find_opt expression_types place with
    | Some term -> resolved_type term
    | None -> Signed 32
  in
  (* [base.i.j...] with the type of every step taken from the tuple type of [base]. *)
  let element_chain base base_type path span =
    fst
      (List.fold_left
         (fun (current, current_type) index ->
           let element_type =
             match current_type with Tuple elements -> List.nth elements index | other -> other
           in
           (Typed_tuple_element (current, index, element_type, span), element_type))
         (base, base_type) path)
  in
  (* The struct a place expression has (aliases followed), with its fields. *)
  let struct_fields_of expression =
    match Expression_table.find_opt expression_types expression with
    | Some term -> (
        let nominal = Opal_types.resolve_nominal term in
        (* A view reads the fields of what it views. *)
        let nominal =
          match nominal with Some (View (_, target)) -> Some target | other -> other
        in
        match Option.map Opal_nominal.unalias nominal with
        | Some (Named name) ->
            Option.map (fun fields -> (name, fields)) (Opal_nominal.find_struct name)
        | _ -> None)
    | None -> None
  in
  let is_view_expression expression =
    match Expression_table.find_opt expression_types expression with
    | Some term -> (
        match Opal_types.resolve term with
        | Some (View (_, target)) -> Some (Opal_nominal.expand target)
        | _ -> None)
    | None -> None
  in
  (* True while the condition of a branch is translated: the names an [is] binds still read the
     tested value there, because their definitions come with the branch body. *)
  let in_condition = ref false in
  let rec typed_expression expr =
    let typ =
      match Expression_table.find_opt expression_types expr with
      | Some term -> Option.value ~default:(Signed 32) (Opal_types.resolve term)
      | None -> Signed 32
    in
    match expr with
    | Integer literal -> Typed_integer (literal, typ)
    | Float literal -> Typed_float (literal, typ)
    | Boolean (value, span) -> Typed_boolean (value, span)
    | Character (scalar, span) -> Typed_character (scalar, span)
    | Format_string (raw, span) ->
        Typed_string (Result.value (Opal_string_literal.decode raw) ~default:"", span)
    | Unary_negate (operand, span) -> (
        match operand with
        | Integer literal -> Typed_integer ({ literal with negative = not literal.negative }, typ)
        | _ ->
            let typed_operand =
              match operand with
              | Float literal -> Typed_float (literal, typ)
              | _ -> typed_expression operand
            in
            Typed_unary_negate (typed_operand, typ, span))
    | Unary (operator, operand, span) -> Typed_unary (operator, typed_expression operand, typ, span)
    | Binary node ->
        Typed_binary
          (typed_expression node.left, node.operator, typed_expression node.right, typ, node.span)
    | Convert (policy, operand, target, span) ->
        Typed_convert (policy, typed_expression operand, target, span)
    | If_expression conditional -> (
        match Conditional_table.find_opt reachable_conditional_branches conditional with
        | Some [ { branch_body = []; branch_result = Some value; branch_condition = None; _ } ] ->
            fold_constant (typed_expression value)
        | _ -> Typed_if_expression (typed_conditional conditional typ true))
    | Loop_expression loop -> Typed_loop_expression (typed_loop loop)
    | Grouped (operand, _) -> typed_expression operand
    | Mut_argument (operand, _) -> typed_expression operand
    | Tuple_expression (elements, span) ->
        Typed_tuple (List.map typed_expression elements, typ, span)
    | Method_call m -> typed_expression (method_expression m)
    | Match_expression m -> typed_expression (match_form m)
    | Is_expression i -> (
        match Expression_table.find_opt is_results expr with
        | None -> invalid_arg "an 'is' test reached the typed AST unresolved"
        | Some result ->
            let operand = match i.is_operand with Mut_argument (x, _) -> x | x -> x in
            let underlying, variants =
              match Opal_nominal.find_enum result.is_enum with
              | Some found -> found
              | None -> (None, [])
            in
            let tag_type = Opal_nominal.expand (Opal_nominal.enum_tag_type underlying variants) in
            let operand_value =
              if result.is_deref then
                Typed_deref
                  (typed_expression operand, Opal_nominal.expand (Named result.is_enum), i.is_span)
              else typed_expression operand
            in
            let tag =
              if Opal_nominal.enum_is_simple variants then operand_value
              else Typed_tuple_element (operand_value, 0, tag_type, i.is_span)
            in
            let discriminant =
              List.nth (Opal_nominal.enum_discriminants variants) result.is_variant
            in
            Typed_binary
              ( tag,
                Equal,
                Typed_integer
                  ( {
                      negative = discriminant < 0;
                      digits = string_of_int (abs discriminant);
                      span = i.is_span;
                    },
                    tag_type ),
                Bool,
                i.is_span ))
    | Enum_literal e -> (
        let named =
          match e.enum_type with
          | Some name -> (
              match Opal_nominal.unalias (Named name) with Named n -> Some n | _ -> None)
          | None -> (
              match Expression_table.find_opt expression_types expr with
              | Some term -> (
                  match Option.map Opal_nominal.unalias (Opal_types.resolve_nominal term) with
                  | Some (Named name) -> Some name
                  | _ -> None)
              | None -> None)
        in
        match Option.bind named Opal_nominal.find_enum with
        | None -> invalid_arg "an enum literal reached the typed AST without an enum type"
        | Some (underlying, variants) ->
            let index =
              let rec go i = function
                | [] -> 0
                | (v : Opal_nominal.variant) :: rest ->
                    if v.variant_name = e.enum_variant then i else go (i + 1) rest
              in
              go 0 variants
            in
            let variant = List.nth variants index in
            let discriminant = List.nth (Opal_nominal.enum_discriminants variants) index in
            let tag_type = Opal_nominal.enum_tag_type underlying variants in
            let tag =
              Typed_integer
                ( {
                    negative = discriminant < 0;
                    digits = string_of_int (abs discriminant);
                    span = e.enum_span;
                  },
                  Opal_nominal.expand tag_type )
            in
            if Opal_nominal.enum_is_simple variants then tag
            else
              let values = Array.make (List.length variant.variant_fields) None in
              (match e.enum_payload with
              | Payload_none -> ()
              | Payload_positional list ->
                  List.iteri (fun i value -> values.(i) <- Some (typed_expression value)) list
              | Payload_named list ->
                  List.iter
                    (fun (field, value, _) ->
                      match Opal_nominal.field_index variant.variant_fields field with
                      | Some (i, _) -> values.(i) <- Some (typed_expression value)
                      | None -> ())
                    list);
              let field_value (v_index, (v : Opal_nominal.variant)) =
                List.mapi
                  (fun i (f : Opal_nominal.field) ->
                    match if v_index = index then values.(i) else None with
                    | Some value -> value
                    | None -> Typed_zero (Opal_nominal.expand f.field_type, e.enum_span))
                  v.variant_fields
              in
              Typed_tuple
                ( tag :: List.concat_map field_value (List.mapi (fun i v -> (i, v)) variants),
                  typ,
                  e.enum_span ))
    | Field_access (inner, field, span) ->
        let index =
          match struct_fields_of inner with
          | Some (name, fields) -> (
              match Opal_nominal.field_index fields field with
              | Some (i, _) -> Opal_nominal.physical_index name i
              | None -> 0)
          | None -> 0
        in
        let base = typed_expression inner in
        let base =
          match is_view_expression inner with
          | Some target -> Typed_deref (base, target, span)
          | None -> base
        in
        Typed_tuple_element (base, index, typ, span)
    | Struct_literal literal -> (
        let named =
          match literal.literal_type with
          | Some name -> Some name
          | None -> (
              match Expression_table.find_opt expression_types expr with
              | Some term -> (
                  match Option.map Opal_nominal.unalias (Opal_types.resolve_nominal term) with
                  | Some (Named name) -> Some name
                  | _ -> None)
              | None -> None)
        in
        match named with
        | Some name ->
            let fields = Option.value ~default:[] (Opal_nominal.find_struct name) in
            let values =
              List.map
                (fun (f : Opal_nominal.field) ->
                  match
                    List.find_opt (fun (n, _, _) -> n = f.field_name) literal.literal_fields
                  with
                  | Some (_, value, _) -> typed_expression value
                  | None -> (
                      match f.field_default with
                      | Some default -> typed_expression default
                      | None -> invalid_arg "struct literal without a value for a field"))
                fields
            in
            let order = Opal_nominal.physical_order name in
            if order = List.init (List.length order) Fun.id then
              Typed_tuple (values, typ, literal.literal_span)
            else
              (* Evaluated in the declared order, stored in the physical one. *)
              let physical = List.map (fun declared -> List.nth values declared) order in
              Typed_struct
                ( physical,
                  List.init (List.length order) (fun declared ->
                      Opal_nominal.physical_index name declared),
                  typ,
                  literal.literal_span )
        | None -> invalid_arg "an inferred struct literal reached the typed AST")
    | Tuple_access (inner, index, span) ->
        Typed_tuple_element (typed_expression inner, index, typ, span)
    | Array_expression (elements, span) ->
        Typed_array (List.map typed_expression elements, typ, span)
    | Array_repeat (value, _, span) ->
        let count = match typ with Array (length, _) -> length | _ -> 0 in
        Typed_array_repeat (typed_expression value, count, typ, span)
    | Index (array, position, span)
      when match Expression_table.find_opt expression_types array with
           | Some term -> Opal_types.resolve term = Some Str
           | None -> false ->
        (* The hidden element read of [for c in s]: the character that starts at [position]. *)
        Typed_call
          ( "opal.str.char_at",
            [
              { typed_argument_mutable = false; typed_argument_value = typed_expression array };
              { typed_argument_mutable = false; typed_argument_value = typed_expression position };
            ],
            Char,
            span )
    | Index (array, position, span) ->
        Typed_index (typed_expression array, typed_expression position, typ, span)
    | Slice_expression s ->
        Typed_slice
          {
            slice_base = typed_expression s.base;
            slice_lower = Option.map typed_expression s.lower;
            slice_upper = Option.map typed_expression s.upper;
            slice_inclusive = s.inclusive;
            slice_type = typ;
            slice_span = s.span;
          }
    | View_expression v ->
        Typed_view
          { view_operand = typed_expression v.operand; view_type = typ; view_span = v.span }
    | Deref (inner, span) -> Typed_deref (typed_expression inner, Opal_nominal.expand typ, span)
    | Move_expression (inner, span) -> Typed_move (typed_expression inner, span)
    | Array_length (inner, span)
      when match Expression_table.find_opt expression_types inner with
           | Some term -> (
               match Opal_types.resolve term with Some (Slice _ | Str) -> true | _ -> false)
           | None -> false ->
        Typed_slice_length (typed_expression inner, span)
    | Array_length (inner, span) ->
        let length =
          match Expression_table.find_opt expression_types inner with
          | Some term -> ( match Opal_types.resolve term with Some (Array (n, _)) -> n | _ -> 0)
          | None -> 0
        in
        Typed_array_length (typed_expression inner, length, span)
    | Name (name, span) -> (
        match Expression_table.find_opt constant_references expr with
        | Some value -> fold_constant (typed_expression value)
        | None -> (
            match Expression_table.find_opt local_references expr with
            | Some local
              when match Hashtbl.find_opt is_aliases local.local_id with
                   | Some _ -> !in_condition || local.local_kind = Mutable
                   | None -> false ->
                typed_expression (Hashtbl.find is_aliases local.local_id).alias_expr
            | Some local when local.is_parameter && local.local_kind <> Mutable ->
                Typed_parameter (name, typ, span)
            | Some local when local.is_parameter -> Typed_local (local.local_id, name, typ, span)
            | Some local -> Typed_local (local.local_id, name, typ, span)
            | None -> Typed_parameter (name, typ, span)))
    | Call ("debug_print", _args, span) -> (
        match Expression_table.find_opt debug_print_calls expr with
        | Some (template, args, _pieces) ->
            Typed_debug_print (template, List.map typed_expression args, span)
        | None -> Typed_debug_print ("", [], span))
    | Call ("debug_read_i32", [], span) -> Typed_debug_read_i32 span
    | Call ("debug_read_i32", _, span) -> Typed_debug_read_i32 span
    | Call (name, args, span) -> (
        match Expression_table.find_opt constant_references expr with
        | Some value -> fold_constant (typed_expression value)
        | None ->
            let callee =
              Option.value ~default:name (Expression_table.find_opt resolved_calls expr)
            in
            Typed_call
              ( callee,
                List.map
                  (function
                    | Mut_argument (value, _) ->
                        {
                          typed_argument_mutable = true;
                          typed_argument_value = typed_expression value;
                        }
                    | value ->
                        {
                          typed_argument_mutable = false;
                          typed_argument_value = typed_expression value;
                        })
                  args,
                typ,
                span ))
    | Float_constant (typ, name, span) -> Typed_float_constant (typ, name, span)
  and typed_conditional conditional typ is_expression =
    let branches =
      Option.value ~default:conditional.conditional_branches
        (Conditional_table.find_opt reachable_conditional_branches conditional)
    in
    let rec is_tests e =
      match e with
      | Is_expression _ -> [ e ]
      | Binary { left; operator = Logical_and; right; _ } -> is_tests left @ is_tests right
      | Grouped (inner, _) -> is_tests inner
      | _ -> []
    in
    let last = List.length branches - 1 in
    {
      typed_conditional_branches =
        List.mapi
          (fun index branch ->
            let total_last = conditional.conditional_total && index = last in
            let condition =
              if total_last then None
              else
                Option.map
                  (fun c ->
                    in_condition := true;
                    let typed =
                      Fun.protect
                        ~finally:(fun () -> in_condition := false)
                        (fun () -> typed_expression c)
                    in
                    typed)
                  branch.branch_condition
            in
            (* The names the tests of this branch bind, defined where its body starts. *)
            let definitions =
              List.concat_map
                (fun test ->
                  match Expression_table.find_opt is_results test with
                  | None -> []
                  | Some result ->
                      List.filter_map
                        (fun ((binding : local_info), _) ->
                          match Hashtbl.find_opt is_aliases binding.local_id with
                          | Some alias when binding.local_kind <> Mutable ->
                              Some
                                (Typed_define
                                   {
                                     local_id = binding.local_id;
                                     local_name = binding.local_name;
                                     local_kind = Immutable;
                                     local_type = resolved_type binding.local_type;
                                     local_initializer = Some (typed_expression alias.alias_expr);
                                     local_span = binding.local_span;
                                   })
                          | _ -> None)
                        result.is_bound)
                (match branch.branch_condition with Some c -> is_tests c | None -> [])
            in
            {
              typed_branch_condition = condition;
              typed_branch_body = definitions @ typed_statements branch.branch_body;
              typed_branch_result = Option.map typed_expression branch.branch_result;
              typed_branch_span = branch.branch_span;
            })
          branches;
      typed_conditional_type = typ;
      typed_conditional_is_expression = is_expression;
      typed_conditional_span = conditional.conditional_span;
    }
  and typed_loop loop =
    let metadata =
      Option.value
        ~default:
          {
            semantic_loop_id = -1;
            semantic_item = None;
            semantic_kind = loop.loop_kind;
            semantic_type = Opal_types.Primitive (Signed 32);
            semantic_step = None;
            semantic_cannot_fallthrough = false;
            semantic_is_expression = false;
          }
        (Loop_table.find_opt loop_metadata loop)
    in
    let typed_kind =
      match metadata.semantic_kind with
      | Infinite_loop -> Typed_infinite_loop
      | While_loop condition -> Typed_while_loop (typed_expression condition)
      | For_loop range ->
          let item = metadata.semantic_item in
          let item_id = Option.fold ~none:(-1) ~some:(fun binding -> binding.local_id) item in
          let item_type =
            Option.fold ~none:(Signed 32)
              ~some:(fun binding ->
                Option.value ~default:(Signed 32) (Opal_types.resolve binding.local_type))
              item
          in
          let step =
            Option.value
              ~default:(Integer { negative = false; digits = "1"; span = loop.loop_span })
              metadata.semantic_step
          in
          Typed_for_loop
            {
              typed_item_name = range.item_name;
              typed_item_id = item_id;
              typed_item_type = item_type;
              typed_start_value = typed_expression range.start_value;
              typed_inclusive = range.inclusive;
              typed_end_value = typed_expression range.end_value;
              typed_step_value = typed_expression step;
            }
    in
    {
      typed_loop_id = metadata.semantic_loop_id;
      typed_loop_label = loop.loop_label;
      typed_loop_kind = typed_kind;
      typed_loop_body =
        (let body = typed_statements loop.loop_body in
         match (loop.loop_kind, typed_kind) with
         | ( For_loop { item_name = "_index"; end_value = Array_length (inner, _); item_span; _ },
             Typed_for_loop { typed_item_id; typed_item_type; _ } )
           when match Expression_table.find_opt expression_types inner with
                | Some term -> Opal_types.resolve term = Some Str
                | None -> false ->
             (* Only the first byte of each character runs the body. *)
             let guard =
               Typed_call
                 ( "opal.str.boundary",
                   [
                     {
                       typed_argument_mutable = false;
                       typed_argument_value = typed_expression inner;
                     };
                     {
                       typed_argument_mutable = false;
                       typed_argument_value =
                         Typed_local (typed_item_id, "_index", typed_item_type, item_span);
                     };
                   ],
                   Bool,
                   item_span )
             in
             [
               Typed_if_statement
                 {
                   typed_conditional_branches =
                     [
                       {
                         typed_branch_condition = Some guard;
                         typed_branch_body = body;
                         typed_branch_result = None;
                         typed_branch_span = loop.loop_span;
                       };
                     ];
                   typed_conditional_type = Void;
                   typed_conditional_is_expression = false;
                   typed_conditional_span = loop.loop_span;
                 };
             ]
         | _ -> body);
      typed_loop_span = loop.loop_span;
      typed_loop_is_expression = metadata.semantic_is_expression;
      typed_loop_result_type =
        Option.value ~default:Void (Opal_types.resolve metadata.semantic_type);
    }
  and typed_steps ?root steps =
    (* [current] is the nominal type the next step starts from, when it is known. *)
    let current = ref (Option.map Opal_nominal.unalias root) in
    List.concat_map
      (function
        | Step_field index ->
            (current :=
               match !current with
               | Some (Tuple elements) when index < List.length elements ->
                   Some (Opal_nominal.unalias (List.nth elements index))
               | _ -> None);
            [ Typed_field index ]
        | Step_name field -> (
            let implicit_deref =
              match !current with
              | Some (View (_, target)) ->
                  current := Some (Opal_nominal.unalias target);
                  [ Typed_deref_step ]
              | _ -> []
            in
            let found =
              match !current with
              | Some (Named name) ->
                  Option.bind (Opal_nominal.find_struct name) (fun fields ->
                      Option.map
                        (fun (index, typ) -> (Opal_nominal.physical_index name index, typ))
                        (Opal_nominal.field_index fields field))
              | _ -> None
            in
            match found with
            | Some (index, typ) ->
                current := Some (Opal_nominal.unalias typ);
                implicit_deref @ [ Typed_field index ]
            | None ->
                current := None;
                implicit_deref @ [ Typed_field 0 ])
        | Step_index position ->
            (current :=
               match !current with
               | Some (Array (_, element) | Slice (_, element)) ->
                   Some (Opal_nominal.unalias element)
               | _ -> None);
            [ Typed_element (typed_expression position) ]
        | Step_deref ->
            (current :=
               match !current with
               | Some (View (_, target)) -> Some (Opal_nominal.unalias target)
               | _ -> None);
            [ Typed_deref_step ])
      steps
  and typed_statements statements =
    List.concat_map
      (function
        | Nested_function _ -> []
        | Defer (body, span) ->
            Opal_semantic_defer.seen := true;
            [ Typed_defer (typed_statements body, span) ]
        | Return (value, span) -> [ Typed_return (Option.map typed_expression value, span) ]
        | Expression (Match_expression ({ match_is_statement = true; _ } as m), _) ->
            typed_statements m.match_statements
        | Expression (value, span) -> [ Typed_expression (typed_expression value, span) ]
        | Block (body, span) -> [ Typed_block (typed_statements body, span) ]
        | Define d ->
            let binding = Hashtbl.find local_index (d.binding_name, d.binding_name_span, false) in
            if binding.local_kind = Constant then []
            else
              [
                Typed_define
                  {
                    local_id = binding.local_id;
                    local_name = binding.local_name;
                    local_kind = binding.local_kind;
                    local_type =
                      Option.value ~default:(Signed 32) (Opal_types.resolve binding.local_type);
                    local_initializer = Option.map typed_expression d.binding_initializer;
                    local_span = d.binding_span;
                  };
              ]
        | If_statement conditional -> (
            (* Every branch was proven unreachable: nothing remains to execute. *)
            match Conditional_table.find_opt reachable_conditional_branches conditional with
            | Some [] -> []
            | _ -> [ Typed_if_statement (typed_conditional conditional Void false) ])
        | Loop_statement loop -> [ Typed_loop_statement (typed_loop loop) ]
        | Break transfer ->
            [
              Typed_break
                {
                  typed_break_target =
                    Option.value ~default:(-1)
                      (Hashtbl.find_opt jump_target_ids transfer.break_span.start_pos.offset);
                  typed_break_value = Option.map typed_expression transfer.break_value;
                  typed_break_span = transfer.break_span;
                };
            ]
        | Continue transfer ->
            [
              Typed_continue
                {
                  typed_continue_target =
                    Option.value ~default:(-1)
                      (Hashtbl.find_opt jump_target_ids transfer.continue_span.start_pos.offset);
                  typed_continue_span = transfer.continue_span;
                };
            ]
        | Define_pattern d ->
            let temporary = Hashtbl.find local_index ("_tuple", d.pattern_span, false) in
            let temporary_type = resolved_type temporary.local_type in
            let rec bindings pattern path nominal =
              match pattern with
              | Pattern_discard _ -> []
              | Pattern_name (name, span) -> (
                  match Hashtbl.find_opt local_index (name, span, false) with
                  | None -> []
                  | Some binding ->
                      [
                        Typed_define
                          {
                            local_id = binding.local_id;
                            local_name = binding.local_name;
                            local_kind = binding.local_kind;
                            local_type = resolved_type binding.local_type;
                            local_initializer =
                              Some
                                (element_chain
                                   (Typed_local
                                      (temporary.local_id, "_tuple", temporary_type, d.pattern_span))
                                   temporary_type path d.pattern_span);
                            local_span = span;
                          };
                      ])
              | Pattern_tuple (parts, _) ->
                  let element_nominal index =
                    match nominal with
                    | Some (Tuple elements) when index < List.length elements ->
                        Some (Opal_nominal.unalias (List.nth elements index))
                    | _ -> None
                  in
                  List.concat
                    (List.mapi
                       (fun index part -> bindings part (path @ [ index ]) (element_nominal index))
                       parts)
              | Pattern_struct (fields, _, _) ->
                  let struct_name = match nominal with Some (Named name) -> name | _ -> "" in
                  let decls =
                    match nominal with
                    | Some (Named name) -> Option.value ~default:[] (Opal_nominal.find_struct name)
                    | _ -> []
                  in
                  List.concat_map
                    (fun (field, part, _) ->
                      match Opal_nominal.field_index decls field with
                      | Some (index, typ) ->
                          bindings part
                            (path @ [ Opal_nominal.physical_index struct_name index ])
                            (Some (Opal_nominal.unalias typ))
                      | None -> [])
                    fields
            in
            Typed_define
              {
                local_id = temporary.local_id;
                local_name = "_tuple";
                local_kind = Immutable;
                local_type = temporary_type;
                local_initializer = Some (typed_expression d.pattern_initializer);
                local_span = d.pattern_span;
              }
            :: bindings d.pattern []
                 (Option.map Opal_nominal.unalias (Opal_types.resolve_nominal temporary.local_type))
        | Assign_place a -> (
            match place_path a.place with
            | None -> []
            | Some (name, name_span, path) ->
                let binding_id, binding_name =
                  match Hashtbl.find_opt assignment_targets name_span.start_pos.offset with
                  | Some binding -> (binding.local_id, binding.local_name)
                  | None -> (-1, name)
                in
                [
                  Typed_assign
                    {
                      target_id = binding_id;
                      target_name = binding_name;
                      target_operator = a.place_operator;
                      target_value = typed_expression a.place_value;
                      target_type = type_of_place a.place;
                      target_span = a.place_span;
                      target_path =
                        typed_steps
                          ?root:
                            (Option.bind
                               (Hashtbl.find_opt assignment_targets name_span.start_pos.offset)
                               (fun binding -> Opal_types.resolve_nominal binding.local_type))
                          path;
                    };
                ])
        | Assign_tuple a ->
            let temporary = Hashtbl.find local_index ("_tuple", a.tuple_span, false) in
            let temporary_type = resolved_type temporary.local_type in
            let rec writes target path =
              match target with
              | Target_discard _ -> []
              | Target_tuple (parts, _) ->
                  List.concat (List.mapi (fun index part -> writes part (path @ [ index ])) parts)
              | Target_place place -> (
                  match place_path place with
                  | None -> []
                  | Some (name, name_span, place_indices) -> (
                      match Hashtbl.find_opt assignment_targets name_span.start_pos.offset with
                      | None -> []
                      | Some binding ->
                          [
                            Typed_assign
                              {
                                target_id = binding.local_id;
                                target_name = name;
                                target_operator = Opal_ast.Set;
                                target_value =
                                  element_chain
                                    (Typed_local
                                       (temporary.local_id, "_tuple", temporary_type, a.tuple_span))
                                    temporary_type path a.tuple_span;
                                target_type = type_of_place place;
                                target_span = a.tuple_span;
                                target_path = typed_steps place_indices;
                              };
                          ]))
            in
            Typed_define
              {
                local_id = temporary.local_id;
                local_name = "_tuple";
                local_kind = Immutable;
                local_type = temporary_type;
                local_initializer = Some (typed_expression a.tuple_value);
                local_span = a.tuple_span;
              }
            :: writes a.tuple_targets []
        | Assign a ->
            let binding =
              Option.value
                ~default:
                  {
                    local_id = -1;
                    local_name = a.assignment_name;
                    local_kind = Mutable;
                    local_type = Opal_types.Primitive (Signed 32);
                    initialized = true;
                    assigned = false;
                    used = true;
                    local_span = a.assignment_name_span;
                    is_parameter = false;
                    constant_value = None;
                    constant_state = 0;
                  }
                (Hashtbl.find_opt assignment_targets a.assignment_span.start_pos.offset)
            in
            let op =
              match a.assignment_operator with
              | Set -> Opal_ast.Set
              | Add_assign -> Add_assign
              | Subtract_assign -> Subtract_assign
              | Multiply_assign -> Multiply_assign
              | Divide_assign -> Divide_assign
              | Remainder_assign -> Remainder_assign
              | Bitwise_and_assign -> Bitwise_and_assign
              | Bitwise_or_assign -> Bitwise_or_assign
              | Bitwise_xor_assign -> Bitwise_xor_assign
              | Shift_left_assign -> Shift_left_assign
              | Shift_right_assign -> Shift_right_assign
            in
            let target_id, target_name, target_path =
              match Hashtbl.find_opt is_aliases binding.local_id with
              | Some alias ->
                  ( alias.alias_root.local_id,
                    alias.alias_root.local_name,
                    typed_steps
                      ?root:(Opal_types.resolve_nominal alias.alias_root.local_type)
                      alias.alias_steps )
              | None -> (binding.local_id, binding.local_name, [])
            in
            [
              Typed_assign
                {
                  target_id;
                  target_name;
                  target_operator = op;
                  target_value = typed_expression a.assignment_value;
                  target_type =
                    Option.value ~default:(Signed 32) (Opal_types.resolve binding.local_type);
                  target_span = a.assignment_span;
                  target_path;
                };
            ])
      statements
  in
  let typed_functions =
    List.map
      (fun info ->
        {
          typed_name = info.declaration.symbol_name;
          typed_name_span = info.declaration.name_span;
          typed_permission = info.declaration.permission;
          typed_parameters =
            List.mapi
              (fun i (parameter : Opal_ast.parameter) ->
                let local = Hashtbl.find_opt local_index (parameter.name, parameter.span, true) in
                {
                  typed_name = parameter.name;
                  typed_type = resolve info.parameter_types.(i);
                  typed_mutable = parameter.mutable_parameter;
                  typed_move = parameter.move_parameter;
                  typed_local_id = Option.fold ~none:(-1) ~some:(fun local -> local.local_id) local;
                  typed_span = parameter.span;
                })
              info.declaration.parameters;
          typed_return_type = resolve info.return_type;
          typed_return_in =
            (match info.declaration.return_region with
            | None -> None
            | Some (name, _) ->
                let rec find index = function
                  | [] -> None
                  | (p : Opal_ast.parameter) :: rest ->
                      if p.name = name then Some index else find (index + 1) rest
                in
                find 0 info.declaration.parameters);
          typed_extern = info.declaration.extern_abi <> None;
          typed_body = typed_statements info.declaration.body;
          typed_documentation = info.declaration.documentation;
          typed_span = info.declaration.span;
        })
      infos
  in
  { typed_constants = []; typed_functions }
