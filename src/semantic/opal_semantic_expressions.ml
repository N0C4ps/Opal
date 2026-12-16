(* Type inference and checking of expressions. *)
open Opal_ast
open Opal_semantic_context

let install (ctx : Opal_semantic_context.t) =
  let {
    target;
    infos;
    report;
    fresh;
    constrain;
    resolve_signature;
    active_function;
    literals;
    float_variables;
    unary_constraints;
    operator_constraints;
    unary_operator_constraints;
    expression_types;
    resolved_calls;
    checking_unreachable_branch;
    local_references;
    constant_references;
    conversion_constant_references;
    debug_print_calls;
    inferred_literals;
    inferred_variants;
    is_bindings;
    is_results;
    is_aliases;
    fresh_local_id;
    match_hook;
    conversions;
    all_locals;
    captured_parent_ids;
    emit_flow;
    global_constants;
    constant_depth;
    with_constant;
    conditional_type_hook;
    loop_type_hook;
    _;
  } =
    ctx
  in
  let conditional_type caller environment is_expression conditional =
    !conditional_type_hook caller environment is_expression conditional
  in
  let loop_type caller environment is_expression loop =
    !loop_type_hook caller environment is_expression loop
  in
  let compile_time_argument = Opal_semantic_constants.compile_time_argument ctx in
  let expand_known_constants = Opal_semantic_constants.expand_known_constants ctx in
  let expression_span = Opal_semantic_syntax.expression_span in
  (* The region operations are built-in functions: a synthetic signature lets the ordinary call
     checks cover arity, argument modes ([mut], [move]), place rules and effects. *)
  let region_builtin ?(arguments = []) name span =
    let new_variable = fresh in
    let open Opal_types in
    let usize = Primitive Usize and region = Primitive Region in
    let fresh_term () = Variable (new_variable ()) in
    let spec =
      match name with
      | "new_region" -> Some ([], region)
      | "new_region_with_capacity" -> Some ([ ("bytes", false, false, usize) ], region)
      | "new_region_from_buffer" ->
          Some ([ ("buffer", false, false, Slice_term (true, Primitive (Unsigned 8))) ], region)
      | "reset_region" -> Some ([ ("reg", true, false, region) ], Primitive Void)
      | "free_region" -> Some ([ ("reg", false, true, region) ], Primitive Void)
      | "alloc" ->
          let value = Variable (new_variable ()) in
          Some
            ( [ ("reg", true, false, region); ("value", false, false, value) ],
              View_term (true, value) )
      | "alloc_slice" ->
          let value = Variable (new_variable ()) in
          Some
            ( [
                ("reg", true, false, region);
                ("count", false, false, usize);
                ("value", false, false, value);
              ],
              Slice_term (true, value) )
      | "mmio_map" | "mut_mmio_map" ->
          Some
            ( [ ("address", false, false, usize) ],
              Mmio_term (name = "mut_mmio_map", Variable (new_variable ())) )
      | "mmio_read" ->
          let value = Variable (new_variable ()) in
          Some ([ ("reg", false, false, Mmio_term (false, value)) ], value)
      | "mmio_write" ->
          let value = Variable (new_variable ()) in
          Some
            ( [ ("reg", true, false, Mmio_term (true, value)); ("value", false, false, value) ],
              Primitive Void )
      | "memory_fence" -> Some ([], Primitive Void)
      | "opal.str.bytes" ->
          Some
            ([ ("text", false, false, Primitive Str) ], Slice_term (false, Primitive (Unsigned 8)))
      | "const_str_concat" ->
          Some
            ( [ ("first", false, false, Primitive Str); ("second", false, false, Primitive Str) ],
              Primitive Str )
      | "str_concat" ->
          Some
            ( [
                ("reg", true, false, region);
                ("first", false, false, Primitive Str);
                ("second", false, false, Primitive Str);
              ],
              Primitive Str )
      | "arch.x86.port_in" ->
          Some ([ ("port", false, false, Primitive (Unsigned 16)) ], Variable (new_variable ()))
      | "arch.x86.port_out" ->
          Some
            ( [
                ("port", false, false, Primitive (Unsigned 16));
                ("value", false, false, Variable (new_variable ()));
              ],
              Primitive Void )
      | "null_ptr" -> Some ([], Raw_term (false, Variable (new_variable ())))
      | "opal.slice_pointer" -> (
          match arguments with
          | [ source ] -> (
              match (slice_parts source, view_parts source) with
              | Some (m, element), _ | None, Some (m, element) ->
                  Some ([ ("source", false, false, source) ], Raw_term (m, element))
              | None, None when resolve source = Some Str ->
                  Some
                    ([ ("source", false, false, source) ], Raw_term (false, Primitive (Unsigned 8)))
              | None, None ->
                  report ~code:"S0100" ~span
                    ~notes:[ "a slice or a view has an address; other values do not" ]
                    "'.ptr' needs a slice or a view";
                  Some ([ ("source", false, false, source) ], Raw_term (false, fresh_term ())))
          | _ -> None)
      | _ -> None
    in
    Option.map
      (fun (parameters, result) ->
        if
          (name = "arch.x86.port_in" || name = "arch.x86.port_out")
          && ctx.target <> Opal_target.X86_qemu_multiboot
          && ctx.target <> Opal_target.X86_64_qemu_uefi
        then
          report ~code:"S0101" ~span
            ~notes:[ "I/O ports are an x86 feature; other targets map devices with mmio_map" ]
            (Printf.sprintf "'%s' is available only on x86 bare-metal targets" name);
        if (name = "mmio_map" || name = "mut_mmio_map") && ctx.target = Opal_target.Hosted then
          report ~code:"S0095" ~span
            ~notes:[ "registers have fixed physical addresses, which a hosted program cannot map" ]
            (Printf.sprintf "'%s' is available only on bare-metal targets" name);
        if
          (name = "new_region" || name = "new_region_with_capacity")
          && ctx.target <> Opal_target.Hosted
        then
          report ~code:"S0092" ~span
            ~notes:[ "build the region over a buffer with new_region_from_buffer" ]
            (Printf.sprintf "'%s' needs a heap and is available only on hosted targets" name);
        let bind term =
          let variable = new_variable () in
          ignore (unify (Variable variable) term);
          variable
        in
        let symbol =
          match name with
          | "mmio_map" | "mut_mmio_map" -> "opal.hw.mmio_map"
          | "mmio_read" -> "opal.hw.mmio_read"
          | "mmio_write" -> "opal.hw.mmio_write"
          | "memory_fence" -> "opal.hw.fence"
          | "opal.str.bytes" -> "opal.str.bytes"
          | "const_str_concat" -> "opal.str.const_concat"
          | "str_concat" -> "opal.str.concat"
          | "arch.x86.port_in" -> "opal.hw.port_in"
          | "arch.x86.port_out" -> "opal.hw.port_out"
          | "null_ptr" -> "opal.hw.null"
          | "opal.slice_pointer" -> "opal.hw.slice_pointer"
          | _ -> (
              "opal.region."
              ^
              match name with
              | "new_region" -> "new"
              | "new_region_with_capacity" -> "with_capacity"
              | "new_region_from_buffer" -> "from_buffer"
              | "reset_region" -> "reset"
              | "free_region" -> "free"
              | "alloc_slice" -> "alloc_slice"
              | other -> other)
        in
        {
          declaration =
            {
              name;
              symbol_name = symbol;
              parent_path = [];
              name_span = span;
              permission = (if name = "opal.str.bytes" then Pure else General_effects);
              parameters =
                List.map
                  (fun (pname, mutable_parameter, move_parameter, _) ->
                    { name = pname; typ = None; mutable_parameter; move_parameter; span })
                  parameters;
              return_type = None;
              return_region = None;
              extern_abi = None;
              body = [];
              documentation = [];
              span;
            };
          parameter_types = Array.of_list (List.map (fun (_, _, _, term) -> bind term) parameters);
          return_type = bind result;
          captured_constants = [];
          forbidden_captures = [];
        })
      spec
  in
  let rec expression caller environment expr =
    let inferred =
      match expr with
      | Integer literal ->
          let variable = fresh () in
          literals := (variable, literal) :: !literals;
          Opal_types.Variable variable
      | Float literal ->
          let variable = fresh () in
          float_variables := (variable, literal) :: !float_variables;
          Opal_types.Variable variable
      | Boolean _ -> Opal_types.Primitive Bool
      | Character _ -> Opal_types.Primitive Char
      | Float_constant (typ, _, _) -> Opal_types.Primitive typ
      | If_expression conditional -> conditional_type caller environment true conditional
      | Loop_expression loop -> loop_type caller environment true loop
      | Format_string (raw, span) ->
          (match Opal_string_literal.decode raw with
          | Ok _ -> ()
          | Error (Opal_string_literal.Bad_escape text) ->
              report ~code:"S0103" ~span
                ~notes:
                  [ "valid escapes: \\n \\r \\t \\\\ \\\" \\0 \\xHH (up to 7F) and \\u{XXXXXX}" ]
                (Printf.sprintf "invalid escape sequence '%s' in a string literal" text)
          | Error Opal_string_literal.Bad_utf8 ->
              report ~code:"S0104" ~span "a string literal must be valid UTF-8");
          Opal_types.Primitive Str
      | Unary_negate (Integer literal, span) ->
          let variable = fresh () in
          let negated = { literal with negative = not literal.negative } in
          literals := (variable, negated) :: !literals;
          Expression_table.replace expression_types (Integer literal) (Opal_types.Variable variable);
          unary_constraints := (Opal_types.Variable variable, span) :: !unary_constraints;
          Opal_types.Variable variable
      | Unary_negate (Float literal, span) ->
          let variable = fresh () in
          float_variables := (variable, literal) :: !float_variables;
          Expression_table.replace expression_types (Float literal) (Opal_types.Variable variable);
          unary_constraints := (Opal_types.Variable variable, span) :: !unary_constraints;
          Opal_types.Variable variable
      | Unary_negate (operand, span) ->
          let actual = expression caller environment operand in
          unary_constraints := (actual, span) :: !unary_constraints;
          actual
      | Grouped (operand, _) -> expression caller environment operand
      | Tuple_expression (elements, _) ->
          Opal_types.Tuple_term (List.map (expression caller environment) elements)
      | Tuple_access (inner, index, span) -> (
          let actual = expression caller environment inner in
          match Opal_types.tuple_elements actual with
          | Some elements when index < List.length elements -> List.nth elements index
          | Some elements ->
              report ~code:"S0053" ~span
                (Printf.sprintf "tuple index %d is out of range for a tuple of %d elements" index
                   (List.length elements));
              Opal_types.Variable (fresh ())
          | None -> (
              match Opal_types.resolve actual with
              | Some typ ->
                  report ~code:"S0054" ~span
                    (Printf.sprintf "'.%d' needs a tuple, but the value has type %s" index
                       (Opal_integer.type_to_string typ));
                  Opal_types.Variable (fresh ())
              | None ->
                  report ~code:"S0055" ~span
                    (Printf.sprintf "cannot access '.%d' on a value whose type is not known yet"
                       index)
                    ~notes:[ "add a type annotation to the value" ];
                  Opal_types.Variable (fresh ())))
      | Is_expression i -> is_test caller environment expr i
      | Match_expression m -> match_expression caller environment m
      | Enum_literal e -> (
          let span = e.enum_span in
          let args = enum_arguments e in
          let analyze () = List.iter (fun arg -> ignore (expression caller environment arg)) args in
          match e.enum_type with
          | None ->
              analyze ();
              let variable = Opal_types.Variable (fresh ()) in
              inferred_variants := (variable, e, caller) :: !inferred_variants;
              variable
          | Some type_name -> (
              let resolved = Opal_nominal.unalias (Named type_name) in
              match resolved with
              | Named name when Opal_nominal.find_enum name <> None ->
                  analyze ();
                  Opal_semantic_types.check_variant ctx ~span name
                    (snd (Option.get (Opal_nominal.find_enum name)))
                    e;
                  Opal_types.Primitive (Named name)
              | _ ->
                  analyze ();
                  report ~code:"S0140" ~span (Printf.sprintf "'%s' is not an enum" type_name);
                  Opal_types.Variable (fresh ())))
      | Method_call m -> (
          let span = m.method_span in
          let skip () =
            List.iter (fun arg -> ignore (expression caller environment arg)) m.method_args;
            Opal_types.Variable (fresh ())
          in
          let struct_name term =
            match Opal_types.resolve term with
            | Some (Named n) -> (
                match Opal_nominal.unalias (Named n) with Named n -> Some n | _ -> None)
            | _ -> None
          in
          let finish type_name call =
            let qualified = type_name ^ "." ^ m.method_name in
            if
              Opal_nominal.is_private_method qualified
              && not (Opal_semantic_types.inside caller type_name)
            then
              report ~code:"S0123" ~span
                (Printf.sprintf "method '%s' of '%s' is private" m.method_name type_name);
            m.method_resolved <- Some call;
            expression caller environment call
          in
          let type_receiver =
            match m.method_receiver with
            | Name (n, _) when (not (Hashtbl.mem environment n)) && Opal_nominal.find n <> None ->
                struct_name (Opal_types.Primitive (Named n))
            | _ -> None
          in
          match type_receiver with
          | Some type_name -> (
              (* [Type.function(args)]: the receiver, if any, is written out as the first argument. *)
              let qualified = type_name ^ "." ^ m.method_name in
              match resolve_signature caller qualified with
              | None ->
                  report ~code:"S0120" ~span
                    (Printf.sprintf "'%s' has no function '%s'" type_name m.method_name);
                  skip ()
              | Some _ -> finish type_name (Call (qualified, m.method_args, span)))
          | None -> (
              let actual = expression caller environment m.method_receiver in
              let through_view, target =
                match Opal_types.view_parts actual with
                | Some (_, target) -> (true, target)
                | None -> (false, actual)
              in
              match struct_name target with
              | None ->
                  (match Opal_types.resolve actual with
                  | Some typ ->
                      report ~code:"S0122" ~span
                        (Printf.sprintf
                           "'.%s(...)' needs a struct or enum, but the value has type %s"
                           m.method_name (Opal_integer.type_to_string typ))
                  | None ->
                      report ~code:"S0055" ~span
                        (Printf.sprintf
                           "cannot call '.%s(...)' on a value whose type is not known yet"
                           m.method_name)
                        ~notes:[ "add a type annotation to the value" ]);
                  skip ()
              | Some type_name -> (
                  let qualified = type_name ^ "." ^ m.method_name in
                  match resolve_signature caller qualified with
                  | None ->
                      report ~code:"S0120" ~span
                        (Printf.sprintf "'%s' has no method '%s'" type_name m.method_name);
                      skip ()
                  | Some callee -> (
                      match callee.declaration.parameters with
                      | self_param :: _ when self_param.name = "self" ->
                          let base =
                            if through_view then Deref (m.method_receiver, span)
                            else m.method_receiver
                          in
                          let receiver =
                            match self_param.typ with
                            | Some (View (mutable_view, _)) ->
                                (* A linear owner: [self] is a view of the receiver. *)
                                View_expression { operand = base; mutable_view; span }
                            | _ ->
                                if self_param.mutable_parameter then Mut_argument (base, span)
                                else if self_param.move_parameter then Move_expression (base, span)
                                else base
                          in
                          finish type_name (Call (qualified, receiver :: m.method_args, span))
                      | _ ->
                          report ~code:"S0124" ~span
                            ~notes:
                              [ Printf.sprintf "call it as %s.%s(...)" type_name m.method_name ]
                            (Printf.sprintf "'%s' is an associated function: it has no 'self'"
                               m.method_name);
                          skip ()))))
      | Field_access (inner, field, span) -> (
          let actual = expression caller environment inner in
          (* A view reads its fields without '.*'. *)
          let actual =
            match Opal_types.view_parts actual with Some (_, target) -> target | None -> actual
          in
          match Opal_types.resolve actual with
          | Some (Named name) when Opal_nominal.find_struct name <> None -> (
              let fields = Option.get (Opal_nominal.find_struct name) in
              match Opal_nominal.field_index fields field with
              | Some (_, typ) ->
                  if
                    List.exists
                      (fun (f : Opal_nominal.field) -> f.field_name = field && f.field_private)
                      fields
                    && not (Opal_semantic_types.inside caller name)
                  then
                    report ~code:"S0119" ~span
                      (Printf.sprintf "field '%s' of '%s' is private" field name);
                  Opal_types.normalize (Opal_types.Primitive typ)
              | None ->
                  report ~code:"S0108" ~span
                    (Printf.sprintf "struct '%s' has no field '%s'" name field);
                  Opal_types.Variable (fresh ()))
          | Some typ ->
              report ~code:"S0054" ~span
                (Printf.sprintf "'.%s' needs a struct, but the value has type %s" field
                   (Opal_integer.type_to_string typ));
              Opal_types.Variable (fresh ())
          | None ->
              report ~code:"S0055" ~span
                (Printf.sprintf "cannot access '.%s' on a value whose type is not known yet" field)
                ~notes:[ "add a type annotation to the value" ];
              Opal_types.Variable (fresh ()))
      | Struct_literal literal -> struct_literal caller environment literal
      | Array_expression (elements, _) ->
          let element = Opal_types.Variable (fresh ()) in
          List.iter
            (fun value ->
              let actual = expression caller environment value in
              constrain ~code:"S0060" (expression_span value) "array element" actual element)
            elements;
          Opal_types.Array_term (List.length elements, element)
      | Array_repeat (value, count, span) ->
          let element = expression caller environment value in
          let count_type = expression caller environment count in
          constrain ~code:"S0061" (expression_span count) "array repetition count" count_type
            (Opal_types.Primitive Usize);
          let length =
            match
              Opal_semantic_constants.fold_integer_constant
                (expand_known_constants environment count)
            with
            | Integer { negative = false; digits; _ } -> (
                match int_of_string_opt digits with
                | Some n when n <= 0x7FFF_FFFF -> n
                | _ ->
                    report ~code:"S0062" ~span "the array repetition count is too large";
                    0)
            | _ ->
                report ~code:"S0062" ~span:(expression_span count)
                  "the array repetition count must be a constant usize expression";
                0
          in
          Opal_types.Array_term (length, element)
      | Index (array, position, span) -> (
          let actual = expression caller environment array in
          let position_type = expression caller environment position in
          constrain ~code:"S0064" (expression_span position) "array index" position_type
            (Opal_types.Primitive Usize);
          match (Opal_types.slice_parts actual, Opal_types.array_parts actual) with
          | None, None
            when Opal_types.resolve actual = Some Str
                 && match position with Name ("_index", _) -> true | _ -> false ->
              Opal_types.Primitive Char
          | None, None when Opal_types.resolve actual = Some Str ->
              report ~code:"S0105" ~span
                ~notes:[ "use s.bytes[i] for a byte, or 'for c in s' to walk the characters" ]
                "a str cannot be indexed";
              Opal_types.Variable (fresh ())
          | Some (_, element), _ -> element
          | None, Some (length, element) ->
              (match
                 Opal_semantic_constants.fold_integer_constant
                   (expand_known_constants environment position)
               with
              | Integer { negative = false; digits; _ }
                when match int_of_string_opt digits with Some n -> n >= length | None -> true ->
                  report ~code:"S0063" ~span
                    (Printf.sprintf "index %s is out of range for an array of %d element%s" digits
                       length
                       (if length = 1 then "" else "s"))
              | _ -> ());
              element
          | None, None -> (
              match Opal_types.resolve actual with
              | Some typ ->
                  report ~code:"S0066" ~span
                    (Printf.sprintf "indexing needs an array or a slice, but the value has type %s"
                       (Opal_integer.type_to_string typ));
                  Opal_types.Variable (fresh ())
              | None ->
                  report ~code:"S0055" ~span:(expression_span array)
                    ~notes:[ "add a type annotation to the value" ]
                    "cannot index a value whose type is not known yet";
                  Opal_types.Variable (fresh ())))
      | Array_length (inner, span) ->
          let actual = expression caller environment inner in
          (match (Opal_types.array_parts actual, Opal_types.resolve actual) with
          | Some _, _ -> ()
          | None, _ when Opal_types.slice_parts actual <> None -> ()
          | None, Some Str -> ()
          | None, Some typ ->
              report ~code:"S0066" ~span
                (Printf.sprintf "'.len' needs an array, but the value has type %s"
                   (Opal_integer.type_to_string typ))
          | None, None ->
              report ~code:"S0055" ~span "cannot take '.len' of a value whose type is not known yet");
          Opal_types.Primitive Usize
      | Slice_expression { base; lower; upper; inclusive; mutable_view; span } ->
          let actual = expression caller environment base in
          let bound value =
            let t = expression caller environment value in
            constrain ~code:"S0070" (expression_span value) "slice bound" t
              (Opal_types.Primitive Usize);
            Opal_semantic_constants.fold_integer_constant (expand_known_constants environment value)
          in
          let lower_value = Option.map bound lower in
          let upper_value = Option.map bound upper in
          let constant = function
            | Some (Integer { negative = false; digits; _ }) -> int_of_string_opt digits
            | _ -> None
          in
          let is_str = Opal_types.resolve actual = Some Str in
          let source_length, element, source_mutable =
            match (Opal_types.slice_parts actual, Opal_types.array_parts actual) with
            | None, None when is_str -> (None, Opal_types.Primitive (Unsigned 8), false)
            | Some (m, element), _ -> (None, element, m)
            | None, Some (length, element) -> (Some length, element, false)
            | None, None ->
                (match Opal_types.resolve actual with
                | Some typ ->
                    report ~code:"S0071" ~span:(expression_span base)
                      (Printf.sprintf "slicing needs an array or a slice, but the value has type %s"
                         (Opal_integer.type_to_string typ))
                | None ->
                    report ~code:"S0055" ~span:(expression_span base)
                      ~notes:[ "add a type annotation to the value" ]
                      "cannot slice a value whose type is not known yet");
                (None, Opal_types.Variable (fresh ()), false)
          in
          (match (constant lower_value, constant upper_value) with
          | Some a, Some b when if inclusive then a > b else a > b ->
              report ~code:"S0072" ~span
                (Printf.sprintf "the slice start %d is greater than its end %d" a b)
          | _ -> ());
          (match (source_length, constant upper_value) with
          | Some length, Some b when if inclusive then b >= length else b > length ->
              report ~code:"S0072" ~span
                (Printf.sprintf "the slice end %d is out of range for an array of %d element%s" b
                   length
                   (if length = 1 then "" else "s"))
          | _ -> ());
          (match (source_length, constant lower_value) with
          | Some length, Some a when a > length ->
              report ~code:"S0072" ~span
                (Printf.sprintf "the slice start %d is out of range for an array of %d element%s" a
                   length
                   (if length = 1 then "" else "s"))
          | _ -> ());
          if mutable_view && is_str then
            report ~code:"S0073" ~span "a str is read-only and cannot be sliced as 'mut'";
          if mutable_view && not is_str then begin
            let writable =
              match Opal_semantic_syntax.place_path base with
              | Some (root, _, steps) -> (
                  match Hashtbl.find_opt environment root with
                  | Some binding ->
                      if Opal_types.slice_parts binding.local_type <> None && steps = [] then
                        source_mutable
                      else begin
                        if binding.local_kind = Mutable then binding.assigned <- true;
                        binding.local_kind = Mutable && (steps = [] || source_length <> None)
                      end
                  | None -> false)
              | None -> source_mutable
            in
            if not writable then
              report ~code:"S0073" ~span
                "a mutable slice needs a 'var' array, a mutable slice or a 'mut' parameter"
                ~notes:[ "constants, 'val' arrays and read-only slices cannot be written" ]
          end;
          if is_str then Opal_types.Primitive Str else Opal_types.Slice_term (mutable_view, element)
      | View_expression { operand; mutable_view; span } ->
          let actual = expression caller environment operand in
          (match Opal_semantic_syntax.place_path operand with
          | Some (root, root_span, path) -> (
              match Hashtbl.find_opt environment root with
              | Some binding ->
                  binding.used <- true;
                  if mutable_view then begin
                    let access =
                      Opal_types.place_access ~root_mutable:(binding.local_kind = Mutable)
                        binding.local_type path
                    in
                    if binding.local_kind = Constant then
                      report ~code:"S0079" ~span
                        "a constant lives in read-only memory and cannot be viewed as 'mut'"
                    else if not access.writable then
                      report ~code:"S0079" ~span
                        "a mutable view needs a 'var', a 'mut' parameter or a place behind a 'mut \
                         view'"
                        ~notes:[ "'val' values, constants and read-only views cannot be written" ]
                    else if not access.indirect then binding.assigned <- true
                  end
              | None ->
                  if not (Hashtbl.mem global_constants root) then
                    report ~code:"V0005" ~span:root_span (Printf.sprintf "unknown name '%s'" root);
                  if mutable_view then
                    report ~code:"S0079" ~span
                      "a constant lives in read-only memory and cannot be viewed as 'mut'")
          | None ->
              report ~code:"S0080" ~span:(expression_span operand)
                "a view needs a place: a variable, a tuple element, an array element or '.*'");
          Opal_types.View_term (mutable_view, actual)
      | Move_expression (operand, span) ->
          (match operand with
          | Name (name, _) -> (
              match Hashtbl.find_opt environment name with
              | Some binding -> binding.used <- true
              | None -> ())
          | _ -> ());
          ignore span;
          expression caller environment operand
      | Deref (operand, span) -> (
          let actual = expression caller environment operand in
          match Opal_types.view_parts actual with
          | Some (_, target) -> target
          | None ->
              (match Opal_types.resolve actual with
              | Some typ ->
                  report ~code:"S0081" ~span
                    (Printf.sprintf "'.*' needs a view, but the value has type %s"
                       (Opal_integer.type_to_string typ))
              | None ->
                  report ~code:"S0055" ~span
                    "cannot dereference a value whose type is not known yet");
              Opal_types.Variable (fresh ()))
      | Convert (policy, operand, target_type, span) ->
          let source_type = expression caller environment operand in
          conversions := (policy, source_type, operand, target_type, span) :: !conversions;
          if policy = Try_conversion then
            report ~code:"T0020" ~span
              "'try to' is reserved for fallible conversions and awaits Opal's result/error types";
          if target_type = Void then
            report ~code:"T0021" ~span "conversion to or from void is not defined";
          Opal_types.Primitive target_type
      | Mut_argument (operand, span) ->
          report ~code:"S0040" ~span
            "'mut' is only valid on an argument passed to a mutable parameter";
          expression caller environment operand
      | Unary (operator, operand, span) ->
          let saved_bindings = !is_bindings in
          let actual = expression caller environment operand in
          (* 'not' hides what an [is] inside it binds. *)
          is_bindings := saved_bindings;
          let result =
            match operator with
            | Logical_not ->
                constrain ~code:"T0010" span "operator 'not'" actual (Opal_types.Primitive Bool);
                Opal_types.Primitive Bool
            | Bitwise_not ->
                unary_operator_constraints :=
                  (operator, actual, span) :: !unary_operator_constraints;
                actual
          in
          result
      | Binary node -> (
          (* What [a is .V(x)] binds is visible to the right of [and]; nowhere else outside the
             branch it opens. *)
          let saved_bindings = !is_bindings in
          is_bindings := [];
          let left = expression caller environment node.left in
          let left_found = !is_bindings in
          is_bindings := [];
          let right_environment =
            if node.operator = Logical_and && left_found <> [] then begin
              let scoped = Hashtbl.copy environment in
              List.iter (fun (name, binding) -> Hashtbl.replace scoped name binding) left_found;
              scoped
            end
            else environment
          in
          let right = expression caller right_environment node.right in
          let right_found = !is_bindings in
          is_bindings :=
            (if node.operator = Logical_and then right_found @ left_found else []) @ saved_bindings;
          operator_constraints :=
            (node.operator, left, right, node.left, node.right, node.operator_span)
            :: !operator_constraints;
          match node.operator with
          | Logical_and | Logical_or ->
              constrain ~code:"T0010" node.operator_span "logical operator left operand" left
                (Opal_types.Primitive Bool);
              constrain ~code:"T0010" node.operator_span "logical operator right operand" right
                (Opal_types.Primitive Bool);
              Opal_types.Primitive Bool
          | Equal | Not_equal | Less_than | Less_equal | Greater_than | Greater_equal ->
              constrain ~code:"T0011" node.operator_span "comparison operands" left right;
              Opal_types.Primitive Bool
          | Shift_left | Shift_right -> left
          | _ ->
              constrain ~code:"T0011" node.operator_span "operator operands" left right;
              left)
      | Name (name, span) -> (
          match Hashtbl.find_opt environment name with
          | Some binding ->
              binding.used <- true;
              Option.iter
                (fun parent_id ->
                  List.iter
                    (fun parent -> if parent.local_id = parent_id then parent.used <- true)
                    !all_locals)
                (Hashtbl.find_opt captured_parent_ids binding.local_id);
              if binding.local_kind <> Constant then
                emit_flow (Opal_flow.Read { id = binding.local_id; name; span });
              if
                !constant_depth > 0 && binding.local_kind <> Constant
                && not !checking_unreachable_branch
              then
                report ~code:"V0010" ~span
                  (Printf.sprintf "compile-time constant cannot depend on runtime value '%s'" name);
              if binding.local_kind = Constant then
                match binding.constant_value with
                | Some value ->
                    if binding.constant_state = 1 then
                      report ~code:"V0011" ~span
                        (Printf.sprintf "cyclic constant definition involving '%s'" name)
                    else if binding.constant_state = 0 then begin
                      binding.constant_state <- 1;
                      let actual = with_constant (fun () -> expression caller environment value) in
                      constrain ~code:"V0004" binding.local_span
                        ("constant '" ^ name ^ "'")
                        actual binding.local_type;
                      binding.constant_state <- 2
                    end;
                    Expression_table.replace constant_references expr value
                | None -> ()
              else if binding.local_kind = Immutable then
                Option.iter
                  (fun value -> Expression_table.replace conversion_constant_references expr value)
                  binding.constant_value;
              Expression_table.replace local_references expr binding;
              binding.local_type
          | None -> (
              match Hashtbl.find_opt global_constants name with
              | Some binding ->
                  binding.used <- true;
                  (match binding.constant_value with
                  | Some value ->
                      if binding.constant_state = 1 then
                        report ~code:"V0011" ~span
                          (Printf.sprintf "cyclic constant definition involving '%s'" name)
                      else if binding.constant_state = 0 then begin
                        binding.constant_state <- 1;
                        let global_caller =
                          Option.value ~default:caller
                            (List.find_opt (fun info -> info.declaration.parent_path = []) infos)
                        in
                        let previous_function = !active_function in
                        active_function := Some global_caller;
                        let actual =
                          Fun.protect
                            ~finally:(fun () -> active_function := previous_function)
                            (fun () ->
                              with_constant (fun () ->
                                  expression global_caller (Hashtbl.create 0) value))
                        in
                        constrain ~code:"V0004" binding.local_span
                          ("constant '" ^ name ^ "'")
                          actual binding.local_type;
                        binding.constant_state <- 2
                      end;
                      Expression_table.replace constant_references expr value
                  | None -> ());
                  binding.local_type
              | None
                when List.exists (fun (captured, _) -> captured = name) caller.forbidden_captures ->
                  let _, declaration_span =
                    List.find (fun (captured, _) -> captured = name) caller.forbidden_captures
                  in
                  report ~code:"E0002" ~span
                    ~notes:
                      [
                        Printf.sprintf "the value '%s' is declared in the enclosing function" name;
                        "pass it as an explicit parameter or declare it as const";
                      ]
                    (Printf.sprintf "nested function cannot capture enclosing value '%s'" name);
                  ignore declaration_span;
                  Opal_types.Primitive (Signed 32)
              | None ->
                  report ~code:"S0010" ~span (Printf.sprintf "unknown parameter or value '%s'" name);
                  Opal_types.Primitive (Signed 32)))
      | Call ("debug_read_i32", [], span) ->
          if caller.declaration.permission = Pure && not !checking_unreachable_branch then
            report ~code:"E0001" ~span
              "pure functions cannot call effectful debug_read_i32; declare the caller with 'fn!'";
          if !constant_depth > 0 && not !checking_unreachable_branch then
            report ~code:"V0013" ~span
              "debug_read_i32 cannot run during compile-time constant evaluation";
          (match target with
          | Opal_target.Hosted -> ()
          | _ when !checking_unreachable_branch -> ()
          | _ -> report ~code:"E0002" ~span "debug_read_i32 is available only for hosted targets");
          Opal_types.Primitive (Signed 32)
      | Call ("debug_read_i32", _args, span) ->
          List.iter (fun arg -> ignore (expression caller environment arg)) _args;
          report ~code:"S0037" ~span "debug_read_i32 expects no arguments";
          Opal_types.Primitive (Signed 32)
      | Call ("debug_print", args, span) as call -> (
          if caller.declaration.permission = Pure && not !checking_unreachable_branch then
            report ~code:"E0001" ~span
              "pure functions cannot call effectful debug_print; declare the caller with 'fn!'";
          if !constant_depth > 0 && not !checking_unreachable_branch then
            report ~code:"V0013" ~span
              "debug_print cannot run during compile-time constant evaluation";
          (match target with
          | Opal_target.Hosted -> ()
          | _ when !checking_unreachable_branch -> ()
          | _ -> report ~code:"E0002" ~span "debug_print is available only for hosted targets");
          match args with
          | Format_string (raw, format_span) :: values ->
              let decoded =
                match Opal_debug_format.decode raw with
                | Ok text -> text
                | Error message ->
                    report ~code:"S0031" ~span:format_span message;
                    ""
              in
              if String.contains decoded '\000' then
                report ~code:"S0036" ~span:format_span
                  "debug_print format strings cannot contain a null byte";
              let pieces, holes =
                match Opal_debug_format.parse decoded with
                | Ok parsed -> parsed
                | Error message ->
                    report ~code:"S0032" ~span:format_span message;
                    ([], 0)
              in
              if holes <> List.length values then
                report ~code:"S0033" ~span:format_span
                  (Printf.sprintf
                     "debug_print format has %d value placeholder%s but %d value argument%s were \
                      supplied"
                     holes
                     (if holes = 1 then "" else "s")
                     (List.length values)
                     (if List.length values = 1 then "" else "s"));
              ignore (List.map (expression caller environment) values);
              Expression_table.replace debug_print_calls call (decoded, values, pieces);
              Opal_types.Primitive Void
          | _ ->
              report ~code:"S0035" ~span
                "debug_print expects a quoted format string as its first argument";
              List.iter (fun arg -> ignore (expression caller environment arg)) args;
              Opal_types.Primitive Void)
      | Call (name, args, span) as call -> (
          let arguments =
            List.map
              (function
                | Mut_argument (value, _) -> (true, value)
                | Move_expression _ as value -> (false, value)
                | value -> (false, value))
              args
          in
          let argument_types =
            List.map (fun (_, value) -> expression caller environment value) arguments
          in
          match
            match resolve_signature caller name with
            | Some callee -> Some callee
            | None -> region_builtin ~arguments:argument_types name span
          with
          | None ->
              report ~code:"S0011" ~span (Printf.sprintf "call to unknown function '%s'" name);
              Opal_types.Primitive (Signed 32)
          | Some callee ->
              Expression_table.replace resolved_calls call callee.declaration.symbol_name;
              if
                !constant_depth > 0
                && callee.declaration.permission = General_effects
                && name <> "const_str_concat" && not !checking_unreachable_branch
              then
                report ~code:"V0013" ~span
                  (Printf.sprintf "compile-time constant cannot call effectful function '%s'" name);
              if name = "const_str_concat" then begin
                let rec literal_text = function
                  | Format_string _ -> true
                  | Grouped (inner, _) -> literal_text inner
                  | Call ("const_str_concat", inner, _) -> List.for_all literal_text inner
                  | Name (constant, _) -> (
                      match Hashtbl.find_opt environment constant with
                      | Some binding -> binding.local_kind = Constant
                      | None -> Hashtbl.mem global_constants constant)
                  | _ -> false
                in
                if not (List.for_all literal_text args) then
                  report ~code:"S0106" ~span
                    ~notes:[ "use str_concat(mut reg, a, b) to join texts known only at run time" ]
                    "const_str_concat joins only string literals and constants"
              end;
              if List.length args <> Array.length callee.parameter_types then
                report ~code:"S0012" ~span
                  (Printf.sprintf "function '%s' expects %d argument%s but received %d" name
                     (Array.length callee.parameter_types)
                     (if Array.length callee.parameter_types = 1 then "" else "s")
                     (List.length args));
              let argument_array = Array.of_list args in
              let argument_type_array = Array.of_list argument_types in
              let parameter_array = Array.of_list callee.declaration.parameters in
              let mutable_places = ref [] in
              List.iteri
                (fun i (mutable_argument, value) ->
                  if i < Array.length callee.parameter_types then begin
                    let parameter = parameter_array.(i) in
                    let arg_span = expression_span argument_array.(i) in
                    constrain ~code:"S0013" arg_span
                      (Printf.sprintf "argument %d to '%s'" (i + 1) name)
                      argument_type_array.(i)
                      (Opal_types.Variable callee.parameter_types.(i));
                    (match (argument_array.(i), parameter.move_parameter) with
                    | Move_expression _, false ->
                        report ~code:"S0083" ~span:arg_span
                          (Printf.sprintf "parameter '%s' does not take ownership; remove 'move'"
                             parameter.name)
                    | Move_expression _, true -> ()
                    | _, true ->
                        report ~code:"S0083" ~span:arg_span
                          (Printf.sprintf
                             "parameter '%s' takes ownership; pass the argument as 'move'"
                             parameter.name)
                    | _, false -> ());
                    if mutable_argument <> parameter.mutable_parameter then
                      report ~code:"S0041" ~span:arg_span
                        (if parameter.mutable_parameter then
                           Printf.sprintf "parameter '%s' requires an argument marked 'mut'"
                             parameter.name
                         else
                           Printf.sprintf
                             "parameter '%s' is read-only; remove 'mut' from this argument"
                             parameter.name);
                    if mutable_argument then
                      match Opal_semantic_syntax.place_path value with
                      | Some (local_name, local_span, path) -> (
                          match Hashtbl.find_opt environment local_name with
                          | Some binding
                            when (Opal_types.place_access
                                    ~root_mutable:(binding.local_kind = Mutable) binding.local_type
                                    path)
                                   .writable ->
                              mutable_places :=
                                (i, local_name, local_span, binding, path) :: !mutable_places
                          | Some binding when List.mem Step_deref path ->
                              ignore binding;
                              report ~code:"S0078" ~span:local_span
                                "a 'mut' argument cannot write through a read-only view"
                                ~notes:[ "take a 'mut view' to write through it" ]
                          | Some _ ->
                              report ~code:"S0042" ~span:local_span
                                "a 'mut' argument must be a mutable var"
                          | None ->
                              report ~code:"S0042" ~span:local_span
                                "a 'mut' argument must be a local mutable var")
                      | None ->
                          report ~code:"S0042" ~span:arg_span
                            "a 'mut' argument must be a mutable variable or a tuple element of one"
                  end)
                arguments;
              let rec referenced_locals expression =
                let own =
                  match Expression_table.find_opt local_references expression with
                  | Some local -> [ local.local_id ]
                  | None -> []
                in
                let children =
                  match expression with
                  | Grouped (value, _)
                  | Unary_negate (value, _)
                  | Unary (_, value, _)
                  | Convert (_, value, _, _)
                  | Mut_argument (value, _) ->
                      referenced_locals value
                  | Tuple_access (value, _, _)
                  | Array_length (value, _)
                  | Deref (value, _)
                  | Move_expression (value, _) ->
                      referenced_locals value
                  | View_expression v -> referenced_locals v.operand
                  | Slice_expression s ->
                      referenced_locals s.base
                      @ Option.fold ~none:[] ~some:referenced_locals s.lower
                      @ Option.fold ~none:[] ~some:referenced_locals s.upper
                  | Array_expression (elements, _) -> List.concat_map referenced_locals elements
                  | Array_repeat (value, count, _) ->
                      referenced_locals value @ referenced_locals count
                  | Index (array, position, _) ->
                      referenced_locals array @ referenced_locals position
                  | Tuple_expression (elements, _) -> List.concat_map referenced_locals elements
                  | Binary node -> referenced_locals node.left @ referenced_locals node.right
                  | Call (_, args, _) -> List.concat_map referenced_locals args
                  | Method_call m -> referenced_locals (method_expression m)
                  | Is_expression i -> referenced_locals i.is_operand
                  | Match_expression m -> referenced_locals (match_form m)
                  | Enum_literal e -> List.concat_map referenced_locals (enum_arguments e)
                  | If_expression conditional ->
                      List.concat_map
                        (fun branch ->
                          Option.fold ~none:[] ~some:referenced_locals branch.branch_condition
                          @ List.concat_map referenced_statement branch.branch_body
                          @ Option.fold ~none:[] ~some:referenced_locals branch.branch_result)
                        conditional.conditional_branches
                  | Loop_expression loop -> List.concat_map referenced_statement loop.loop_body
                  | _ -> []
                in
                List.sort_uniq compare (own @ children)
              and referenced_statement = function
                | Nested_function _ | Continue _ -> []
                | Return (value, _) -> Option.fold ~none:[] ~some:referenced_locals value
                | Expression (value, _) -> referenced_locals value
                | Define declaration ->
                    Option.fold ~none:[] ~some:referenced_locals declaration.binding_initializer
                | Assign assignment ->
                    (match Hashtbl.find_opt environment assignment.assignment_name with
                      | Some local -> [ local.local_id ]
                      | None -> [])
                    @ referenced_locals assignment.assignment_value
                | Define_pattern declaration -> referenced_locals declaration.pattern_initializer
                | Assign_place assignment ->
                    (match Opal_semantic_syntax.place_path assignment.place with
                      | Some (name, _, _) -> (
                          match Hashtbl.find_opt environment name with
                          | Some local -> [ local.local_id ]
                          | None -> [])
                      | None -> [])
                    @ referenced_locals assignment.place_value
                | Assign_tuple assignment -> referenced_locals assignment.tuple_value
                | Block (body, _) | Defer (body, _) | Loop_statement { loop_body = body; _ } ->
                    List.concat_map referenced_statement body
                | If_statement conditional ->
                    List.concat_map
                      (fun branch ->
                        Option.fold ~none:[] ~some:referenced_locals branch.branch_condition
                        @ List.concat_map referenced_statement branch.branch_body)
                      conditional.conditional_branches
                | Break transfer ->
                    Option.fold ~none:[] ~some:referenced_locals transfer.break_value
              in
              let overlaps = Opal_semantic_syntax.steps_overlap in
              let places = List.rev !mutable_places in
              List.iteri
                (fun position (_, _, local_span, binding, path) ->
                  List.iteri
                    (fun earlier (_, _, _, other, other_path) ->
                      if
                        earlier < position && other.local_id = binding.local_id
                        && overlaps path other_path
                      then
                        report ~code:"S0043" ~span:local_span
                          "the same variable cannot be passed as 'mut' more than once in a call")
                    places)
                places;
              (* An index that reads a variable passed as [mut] in the same call is a conflict. *)
              List.iteri
                (fun position (_, _, local_span, _, path) ->
                  let read =
                    List.concat_map
                      (function
                        | Step_index e -> referenced_locals e
                        | Step_field _ | Step_name _ | Step_deref -> [])
                      path
                  in
                  List.iteri
                    (fun other (_, _, _, binding, _) ->
                      if other <> position && List.mem binding.local_id read then
                        report ~code:"S0043" ~span:local_span
                          "an index cannot read a variable that is passed as 'mut' in the same call")
                    places)
                places;
              List.iter
                (fun (_, _, _, binding, path) ->
                  List.iteri
                    (fun i (is_mutable, value) ->
                      let conflicts =
                        (not is_mutable)
                        &&
                        match Opal_semantic_syntax.place_path value with
                        | Some (read_name, _, read_path) -> (
                            match Hashtbl.find_opt environment read_name with
                            | Some read ->
                                read.local_id = binding.local_id && overlaps path read_path
                            | None -> false)
                        | None -> List.mem binding.local_id (referenced_locals value)
                      in
                      if conflicts then
                        report ~code:"S0043"
                          ~span:(expression_span argument_array.(i))
                          ~notes:
                            [
                              Printf.sprintf "the mutable argument '%s' is supplied here"
                                binding.local_name;
                            ]
                          "the same variable cannot be mutated and read by two arguments in one \
                           call")
                    arguments)
                places;
              List.iter
                (fun (_, name, span, binding, path) ->
                  if not (List.mem Step_deref path) then begin
                    binding.assigned <- true;
                    emit_flow (Opal_flow.Write { id = binding.local_id; name; span })
                  end)
                places;
              if
                caller.declaration.permission = Pure
                && callee.declaration.permission = General_effects
                && not !checking_unreachable_branch
              then
                report ~code:"E0001" ~span
                  (Printf.sprintf "pure function '%s' cannot call effectful function '%s'"
                     caller.declaration.name name);
              Opal_semantic_const_eval.call ctx ~expression ~compile_time_argument
                ~expand_known_constants caller environment ~expr ~name ~span ~args ~arguments callee
          )
    in
    Expression_table.replace expression_types expr inferred;
    inferred
  (* [Name { field: value, ... }]: every field exactly once, each of the declared type. *)
  (* [value is .Variant(x, mut y)]: a [bool]. What the pattern names is bound to the data of the
     variant, for the block that follows and the right of an [and]. *)
  and is_test caller environment expr (i : is_expression) =
    let span = i.is_span in
    let mutable_test, operand =
      match i.is_operand with Mut_argument (x, _) -> (true, x) | x -> (false, x)
    in
    let boolean = Opal_types.Primitive Bool in
    let actual = expression caller environment operand in
    let pattern = i.is_pattern in
    match Opal_semantic_syntax.place_path operand with
    | None ->
        report ~code:"S0141" ~span
          ~notes:[ "bind the value to a name first" ]
          "'is' and 'match' test a variable or one of its fields";
        boolean
    | Some (root_name, _, steps) -> (
        let through_view, resolved =
          match Option.map Opal_nominal.unalias (Opal_types.resolve actual) with
          | Some (View (_, target)) -> (true, Some (Opal_nominal.unalias target))
          | other -> (false, other)
        in
        (* A view is looked through: the test reads the value it refers to. *)
        let operand =
          if through_view then begin
            let dereferenced = Deref (operand, span) in
            Option.iter
              (fun target ->
                Expression_table.replace expression_types dereferenced (Opal_types.Primitive target))
              resolved;
            dereferenced
          end
          else operand
        in
        let steps = if through_view then steps @ [ Step_deref ] else steps in
        match resolved with
        | Some (Named en) when Opal_nominal.find_enum en <> None -> (
            let _, variants = Option.get (Opal_nominal.find_enum en) in
            let found =
              let rec go index = function
                | [] -> None
                | (v : Opal_nominal.variant) :: rest ->
                    if v.variant_name = pattern.pattern_variant then Some (index, v)
                    else go (index + 1) rest
              in
              go 0 variants
            in
            match found with
            | None ->
                report ~code:"S0132" ~span:pattern.pattern_variant_span
                  (Printf.sprintf "enum '%s' has no variant '%s'" en pattern.pattern_variant);
                boolean
            | Some (variant_index, variant) ->
                let first_field = Opal_nominal.variant_first_element variants variant_index in
                let root = Hashtbl.find_opt environment root_name in
                if mutable_test then begin
                  let writable =
                    match root with
                    | Some root ->
                        (Opal_types.place_access ~root_mutable:(root.local_kind = Mutable)
                           root.local_type steps)
                          .writable
                    | None -> false
                  in
                  if not writable then
                    report ~code:"S0143" ~span
                      "'mut ... is' needs a var or a 'mut view' to write through"
                  else if not through_view then
                    Option.iter
                      (fun (root : local_info) ->
                        (* Writing through the names counts as writing the value. *)
                        root.assigned <- true;
                        emit_flow
                          (Opal_flow.Write { id = root.local_id; name = root.local_name; span }))
                      root
                end;
                (* The binders of the pattern, each with the index of its field. *)
                let bound =
                  let wrong what =
                    report ~code:"S0131" ~span:pattern.pattern_variant_span
                      (Printf.sprintf "variant '%s.%s' %s" en variant.variant_name what);
                    []
                  in
                  match pattern.pattern_payload with
                  | Pattern_unit -> []
                  | Pattern_positional binders ->
                      if not variant.variant_positional then
                        wrong "has named fields: write them as { name, ... }"
                      else if List.length binders <> List.length variant.variant_fields then
                        wrong
                          (Printf.sprintf "carries %d value(s), not %d"
                             (List.length variant.variant_fields)
                             (List.length binders))
                      else List.mapi (fun index b -> (index, b)) binders
                  | Pattern_fields (named, rest) ->
                      if variant.variant_positional || variant.variant_fields = [] then
                        wrong "has no named fields"
                      else begin
                        let seen = Hashtbl.create 4 in
                        let listed =
                          List.filter_map
                            (fun (field, b, field_span) ->
                              if Hashtbl.mem seen field then begin
                                report ~code:"S0109" ~span:field_span
                                  (Printf.sprintf "field '%s' is given twice" field);
                                None
                              end
                              else begin
                                Hashtbl.add seen field ();
                                match Opal_nominal.field_index variant.variant_fields field with
                                | Some (index, _) -> Some (index, b)
                                | None ->
                                    report ~code:"S0108" ~span:field_span
                                      (Printf.sprintf "variant '%s.%s' has no field '%s'" en
                                         variant.variant_name field);
                                    None
                              end)
                            named
                        in
                        let unnamed =
                          List.filter
                            (fun (f : Opal_nominal.field) -> not (Hashtbl.mem seen f.field_name))
                            variant.variant_fields
                        in
                        if unnamed <> [] && not rest then
                          report ~code:"S0125" ~span:pattern.pattern_variant_span
                            ~notes:[ "name every field, or end the pattern with '_'" ]
                            (Printf.sprintf "the pattern leaves out %s of '%s.%s'"
                               (String.concat ", "
                                  (List.map
                                     (fun (f : Opal_nominal.field) -> "'" ^ f.field_name ^ "'")
                                     unnamed))
                               en variant.variant_name);
                        listed
                      end
                in
                List.iteri
                  (fun index (f : Opal_nominal.field) ->
                    let bound_here =
                      List.exists
                        (fun (j, b) ->
                          j = index && match b with Bind _ -> true | Ignore _ -> false)
                        bound
                    in
                    if (not bound_here) && Opal_nominal.is_linear f.field_type then
                      report ~code:"S0126" ~span:pattern.pattern_variant_span
                        ~notes:[ "bind it to a name so it can be moved or consumed" ]
                        (Printf.sprintf "field '%s' of '%s.%s' is linear and cannot be dropped"
                           f.field_name en variant.variant_name))
                  variant.variant_fields;
                let bindings =
                  List.filter_map
                    (fun (index, b) ->
                      match b with
                      | Ignore _ -> None
                      | Bind { bind_name; bind_mutable; bind_span } ->
                          if bind_mutable && not mutable_test then
                            report ~code:"S0142" ~span:bind_span
                              ~notes:[ "write 'mut value is .Variant(mut x)'" ]
                              (Printf.sprintf "'mut %s' needs the test to be on a 'mut' value"
                                 bind_name);
                          let field = List.nth variant.variant_fields index in
                          let element = first_field + index in
                          let binding =
                            {
                              local_id = fresh_local_id ();
                              local_name = bind_name;
                              local_kind = (if bind_mutable then Mutable else Immutable);
                              local_type =
                                Opal_types.normalize (Opal_types.Primitive field.field_type);
                              initialized = true;
                              assigned = false;
                              used = false;
                              local_span = bind_span;
                              is_parameter = false;
                              constant_value = None;
                              constant_state = 0;
                            }
                          in
                          all_locals := binding :: !all_locals;
                          emit_flow
                            (Opal_flow.Declare
                               {
                                 id = binding.local_id;
                                 kind = (if bind_mutable then Opal_flow.Var else Opal_flow.Val);
                                 initialized = true;
                                 span = bind_span;
                               });
                          let alias_expr = Tuple_access (operand, element, span) in
                          Expression_table.replace expression_types alias_expr binding.local_type;
                          (match root with
                          | Some root_binding ->
                              Hashtbl.replace is_aliases binding.local_id
                                {
                                  alias_expr;
                                  alias_root = root_binding;
                                  alias_steps = steps @ [ Step_field element ];
                                }
                          | None -> ());
                          is_bindings := (bind_name, binding) :: !is_bindings;
                          Some (binding, element))
                    bound
                in
                Expression_table.replace is_results expr
                  {
                    is_enum = en;
                    is_variant = variant_index;
                    is_bound = bindings;
                    is_deref = through_view;
                  };
                boolean)
        | Some typ ->
            report ~code:"S0145" ~span
              (Printf.sprintf "'is' and 'match' need an enum, but the value has type %s"
                 (Opal_integer.type_to_string typ));
            boolean
        | None ->
            report ~code:"S0055" ~span "cannot test a value whose type is not known yet"
              ~notes:[ "add a type annotation to the value" ];
            boolean)
  (* [match e { ... }] becomes a chain of [is] tests over [e] (a hidden copy when [e] is not a
     place or is moved). The chain is a conditional that is [total] when every variant has an arm. *)
  and match_parts caller environment (m : match_expression) =
    let span = m.match_span in
    let scrutinee = m.match_scrutinee in
    let actual = expression caller environment scrutinee in
    let enum =
      let resolved =
        match Option.map Opal_nominal.unalias (Opal_types.resolve actual) with
        | Some (View (_, target)) -> Some (Opal_nominal.unalias target)
        | other -> other
      in
      match resolved with
      | Some (Named en) -> Option.map (fun (_, v) -> (en, v)) (Opal_nominal.find_enum en)
      | _ -> None
    in
    match enum with
    | None ->
        (match Opal_types.resolve actual with
        | Some typ ->
            report ~code:"S0145" ~span
              (Printf.sprintf "'match' needs an enum, but the value has type %s"
                 (Opal_integer.type_to_string typ))
        | None ->
            report ~code:"S0055" ~span "cannot match a value whose type is not known yet"
              ~notes:[ "add a type annotation to the value" ]);
        None
    | Some (en, variants) ->
        let is_place = Opal_semantic_syntax.place_path scrutinee <> None in
        let hidden = m.match_mode = Match_move || not is_place in
        if m.match_mode = Match_mutable && not is_place then
          report ~code:"S0141" ~span "'match mut' needs a variable or one of its fields";
        let temp_name = "_tuple" in
        let place = if hidden then Name (temp_name, span) else scrutinee in
        let temp =
          Define
            {
              binding_kind = Immutable;
              binding_name = temp_name;
              binding_name_span = span;
              binding_type = None;
              binding_initializer =
                Some
                  (if m.match_mode = Match_move then Move_expression (scrutinee, span)
                   else scrutinee);
              binding_span = span;
            }
        in
        let covered = Hashtbl.create 8 in
        let wildcard_seen = ref false in
        let had_error = ref false in
        let branches =
          List.map
            (fun arm ->
              if !wildcard_seen then (
                had_error := true;
                report ~code:"S0130" ~span:arm.arm_span
                  "this arm comes after '_', which already takes every remaining variant");
              match arm.arm_pattern with
              | None ->
                  wildcard_seen := true;
                  {
                    branch_condition = None;
                    branch_body = arm.arm_body;
                    branch_result = arm.arm_result;
                    branch_span = arm.arm_span;
                  }
              | Some pattern ->
                  if Hashtbl.mem covered pattern.pattern_variant then (
                    had_error := true;
                    report ~code:"S0130" ~span:pattern.pattern_variant_span
                      (Printf.sprintf "variant '%s' already has an arm" pattern.pattern_variant))
                  else Hashtbl.add covered pattern.pattern_variant ();
                  let operand =
                    if m.match_mode = Match_mutable then Mut_argument (place, span) else place
                  in
                  {
                    branch_condition =
                      Some
                        (Is_expression
                           {
                             is_operand = operand;
                             is_pattern = pattern;
                             is_span = pattern.pattern_variant_span;
                           });
                    branch_body = arm.arm_body;
                    branch_result = arm.arm_result;
                    branch_span = arm.arm_span;
                  })
            m.match_arms
        in
        let missing =
          List.filter
            (fun (v : Opal_nominal.variant) -> not (Hashtbl.mem covered v.variant_name))
            variants
        in
        if (not !wildcard_seen) && missing <> [] then (
          had_error := true;
          report ~code:"S0129" ~span
            ~notes:[ "add the missing arms or a '_' arm" ]
            (Printf.sprintf "this match does not cover %s of '%s'"
               (String.concat ", "
                  (List.map (fun (v : Opal_nominal.variant) -> "." ^ v.variant_name) missing))
               en));
        let conditional =
          {
            conditional_branches = branches;
            conditional_span = span;
            (* After an error the chain counts as complete, so only the real mistake is reported. *)
            conditional_total = !had_error || ((not !wildcard_seen) && missing = []);
          }
        in
        Some ((if hidden then [ temp ] else []), conditional)
  and match_expression caller environment (m : match_expression) =
    if m.match_is_statement then begin
      (* A statement match is analyzed by the statement checker, through [match_statements]. *)
      m.match_statements <- !match_hook caller environment m;
      Opal_types.Primitive Void
    end
    else
      match match_parts caller environment m with
      | None -> Opal_types.Variable (fresh ())
      | Some (defines, conditional) ->
          let chain = If_expression conditional in
          let resolved =
            if defines = [] then chain
            else
              If_expression
                {
                  conditional_branches =
                    [
                      {
                        branch_condition = None;
                        branch_body = defines;
                        branch_result = Some chain;
                        branch_span = m.match_span;
                      };
                    ];
                  conditional_span = m.match_span;
                  conditional_total = false;
                }
          in
          m.match_resolved <- Some resolved;
          expression caller environment resolved
  and struct_literal caller environment (literal : Opal_ast.struct_literal) =
    let span = literal.literal_span in
    match literal.literal_type with
    | None ->
        List.iter
          (fun (_, value, _) -> ignore (expression caller environment value))
          literal.literal_fields;
        let variable = Opal_types.Variable (fresh ()) in
        inferred_literals := (variable, literal, caller) :: !inferred_literals;
        variable
    | Some name -> (
        match Opal_nominal.find_struct name with
        | None ->
            report ~code:"S0107" ~span (Printf.sprintf "'%s' is not a struct" name);
            List.iter
              (fun (_, value, _) -> ignore (expression caller environment value))
              literal.literal_fields;
            Opal_types.Variable (fresh ())
        | Some fields ->
            let seen = Hashtbl.create 8 in
            List.iter
              (fun (field, value, field_span) ->
                let actual = expression caller environment value in
                if Hashtbl.mem seen field then
                  report ~code:"S0109" ~span:field_span
                    (Printf.sprintf "field '%s' is given twice" field)
                else Hashtbl.add seen field ();
                match Opal_nominal.field_index fields field with
                | None ->
                    report ~code:"S0108" ~span:field_span
                      (Printf.sprintf "struct '%s' has no field '%s'" name field)
                | Some (_, typ) ->
                    constrain ~code:"S0112" (expression_span value)
                      (Printf.sprintf "field '%s'" field)
                      actual
                      (Opal_types.normalize (Opal_types.Primitive typ)))
              literal.literal_fields;
            let missing =
              List.filter
                (fun (f : Opal_nominal.field) ->
                  (not (Hashtbl.mem seen f.field_name)) && f.field_default = None)
                fields
            in
            if missing <> [] then
              report ~code:"S0110" ~span
                (Printf.sprintf "struct '%s' needs %s" name
                   (String.concat ", "
                      (List.map (fun (f : Opal_nominal.field) -> "'" ^ f.field_name ^ "'") missing)));
            Opal_semantic_types.literal_extras ctx caller ~span name fields seen;
            Opal_types.Primitive (Named name))
  in
  (match_hook :=
     fun caller environment m ->
       match match_parts caller environment m with
       | None -> []
       | Some ([], conditional) -> [ If_statement conditional ]
       | Some (defines, conditional) ->
           [ Block (defines @ [ If_statement conditional ], m.match_span) ]);
  ctx.expression_hook := expression
