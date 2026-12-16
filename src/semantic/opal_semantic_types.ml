(* Checks the [struct] and [type] declarations of a program. *)
open Opal_ast

let check (ctx : Opal_semantic_context.t) (declarations : Opal_nominal.declaration list) =
  let declarations =
    List.filter (function Opal_nominal.Private_method _ -> false | _ -> true) declarations
  in
  let { Opal_semantic_context.report; warn; _ } = ctx in
  let declared = Hashtbl.create 16 in
  let span_of = function
    | Opal_nominal.Alias { span; _ }
    | Opal_nominal.Struct { span; _ }
    | Opal_nominal.Enum { span; _ } ->
        span
    | Opal_nominal.Private_method _ -> assert false
  in
  let name_of = function
    | Opal_nominal.Alias { name; _ }
    | Opal_nominal.Struct { name; _ }
    | Opal_nominal.Enum { name; _ } ->
        name
    | Opal_nominal.Private_method name -> name
  in
  List.iter
    (fun declaration ->
      let name = name_of declaration in
      if Hashtbl.mem declared name then
        report ~code:"S0113" ~span:(span_of declaration)
          (Printf.sprintf "type '%s' is declared twice" name)
      else Hashtbl.add declared name ();
      let pascal =
        name <> "" && name.[0] >= 'A' && name.[0] <= 'Z' && String.for_all (fun c -> c <> '_') name
      in
      if not pascal then
        warn ~span:(span_of declaration)
          (Printf.sprintf "type name '%s' does not follow the GEMlang PascalCase standard" name))
    declarations;
  (* Every named type a type mentions must exist. *)
  let rec known span = function
    | Named name ->
        if Opal_nominal.find name = None then
          report ~code:"S0114" ~span (Printf.sprintf "unknown type '%s'" name)
    | Tuple elements -> List.iter (known span) elements
    | Array (_, element)
    | Slice (_, element)
    | View (_, element)
    | Mmio (_, element)
    | Raw_pointer (_, element)
    | Array_pending (_, element) ->
        known span element
    | _ -> ()
  in
  (* By-value containment: a type that holds itself has no finite size. Views, slices and raw
     pointers are the indirections that make a recursive type possible. *)
  let rec contains stack = function
    | Named name when List.mem name stack -> Some name
    | Named name -> (
        match Opal_nominal.find name with
        | Some (Opal_nominal.Alias { target; _ }) -> contains (name :: stack) target
        | Some (Opal_nominal.Struct { fields; _ }) ->
            List.find_map
              (fun (f : Opal_nominal.field) -> contains (name :: stack) f.field_type)
              fields
        | Some (Opal_nominal.Enum { variants; _ }) ->
            List.find_map
              (fun (v : Opal_nominal.variant) ->
                List.find_map
                  (fun (f : Opal_nominal.field) -> contains (name :: stack) f.field_type)
                  v.variant_fields)
              variants
        | Some (Opal_nominal.Private_method _) | None -> None)
    | Tuple elements -> List.find_map (contains stack) elements
    | Array (_, element) | Array_pending (_, element) -> contains stack element
    | _ -> None
  in
  List.iter
    (function
      | Opal_nominal.Alias { name; target; span } as declaration ->
          known span target;
          if contains [ name ] target <> None && Hashtbl.mem declared name then
            report ~code:"S0116" ~span
              (Printf.sprintf "type '%s' is defined in terms of itself" (name_of declaration))
      | Opal_nominal.Struct { name; fields; span; _ } ->
          if fields = [] then
            report ~code:"S0117" ~span (Printf.sprintf "struct '%s' needs at least one field" name);
          let seen = Hashtbl.create 8 in
          List.iter
            (fun (f : Opal_nominal.field) ->
              known f.field_span f.field_type;
              if Hashtbl.mem seen f.field_name then
                report ~code:"S0115" ~span:f.field_span
                  (Printf.sprintf "struct '%s' has the field '%s' twice" name f.field_name)
              else Hashtbl.add seen f.field_name ();
              if contains [ name ] f.field_type <> None then
                report ~code:"S0116" ~span:f.field_span
                  ~notes:
                    [
                      "a recursive type needs an indirection: a 'view', or integer indices into a \
                       slice";
                    ]
                  (Printf.sprintf "struct '%s' contains itself by value" name))
            fields
      | Opal_nominal.Enum { name; underlying; variants; span } ->
          if variants = [] then
            report ~code:"S0139" ~span (Printf.sprintf "enum '%s' needs at least one variant" name);
          let simple = Opal_nominal.enum_is_simple variants in
          (match underlying with
          | Some (Unsigned _ | Signed _) | None -> ()
          | Some _ ->
              report ~code:"S0138" ~span
                (Printf.sprintf "the underlying type of enum '%s' must be an integer type" name));
          if underlying <> None && not simple then
            report ~code:"S0138" ~span
              (Printf.sprintf "enum '%s' carries data, so it cannot name an underlying type" name);
          let seen_variants = Hashtbl.create 8 and seen_values = Hashtbl.create 8 in
          List.iter2
            (fun (v : Opal_nominal.variant) value ->
              if Hashtbl.mem seen_variants v.variant_name then
                report ~code:"S0134" ~span:v.variant_span
                  (Printf.sprintf "enum '%s' has the variant '%s' twice" name v.variant_name)
              else Hashtbl.add seen_variants v.variant_name ();
              if v.variant_discriminant <> None && not simple then
                report ~code:"S0136" ~span:v.variant_span
                  ~notes:
                    [ "explicit discriminants are only for an enum whose variants carry no data" ]
                  (Printf.sprintf "variant '%s' has a discriminant, but enum '%s' carries data"
                     v.variant_name name);
              if simple then
                if Hashtbl.mem seen_values value then
                  report ~code:"S0137" ~span:v.variant_span
                    (Printf.sprintf "variant '%s' repeats the discriminant %d" v.variant_name value)
                else Hashtbl.add seen_values value ();
              let seen_fields = Hashtbl.create 4 in
              List.iter
                (fun (f : Opal_nominal.field) ->
                  known f.field_span f.field_type;
                  if Hashtbl.mem seen_fields f.field_name then
                    report ~code:"S0115" ~span:f.field_span
                      (Printf.sprintf "variant '%s' has the field '%s' twice" v.variant_name
                         f.field_name)
                  else Hashtbl.add seen_fields f.field_name ();
                  if contains [ name ] f.field_type <> None then
                    report ~code:"S0116" ~span:f.field_span
                      ~notes:
                        [
                          "a recursive type needs an indirection: a 'view', or integer indices \
                           into a slice";
                        ]
                      (Printf.sprintf "enum '%s' contains itself by value" name))
                v.variant_fields)
            variants
            (Opal_nominal.enum_discriminants variants)
      | Opal_nominal.Private_method _ -> ())
    declarations

(* Code inside the methods of a struct (their path starts at the struct) may see its [priv] parts. *)
let inside (caller : Opal_semantic_context.function_info) name =
  let owner =
    match caller.declaration.parent_path with first :: _ -> first | [] -> caller.declaration.name
  in
  String.starts_with ~prefix:(name ^ ".") owner

(* What a struct literal must also satisfy: a field it leaves out takes its default, which is
   checked (with no locals in sight) against the field type, and a [priv] field closes the literal
   to everyone but the struct's own methods. *)
let literal_extras (ctx : Opal_semantic_context.t) caller ~span name fields seen =
  let { Opal_semantic_context.report; constrain; expression_hook; _ } = ctx in
  List.iter
    (fun (f : Opal_nominal.field) ->
      match f.field_default with
      | Some default when not (Hashtbl.mem seen f.field_name) ->
          let actual = !expression_hook caller (Hashtbl.create 1) default in
          constrain ~code:"S0112"
            (Opal_semantic_syntax.expression_span default)
            (Printf.sprintf "the default of field '%s'" f.field_name)
            actual
            (Opal_types.normalize (Opal_types.Primitive f.field_type))
      | _ -> ())
    fields;
  if
    List.exists (fun (f : Opal_nominal.field) -> f.field_private) fields && not (inside caller name)
  then
    report ~code:"S0118" ~span
      ~notes:[ "a struct with a 'priv' field can only be built by its own methods" ]
      (Printf.sprintf "struct '%s' has private fields and cannot be built here" name)

(* [Type.Variant(...)] and [.Variant(...)]: the variant exists, carries what the literal gives it,
   and each value has the type of its field. *)
let check_variant (ctx : Opal_semantic_context.t) ~span name variants (e : enum_literal) =
  let { Opal_semantic_context.report; constrain; expression_types; _ } = ctx in
  match
    List.find_opt (fun (v : Opal_nominal.variant) -> v.variant_name = e.enum_variant) variants
  with
  | None ->
      report ~code:"S0132" ~span
        (Printf.sprintf "enum '%s' has no variant '%s'" name e.enum_variant)
  | Some v -> (
      let give ~field value (f : Opal_nominal.field) =
        match Opal_semantic_context.Expression_table.find_opt expression_types value with
        | Some actual ->
            constrain ~code:"S0112"
              (Opal_semantic_syntax.expression_span value)
              (Printf.sprintf "%s of '%s.%s'" field name v.variant_name)
              actual
              (Opal_types.normalize (Opal_types.Primitive f.field_type))
        | None -> ()
      in
      let wrong what =
        report ~code:"S0131" ~span (Printf.sprintf "variant '%s.%s' %s" name v.variant_name what)
      in
      match (e.enum_payload, v.variant_fields, v.variant_positional) with
      | Payload_none, [], _ -> ()
      | Payload_none, _, _ -> wrong "needs its data"
      | (Payload_positional _ | Payload_named _), [], _ -> wrong "carries no data"
      | Payload_positional values, fields, true ->
          if List.length values <> List.length fields then
            wrong
              (Printf.sprintf "carries %d value(s), not %d" (List.length fields)
                 (List.length values))
          else
            List.iteri
              (fun i (value, f) -> give ~field:(Printf.sprintf "value %d" (i + 1)) value f)
              (List.combine values fields)
      | Payload_named values, fields, false ->
          let seen = Hashtbl.create 4 in
          List.iter
            (fun (field, value, field_span) ->
              if Hashtbl.mem seen field then
                report ~code:"S0109" ~span:field_span
                  (Printf.sprintf "field '%s' is given twice" field)
              else Hashtbl.add seen field ();
              match Opal_nominal.field_index fields field with
              | None ->
                  report ~code:"S0108" ~span:field_span
                    (Printf.sprintf "variant '%s.%s' has no field '%s'" name v.variant_name field)
              | Some (_, _) ->
                  give
                    ~field:(Printf.sprintf "field '%s'" field)
                    value
                    (List.find (fun (f : Opal_nominal.field) -> f.field_name = field) fields))
            values;
          let missing =
            List.filter (fun (f : Opal_nominal.field) -> not (Hashtbl.mem seen f.field_name)) fields
          in
          if missing <> [] then
            report ~code:"S0110" ~span
              (Printf.sprintf "variant '%s.%s' needs %s" name v.variant_name
                 (String.concat ", "
                    (List.map (fun (f : Opal_nominal.field) -> "'" ^ f.field_name ^ "'") missing)))
      | Payload_positional _, _, false -> wrong "has named fields: write them as { name: value }"
      | Payload_named _, _, true -> wrong "has positional data: write it as (a, b)")

(* The [.{ ... }] literals: once inference has bound their type from the context, check their
   fields like a named literal. A literal can sit inside another, so repeat until nothing
   changes. *)
let resolve_inferred (ctx : Opal_semantic_context.t) =
  let {
    Opal_semantic_context.report;
    constrain;
    expression_types;
    inferred_literals;
    inferred_variants;
    _;
  } =
    ctx
  in
  let pending = ref (List.rev !inferred_literals) in
  let pending_variants = ref (List.rev !inferred_variants) in
  let progress = ref true in
  while !progress && (!pending <> [] || !pending_variants <> []) do
    progress := false;
    pending_variants :=
      List.filter
        (fun (term, (e : enum_literal), _caller) ->
          match Option.map Opal_nominal.unalias (Opal_types.resolve term) with
          | Some (Named name) when Opal_nominal.find_enum name <> None ->
              progress := true;
              check_variant ctx ~span:e.enum_span name
                (snd (Option.get (Opal_nominal.find_enum name)))
                e;
              false
          | _ -> true)
        !pending_variants;
    pending :=
      List.filter
        (fun (term, (literal : struct_literal), caller) ->
          let found =
            match Option.map Opal_nominal.unalias (Opal_types.resolve term) with
            | Some (Named name) ->
                Option.map (fun fields -> (name, fields)) (Opal_nominal.find_struct name)
            | _ -> None
          in
          match found with
          | None -> true
          | Some (name, fields) ->
              progress := true;
              let seen = Hashtbl.create 8 in
              List.iter
                (fun (field, value, field_span) ->
                  if Hashtbl.mem seen field then
                    report ~code:"S0109" ~span:field_span
                      (Printf.sprintf "field '%s' is given twice" field)
                  else Hashtbl.add seen field ();
                  match Opal_nominal.field_index fields field with
                  | None ->
                      report ~code:"S0108" ~span:field_span
                        (Printf.sprintf "struct '%s' has no field '%s'" name field)
                  | Some (_, typ) -> (
                      match
                        Opal_semantic_context.Expression_table.find_opt expression_types value
                      with
                      | Some actual ->
                          constrain ~code:"S0112"
                            (Opal_semantic_syntax.expression_span value)
                            (Printf.sprintf "field '%s'" field)
                            actual
                            (Opal_types.normalize (Opal_types.Primitive typ))
                      | None -> ()))
                literal.literal_fields;
              let missing =
                List.filter
                  (fun (f : Opal_nominal.field) ->
                    (not (Hashtbl.mem seen f.field_name)) && f.field_default = None)
                  fields
              in
              if missing <> [] then
                report ~code:"S0110" ~span:literal.literal_span
                  (Printf.sprintf "struct '%s' needs %s" name
                     (String.concat ", "
                        (List.map
                           (fun (f : Opal_nominal.field) -> "'" ^ f.field_name ^ "'")
                           missing)));
              literal_extras ctx caller ~span:literal.literal_span name fields seen;
              false)
        !pending
  done;
  List.iter
    (fun (_, (literal : struct_literal), _) ->
      report ~code:"S0111" ~span:literal.literal_span
        "the type of '.{ ... }' is not known here; name the struct or annotate the value")
    !pending;
  List.iter
    (fun (_, (e : enum_literal), _) ->
      report ~code:"S0111" ~span:e.enum_span
        (Printf.sprintf "the type of '.%s' is not known here; name the enum or annotate the value"
           e.enum_variant))
    !pending_variants
