(* Literal typing defaults and literal range checks. *)
open Opal_ast
open Opal_semantic_context

let infer_defaults (ctx : Opal_semantic_context.t) =
  let { literals; float_variables; _ } = ctx in
  let literal_groups = Hashtbl.create 16 in
  List.iter
    (fun (variable, literal) ->
      let root = Opal_types.root variable in
      let id = Opal_types.root_id root in
      let previous = Option.value ~default:(root, []) (Hashtbl.find_opt literal_groups id) in
      Hashtbl.replace literal_groups id (fst previous, literal :: snd previous))
    !literals;
  Hashtbl.iter
    (fun _ (variable, group) ->
      if (Opal_types.root variable).binding = None then
        let inferred =
          match Opal_integer.default_type group with
          | Some typ -> typ
          | None -> if List.exists (fun x -> x.negative) group then Signed 128 else Unsigned 128
        in
        ignore (Opal_types.unify (Opal_types.Variable variable) (Opal_types.Primitive inferred)))
    literal_groups;
  List.iter
    (fun (variable, _) ->
      if (Opal_types.root variable).binding = None then
        ignore (Opal_types.unify (Opal_types.Variable variable) (Opal_types.Primitive F64)))
    !float_variables;
  ()

let check_float_literals (ctx : Opal_semantic_context.t) =
  let { report; float_variables; _ } = ctx in
  List.iter
    (fun (variable, literal) ->
      match Opal_types.resolve (Opal_types.Variable variable) with
      | Some ((F32 | F64) as typ) ->
          let invalid =
            try
              match typ with
              | F32 -> not (Opal_float.f32_finite (Opal_float.f32_bits literal.spelling))
              | F64 -> not (Opal_float.f64_finite (Opal_float.f64_bits literal.spelling))
              | _ -> true
            with Failure _ -> true
          in
          if invalid then
            report ~code:"F0001" ~span:literal.span
              ("floating-point literal is outside the finite range of "
             ^ Opal_integer.type_to_string typ)
      | Some typ ->
          report ~code:"T0003" ~span:literal.span
            ("floating-point literal cannot have type " ^ Opal_integer.type_to_string typ)
      | None -> ())
    !float_variables;
  ()

let check_unary_negation (ctx : Opal_semantic_context.t) =
  let { report; unary_constraints; _ } = ctx in
  List.iter
    (fun (term, span) ->
      match Opal_types.resolve term with
      | Some (Signed _ | Isize | F32 | F64) -> ()
      | Some typ ->
          report ~code:"T0002" ~span
            ("unary '-' requires a signed integer or float, found "
           ^ Opal_integer.type_to_string typ)
      | None -> ())
    !unary_constraints;
  ()

let check_integer_literals (ctx : Opal_semantic_context.t) =
  let { pointer_bits; report; literals; _ } = ctx in
  let effective_integer_type = Opal_semantic_type_rules.effective_integer_type ~pointer_bits in
  List.iter
    (fun (variable, literal) ->
      match Opal_types.resolve (Opal_types.Variable variable) with
      | Some typ -> (
          match effective_integer_type typ with
          | Some effective when not (Opal_integer.literal_fits effective literal) ->
              report ~code:"I0001" ~span:literal.span
                (Printf.sprintf "integer literal %s does not fit %s (valid range: %s)"
                   (Opal_integer.to_string literal) (Opal_integer.type_to_string typ)
                   (Opal_integer.range_string effective))
          | None ->
              report ~code:"T0003" ~span:literal.span
                ("integer literal cannot have type " ^ Opal_integer.type_to_string typ)
          | _ -> ())
      | None -> ())
    !literals;
  ()
