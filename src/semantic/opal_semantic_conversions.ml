(* Explicit conversion policies and compile-time conversion safety. *)
open Opal_ast
open Opal_semantic_context

let check (ctx : Opal_semantic_context.t) =
  let { pointer_bits; report; constant_references; conversion_constant_references; conversions; _ }
      =
    ctx
  in
  let is_integer = Opal_semantic_type_rules.is_integer in
  let is_float = Opal_semantic_type_rules.is_float in
  let resolved_type = Opal_semantic_type_rules.resolved_type in
  let effective_integer_type = Opal_semantic_type_rules.effective_integer_type ~pointer_bits in
  let effective_type = Opal_semantic_type_rules.effective_type ~pointer_bits in
  let integer_width = Opal_semantic_type_rules.integer_width ~pointer_bits in
  let type_width = Opal_semantic_type_rules.type_width ~pointer_bits in
  let float_precision = Opal_semantic_type_rules.float_precision in
  let integer_bounds = Opal_semantic_type_rules.integer_bounds ~pointer_bits in
  let expression_span = Opal_semantic_syntax.expression_span in
  let integer_constant, float_constant = Opal_semantic_constant_values.make ctx in
  let type_safe_conversion source destination =
    let source = effective_type source and destination = effective_type destination in
    if source = destination then true
    else
      match (integer_width source, integer_width destination) with
      | Some _, Some _ ->
          let sl, sh = integer_bounds source and dl, dh = integer_bounds destination in
          let compare_signed a b =
            let negative x = String.length x > 0 && x.[0] = '-' in
            let magnitude x = if negative x then String.sub x 1 (String.length x - 1) else x in
            if negative a <> negative b then if negative a then -1 else 1
            else
              let order = Opal_integer.compare (magnitude a) (magnitude b) in
              if negative a then -order else order
          in
          compare_signed sl dl >= 0 && compare_signed sh dh <= 0
      | _, Some _ when source = Bool -> true
      | _, Some _ when source = Char && (destination = Signed 32 || destination = Unsigned 32) ->
          true
      | Some sw, None when is_float destination -> sw <= float_precision destination
      | None, Some _ when is_float source -> false
      | None, None when source = F32 && destination = F64 -> true
      | _, None when source = Bool && is_float destination -> true
      | _, None when source = Char && (destination = F32 || destination = F64) -> true
      | _ -> false
  in
  let rec constant_integer_value = function
    | Integer literal -> Some (literal.negative, Opal_integer.literal_value literal)
    | Character (scalar, _) -> Some (false, string_of_int scalar)
    | Boolean (value, _) -> Some (false, if value then "1" else "0")
    | Grouped (inner, _) -> constant_integer_value inner
    | Unary_negate (inner, _) ->
        Option.map
          (fun (negative, digits) -> ((not negative) && digits <> "0", digits))
          (constant_integer_value inner)
    | Convert ((Safe_conversion | Wrap_conversion | Saturate_conversion), inner, _, _) ->
        constant_integer_value inner
    | Binary _ as expression -> integer_constant expression
    | (Name _ | Call _) as expression ->
        Option.bind
          (match Expression_table.find_opt constant_references expression with
          | Some x -> Some x
          | None -> Expression_table.find_opt conversion_constant_references expression)
          constant_integer_value
    | _ -> None
  in
  let exact_integer_float (negative, digits) destination =
    try
      let spelling = (if negative then "-" else "") ^ digits in
      let value = float_of_string spelling in
      let value =
        if destination = F32 then
          Int32.float_of_bits (Opal_float.f32_bits (Printf.sprintf "%.17g" value))
        else value
      in
      Float.is_finite value && Printf.sprintf "%.0f" value = spelling
    with _ -> false
  in
  let constant_conversion_is_safe source operand destination =
    let source = effective_type source and destination = effective_type destination in
    match constant_integer_value operand with
    | Some (negative, digits) -> (
        match effective_integer_type destination with
        | Some integer ->
            Opal_integer.literal_fits integer { negative; digits; span = expression_span operand }
        | None when is_float destination -> exact_integer_float (negative, digits) destination
        | None when destination = Char ->
            (not negative)
            && Opal_integer.compare digits "1114111" <= 0
            && not
                 (Opal_integer.compare digits "55296" >= 0
                 && Opal_integer.compare digits "57343" <= 0)
        | None when destination = Bool -> digits = "0" || ((not negative) && digits = "1")
        | _ -> false)
    | None -> (
        match float_constant operand with
        | Some value when is_float source && is_float destination ->
            if Float.is_nan value then false
            else
              let converted =
                if destination = F32 then
                  Int32.float_of_bits (Opal_float.f32_bits (Printf.sprintf "%.17g" value))
                else value
              in
              converted = value
        | Some value when is_float source -> (
            if not (Float.is_finite value) then false
            else
              match effective_integer_type destination with
              | Some integer ->
                  let truncated = Float.trunc value in
                  if truncated <> value then false
                  else
                    let negative = truncated < 0. in
                    let digits = Printf.sprintf "%.0f" (abs_float truncated) in
                    Opal_integer.literal_fits integer
                      { negative; digits; span = expression_span operand }
              | None when destination = Bool -> value = 0. || value = 1.
              | None when destination = Char ->
                  Float.trunc value = value
                  && value >= 0. && value <= 1114111.
                  && not (value >= 55296. && value <= 57343.)
              | _ -> false)
        | Some _ -> false
        | None -> false)
  in
  List.iter
    (fun (policy, source_term, operand, target_type, span) ->
      match resolved_type source_term with
      | None -> ()
      | Some source ->
          let numeric typ = is_integer typ || is_float typ in
          let valid =
            match policy with
            | Safe_conversion ->
                let by_type = type_safe_conversion source target_type in
                if by_type then true
                else
                  let constant =
                    constant_integer_value operand <> None || float_constant operand <> None
                  in
                  if constant && constant_conversion_is_safe source operand target_type then true
                  else if constant then (
                    report ~code:"T0026" ~span
                      (Printf.sprintf
                         "constant value cannot be converted from %s to %s without losing \
                          information"
                         (Opal_integer.type_to_string source)
                         (Opal_integer.type_to_string target_type));
                    false)
                  else (
                    report ~code:"T0022" ~span
                      (Printf.sprintf
                         "conversion from %s to %s is not guaranteed to preserve the value; use an \
                          explicit boundary policy"
                         (Opal_integer.type_to_string source)
                         (Opal_integer.type_to_string target_type));
                    false)
            | Wrap_conversion ->
                if is_integer source && is_integer target_type then true
                else (
                  report ~code:"T0023" ~span
                    "'wrap to' requires integer source and destination types";
                  false)
            | Saturate_conversion ->
                if numeric source && numeric target_type then true
                else (
                  report ~code:"T0024" ~span
                    "'saturate to' requires numeric source and destination types";
                  false)
            | Bits_conversion ->
                if
                  numeric source && numeric target_type
                  && type_width source = type_width target_type
                then true
                else (
                  report ~code:"T0025" ~span
                    "'bits to' requires numeric types with the same bit width";
                  false)
            | Try_conversion -> false
          in
          ignore valid)
    !conversions;
  ()
