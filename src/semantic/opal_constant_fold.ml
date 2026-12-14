(* Folds constant sub-expressions of the typed AST. *)
open Opal_ast

let make ~pointer_bits =
  let is_float = Opal_semantic_type_rules.is_float in
  let effective_type = function
    | Isize -> Signed pointer_bits
    | Usize -> Unsigned pointer_bits
    | typ -> typ
  in
  let int_value = function
    | Typed_integer (literal, _) -> Some (literal.negative, Opal_integer.literal_value literal)
    | _ -> None
  in
  let float_value typ = function
    | Typed_float (literal, _) -> (
        try
          Some
            (if typ = F32 then Int32.float_of_bits (Opal_float.f32_bits literal.spelling)
             else Int64.float_of_bits (Opal_float.f64_bits literal.spelling))
        with _ -> None)
    | Typed_float_constant (_, name, _) when name = "NAN" -> Some nan
    | Typed_float_constant (_, name, _) when name = "INFINITY" -> Some infinity
    | _ -> None
  in
  let make_float typ value span =
    let value = if typ = F32 then Int32.float_of_bits (Int32.bits_of_float value) else value in
    let spelling = Printf.sprintf (if typ = F32 then "%.9g" else "%.17g") value in
    Typed_float ({ spelling; hexadecimal = false; span }, typ)
  in
  let float_binary typ op left right =
    if typ = F32 then
      let a = Int32.bits_of_float left and b = Int32.bits_of_float right in
      Int32.float_of_bits (Opal_float.f32_binary op a b)
    else
      let a = Int64.bits_of_float left and b = Int64.bits_of_float right in
      Int64.float_of_bits (Opal_float.f64_binary op a b)
  in
  let compare_int (negative_a, a) (negative_b, b) =
    if negative_a <> negative_b then if negative_a then -1 else 1
    else
      let c = Opal_integer.compare a b in
      if negative_a then -c else c
  in
  let rec fold_constant expression =
    let compare_operator op comparison =
      match op with
      | Equal -> comparison = 0
      | Not_equal -> comparison <> 0
      | Less_than -> comparison < 0
      | Less_equal -> comparison <= 0
      | Greater_than -> comparison > 0
      | Greater_equal -> comparison >= 0
      | _ -> false
    in
    match expression with
    | Typed_unary_negate (operand, typ, span) -> (
        let operand = fold_constant operand in
        match operand with
        | Typed_integer (literal, _) ->
            Typed_integer
              ({ literal with negative = (not literal.negative) && literal.digits <> "0" }, typ)
        | Typed_float _ ->
            make_float typ (-.Option.value ~default:nan (float_value typ operand)) span
        | Typed_float_constant _ ->
            make_float typ (-.Option.value ~default:nan (float_value typ operand)) span
        | _ -> Typed_unary_negate (operand, typ, span))
    | Typed_unary (operator, operand, typ, span) -> (
        let operand = fold_constant operand in
        match (operator, operand) with
        | Logical_not, Typed_boolean (value, _) -> Typed_boolean (not value, span)
        | Bitwise_not, Typed_integer (literal, _) -> (
            let eff = effective_type typ in
            match eff with
            | Signed _ | Unsigned _ ->
                let result =
                  Opal_integer.fixed_not eff (literal.negative, Opal_integer.literal_value literal)
                in
                Typed_integer ({ result with span }, typ)
            | _ -> Typed_unary (operator, operand, typ, span))
        | _ -> Typed_unary (operator, operand, typ, span))
    | Typed_convert (policy, operand, target_type, span) ->
        let operand = fold_constant operand in
        let target = effective_type target_type in
        let literal negative digits =
          Typed_integer
            ( { negative = negative && digits <> "0"; digits = Opal_integer.normalize digits; span },
              target_type )
        in
        let signed_value text =
          ( String.length text > 0 && text.[0] = '-',
            if String.length text > 0 && text.[0] = '-' then
              String.sub text 1 (String.length text - 1)
            else text )
        in
        let integer_bounds typ =
          match typ with Signed _ | Unsigned _ -> Opal_integer.bounds typ | _ -> assert false
        in
        let clamp_integer (negative, digits) destination =
          let low, high = integer_bounds destination in
          let low_value = signed_value low and high_value = signed_value high in
          if compare_int (negative, digits) low_value < 0 then low_value
          else if compare_int (negative, digits) high_value > 0 then high_value
          else (negative, digits)
        in
        let bits_for_integer typ value = Opal_integer.to_fixed_bits (effective_type typ) value in
        let bits_as_integer destination bits =
          let value = Opal_integer.of_fixed_bits (effective_type destination) bits in
          Typed_integer ({ value with span }, target_type)
        in
        let source_integer = int_value operand in
        let source_float =
          Option.bind
            (match operand with
            | Typed_float (_, t) | Typed_float_constant (t, _, _) -> Some t
            | _ -> None)
            (fun typ -> float_value typ operand)
        in
        let exact_integer_as_float (negative, digits) typ =
          let spelling = (if negative then "-" else "") ^ digits in
          let value = try float_of_string spelling with _ -> infinity in
          let value =
            if typ = F32 then Int32.float_of_bits (Int32.bits_of_float value) else value
          in
          if (not (Float.is_finite value)) || Printf.sprintf "%.0f" value <> spelling then None
          else Some (make_float typ value span)
        in
        let target_integer = match target with Signed _ | Unsigned _ -> true | _ -> false in
        let result =
          match (policy, operand) with
          | Bits_conversion, Typed_integer (_, source_type) when target_integer ->
              Some
                (bits_as_integer target_type
                   (bits_for_integer source_type (Option.get source_integer)))
          | Bits_conversion, Typed_float (literal, source_type) when target_integer ->
              let bits =
                if source_type = F32 then
                  let value = Opal_float.f32_bits literal.spelling in
                  String.init 32 (fun i ->
                      if Int32.logand value (Int32.shift_left 1l (31 - i)) = 0l then '0' else '1')
                else
                  let value = Opal_float.f64_bits literal.spelling in
                  String.init 64 (fun i ->
                      if Int64.logand value (Int64.shift_left 1L (63 - i)) = 0L then '0' else '1')
              in
              Some (bits_as_integer target_type bits)
          | (Safe_conversion | Saturate_conversion), Typed_integer (_, _) when target_integer ->
              Option.map
                (fun value ->
                  let value =
                    if policy = Saturate_conversion then clamp_integer value target else value
                  in
                  literal (fst value) (snd value))
                source_integer
          | (Safe_conversion | Saturate_conversion), Typed_integer (_, _) when is_float target ->
              Option.bind source_integer (fun value ->
                  if policy = Safe_conversion then exact_integer_as_float value target
                  else
                    let spelling = (if fst value then "-" else "") ^ snd value in
                    let v =
                      try float_of_string spelling
                      with _ -> if fst value then neg_infinity else infinity
                    in
                    let v =
                      if target = F32 then Int32.float_of_bits (Int32.bits_of_float v) else v
                    in
                    if Float.is_infinite v then
                      let max =
                        if target = F32 then Int32.float_of_bits 0x7f7fffffl
                        else Int64.float_of_bits 0x7fefffffffffffffL
                      in
                      Some (make_float target (if v < 0. then -.max else max) span)
                    else Some (make_float target v span))
          | (Safe_conversion | Saturate_conversion), Typed_float (_, _) when target_integer ->
              Option.bind source_float (fun value ->
                  let low, high = integer_bounds target in
                  let low_value = signed_value low and high_value = signed_value high in
                  if policy = Safe_conversion then
                    if (not (Float.is_finite value)) || Float.trunc value <> value then None
                    else
                      let negative = value < 0. in
                      let digits = Printf.sprintf "%.0f" (abs_float value) in
                      let converted = (negative, digits) in
                      if compare_int converted low_value < 0 || compare_int converted high_value > 0
                      then None
                      else Some (literal negative digits)
                  else if Float.is_nan value then Some (literal false "0")
                  else if value = infinity then Some (literal (fst high_value) (snd high_value))
                  else if value = neg_infinity then Some (literal (fst low_value) (snd low_value))
                  else
                    let truncated = Float.trunc value in
                    let converted = (truncated < 0., Printf.sprintf "%.0f" (abs_float truncated)) in
                    let converted =
                      if compare_int converted low_value < 0 then low_value
                      else if compare_int converted high_value > 0 then high_value
                      else converted
                    in
                    Some (literal (fst converted) (snd converted)))
          | (Safe_conversion | Saturate_conversion), Typed_float (_, _) when is_float target ->
              Option.map
                (fun value ->
                  let max_f32 = Int32.float_of_bits 0x7f7fffffl in
                  let value =
                    if policy = Safe_conversion then value
                    else if Float.is_nan value then 0.
                    else if value = infinity then
                      if target = F32 then Int32.float_of_bits 0x7f7fffffl
                      else Int64.float_of_bits 0x7fefffffffffffffL
                    else if value = neg_infinity then
                      if target = F32 then Int32.float_of_bits 0xff7fffffl
                      else Int64.float_of_bits 0xffeffffffffffffL
                    else if target = F32 && value > max_f32 then max_f32
                    else if target = F32 && value < -.max_f32 then -.max_f32
                    else value
                  in
                  make_float target value span)
                source_float
          | (Safe_conversion | Saturate_conversion), Typed_float_constant (source_type, name, _)
            when target_integer || is_float target -> (
              let value =
                if name = "NAN" then nan
                else if name = "INFINITY" then infinity
                else if name = "NEG_INFINITY" then neg_infinity
                else nan
              in
              match policy with
              | Safe_conversion
                when is_float target && (source_type = target || (source_type = F32 && target = F64))
                ->
                  Some (make_float target value span)
              | Saturate_conversion when target_integer ->
                  let low, high = integer_bounds target in
                  let bound =
                    if value = neg_infinity then low else if value = infinity then high else "0"
                  in
                  let negative, digits = signed_value bound in
                  Some (literal negative digits)
              | Saturate_conversion when is_float target ->
                  let result =
                    if Float.is_nan value then 0.
                    else if value = neg_infinity then
                      if target = F32 then Int32.float_of_bits 0xff7fffffl
                      else Int64.float_of_bits 0xffeffffffffffffL
                    else if value = infinity then
                      if target = F32 then Int32.float_of_bits 0x7f7fffffl
                      else Int64.float_of_bits 0x7fefffffffffffffL
                    else value
                  in
                  Some (make_float target result span)
              | _ -> None)
          | Safe_conversion, Typed_character (scalar, _) when target_integer ->
              Some (literal false (string_of_int scalar))
          | Safe_conversion, Typed_boolean (value, _) when target_integer ->
              Some (literal false (if value then "1" else "0"))
          | Safe_conversion, Typed_integer (_, _) when target = Bool ->
              Option.map
                (fun (negative, digits) -> Typed_boolean ((not negative) && digits <> "0", span))
                source_integer
          | Safe_conversion, Typed_integer (_, _) when target = Char ->
              Option.bind source_integer (fun (negative, digits) ->
                  if negative then None
                  else try Some (Typed_character (int_of_string digits, span)) with _ -> None)
          | Safe_conversion, Typed_boolean (value, _) when is_float target ->
              Some (make_float target (if value then 1. else 0.) span)
          | Safe_conversion, Typed_character (value, _) when is_float target ->
              Some (make_float target (float_of_int value) span)
          | _ -> None
        in
        Option.value ~default:(Typed_convert (policy, operand, target_type, span)) result
    | Typed_binary (left, operator, right, typ, span) -> (
        let left = fold_constant left in
        match (operator, left) with
        | Logical_and, Typed_boolean (false, _) -> Typed_boolean (false, span)
        | Logical_or, Typed_boolean (true, _) -> Typed_boolean (true, span)
        | _ -> (
            let right = fold_constant right in
            let rebuilt = Typed_binary (left, operator, right, typ, span) in
            match (int_value left, int_value right) with
            | Some a, Some b ->
                let integer_result (negative, digits) =
                  Typed_integer ({ negative; digits; span }, typ)
                in
                let numeric_type =
                  effective_type (match left with Typed_integer (_, t) -> t | _ -> typ)
                in
                let result =
                  match (operator, numeric_type) with
                  | Add, (Signed _ | Unsigned _) ->
                      let n, d = Opal_integer.signed_add a b in
                      Some (integer_result (n, d))
                  | Subtract, (Signed _ | Unsigned _) ->
                      let n, d = Opal_integer.signed_sub a b in
                      Some (integer_result (n, d))
                  | Multiply, (Signed _ | Unsigned _) ->
                      let n, d = Opal_integer.signed_multiply a b in
                      Some (integer_result (n, d))
                  | Divide, (Signed _ | Unsigned _) ->
                      let (n, d), _ = Opal_integer.signed_divide a b in
                      Some (integer_result (n, d))
                  | Remainder, (Signed _ | Unsigned _) ->
                      let _, (n, d) = Opal_integer.signed_divide a b in
                      Some (integer_result (n, d))
                  | Bitwise_and, (Signed _ | Unsigned _) ->
                      let value = Opal_integer.fixed_bitwise numeric_type `And a b in
                      Some (Typed_integer ({ value with span }, typ))
                  | Bitwise_or, (Signed _ | Unsigned _) ->
                      let value = Opal_integer.fixed_bitwise numeric_type `Or a b in
                      Some (Typed_integer ({ value with span }, typ))
                  | Bitwise_xor, (Signed _ | Unsigned _) ->
                      let value = Opal_integer.fixed_bitwise numeric_type `Xor a b in
                      Some (Typed_integer ({ value with span }, typ))
                  | Shift_left, (Signed _ | Unsigned _) ->
                      let value = Opal_integer.fixed_shift numeric_type `Left a (snd b) in
                      Some (Typed_integer ({ value with span }, typ))
                  | Shift_right, (Signed _ | Unsigned _) ->
                      let value = Opal_integer.fixed_shift numeric_type `Right a (snd b) in
                      Some (Typed_integer ({ value with span }, typ))
                  | ( (Equal | Not_equal | Less_than | Less_equal | Greater_than | Greater_equal),
                      ((Signed _ | Unsigned _) as t) ) ->
                      let c =
                        if match t with Signed _ -> true | _ -> false then compare_int a b
                        else Opal_integer.compare (snd a) (snd b)
                      in
                      Some (Typed_boolean (compare_operator operator c, span))
                  | _ -> None
                in
                Option.value ~default:rebuilt result
            | _ -> (
                match (left, right) with
                | Typed_float _, _
                | Typed_float_constant _, _
                | _, Typed_float _
                | _, Typed_float_constant _ -> (
                    let operand_typ =
                      match left with
                      | Typed_float (_, t) | Typed_float_constant (t, _, _) -> t
                      | _ -> (
                          match right with
                          | Typed_float (_, t) | Typed_float_constant (t, _, _) -> t
                          | _ -> typ)
                    in
                    match (float_value operand_typ left, float_value operand_typ right) with
                    | Some a, Some b -> (
                        match operator with
                        | Add -> make_float operand_typ (float_binary operand_typ "+" a b) span
                        | Subtract -> make_float operand_typ (float_binary operand_typ "-" a b) span
                        | Multiply -> make_float operand_typ (float_binary operand_typ "*" a b) span
                        | Divide -> make_float operand_typ (float_binary operand_typ "/" a b) span
                        | Equal | Not_equal | Less_than | Less_equal | Greater_than | Greater_equal
                          ->
                            let answer =
                              if classify_float a = FP_nan || classify_float b = FP_nan then
                                operator = Not_equal
                              else
                                compare_operator operator
                                  (if a = b then 0
                                   else if a < b then -1
                                   else if a > b then 1
                                   else 99)
                            in
                            Typed_boolean (answer, span)
                        | _ -> rebuilt)
                    | _ -> rebuilt)
                | Typed_boolean (a, _), Typed_boolean (b, _) -> (
                    match operator with
                    | Logical_and -> Typed_boolean (a && b, span)
                    | Logical_or -> Typed_boolean (a || b, span)
                    | Equal -> Typed_boolean (a = b, span)
                    | Not_equal -> Typed_boolean (a <> b, span)
                    | _ -> rebuilt)
                | Typed_character (a, _), Typed_character (b, _) -> (
                    match operator with
                    | Equal | Not_equal | Less_than | Less_equal | Greater_than | Greater_equal ->
                        Typed_boolean (compare_operator operator (Int.compare a b), span)
                    | _ -> rebuilt)
                | _ -> rebuilt)))
    | other -> other
  in
  fold_constant
