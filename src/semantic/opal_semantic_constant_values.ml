(* Compile-time integer and floating-point value extraction from expressions. *)
open Opal_ast
open Opal_semantic_context

let make (ctx : Opal_semantic_context.t) =
  let { expression_types; constant_references; conversion_constant_references; _ } = ctx in
  let rec integer_constant = function
    | Integer literal -> Some (literal.negative, Opal_integer.literal_value literal)
    | Grouped (inner, _) -> integer_constant inner
    | Unary_negate (inner, _) ->
        Option.map
          (fun (negative, value) -> ((not negative) && value <> "0", value))
          (integer_constant inner)
    | Binary node -> (
        match (integer_constant node.left, integer_constant node.right) with
        | Some a, Some b -> (
            try
              Some
                (match node.operator with
                | Add -> Opal_integer.signed_add a b
                | Subtract -> Opal_integer.signed_sub a b
                | Multiply -> Opal_integer.signed_multiply a b
                | Divide -> fst (Opal_integer.signed_divide a b)
                | Remainder -> snd (Opal_integer.signed_divide a b)
                | _ -> raise Exit)
            with _ -> None)
        | _ -> None)
    | (Name _ | Call _) as expression ->
        Option.bind
          (match Expression_table.find_opt constant_references expression with
          | Some x -> Some x
          | None -> Expression_table.find_opt conversion_constant_references expression)
          integer_constant
    | _ -> None
  in
  let rec float_constant = function
    | (Float _ | Binary _ | Grouped _ | Unary_negate _ | Name _ | Call _) as expression -> (
        match Expression_table.find_opt expression_types expression with
        | Some term when Opal_types.resolve term = Some Bool -> None
        | _ -> (
            let typ =
              match Expression_table.find_opt expression_types expression with
              | Some term -> (
                  match Opal_types.resolve term with Some ((F32 | F64) as typ) -> typ | _ -> F64)
              | None -> F64
            in
            let from_spelling spelling =
              try
                Some
                  (if typ = F32 then Int32.float_of_bits (Opal_float.f32_bits spelling)
                   else Int64.float_of_bits (Opal_float.f64_bits spelling))
              with _ -> None
            in
            let precise_binary operator left right =
              let code =
                match operator with
                | Add -> "+"
                | Subtract -> "-"
                | Multiply -> "*"
                | Divide -> "/"
                | _ -> "?"
              in
              if code = "?" then None
              else if typ = F32 then
                Some
                  (Int32.float_of_bits
                     (Opal_float.f32_binary code (Int32.bits_of_float left)
                        (Int32.bits_of_float right)))
              else
                Some
                  (Int64.float_of_bits
                     (Opal_float.f64_binary code (Int64.bits_of_float left)
                        (Int64.bits_of_float right)))
            in
            match expression with
            | Float literal -> from_spelling literal.spelling
            | Grouped (inner, _) -> float_constant inner
            | Unary_negate (inner, _) -> Option.map ( ~-. ) (float_constant inner)
            | Binary node -> (
                match (float_constant node.left, float_constant node.right) with
                | Some left, Some right -> precise_binary node.operator left right
                | _ -> None)
            | (Name _ | Call _) as expr ->
                Option.bind
                  (match Expression_table.find_opt constant_references expr with
                  | Some x -> Some x
                  | None -> Expression_table.find_opt conversion_constant_references expr)
                  float_constant
            | _ -> None))
    | Float_constant (_, name, _) ->
        if name = "INFINITY" then Some infinity
        else if name = "NAN" then Some nan
        else if name = "NEG_INFINITY" then Some neg_infinity
        else None
    | _ -> None
  in
  (integer_constant, float_constant)
