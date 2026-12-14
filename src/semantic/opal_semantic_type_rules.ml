open Opal_ast

let is_integer = function Signed _ | Unsigned _ | Isize | Usize -> true | _ -> false
let is_float = function F32 | F64 -> true | _ -> false
let resolved_type term = Opal_types.resolve term

let effective_integer_type ~pointer_bits = function
  | Isize -> Some (Signed pointer_bits)
  | Usize -> Some (Unsigned pointer_bits)
  | (Signed _ | Unsigned _) as t -> Some t
  | _ -> None

let effective_type ~pointer_bits = function
  | Isize -> Signed pointer_bits
  | Usize -> Unsigned pointer_bits
  | typ -> typ

let integer_width ~pointer_bits = function
  | Signed n | Unsigned n -> Some n
  | Isize | Usize -> Some pointer_bits
  | _ -> None

let type_width ~pointer_bits = function
  | F32 -> Some 32
  | F64 -> Some 64
  | typ -> integer_width ~pointer_bits typ

let float_precision = function F32 -> 24 | F64 -> 53 | _ -> 0

let integer_bounds ~pointer_bits typ =
  match effective_integer_type ~pointer_bits (effective_type ~pointer_bits typ) with
  | Some typ ->
      let low, high = Opal_integer.bounds typ in
      (low, high)
  | None -> assert false
