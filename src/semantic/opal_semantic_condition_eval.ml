(* Shared evaluation of compile-time boolean conditions and signed comparisons. *)
open Opal_ast

(* Compares two signed integers given as (negative, magnitude). *)
let compare_signed (a_negative, a_magnitude) (b_negative, b_magnitude) =
  if a_negative <> b_negative then if a_negative then -1 else 1
  else
    let order = Opal_integer.compare a_magnitude b_magnitude in
    if a_negative then -order else order

let is_comparison = function
  | Equal | Not_equal | Less_than | Less_equal | Greater_than | Greater_equal -> true
  | _ -> false

let comparison_holds operator order =
  match operator with
  | Equal -> order = 0
  | Not_equal -> order <> 0
  | Less_than -> order < 0
  | Less_equal -> order <= 0
  | Greater_than -> order > 0
  | Greater_equal -> order >= 0
  | _ -> false

let float_comparison_holds operator left right =
  if classify_float left = FP_nan || classify_float right = FP_nan then operator = Not_equal
  else
    match operator with
    | Equal -> left = right
    | Not_equal -> left <> right
    | Less_than -> left < right
    | Less_equal -> left <= right
    | Greater_than -> left > right
    | Greater_equal -> left >= right
    | _ -> false

(* Evaluates [expression] to a boolean when it is a compile-time constant. [lookup] resolves names
   and calls to the expression they stand for, [integer] folds an operand to a signed integer, and
   [floating] folds an operand to a float (used only when both operands are not integers). *)
let evaluate ~lookup ~integer ?(floating = fun _ -> None) expression =
  let rec go expression =
    match expression with
    | Boolean (value, _) -> Some value
    | Grouped (inner, _) -> go inner
    | Unary (Logical_not, inner, _) -> Option.map not (go inner)
    | Name _ | Call _ -> Option.bind (lookup expression) go
    | Binary node when node.operator = Logical_and -> (
        match go node.left with
        | Some false -> Some false
        | Some true -> go node.right
        | None -> None)
    | Binary node when node.operator = Logical_or -> (
        match go node.left with
        | Some true -> Some true
        | Some false -> go node.right
        | None -> None)
    | Binary node when is_comparison node.operator -> (
        match (integer node.left, integer node.right) with
        | Some left, Some right -> Some (comparison_holds node.operator (compare_signed left right))
        | _ -> (
            match (floating node.left, floating node.right) with
            | Some left, Some right -> Some (float_comparison_holds node.operator left right)
            | _ -> None))
    | _ -> None
  in
  go expression
