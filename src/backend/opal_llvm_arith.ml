(* Arithmetic, comparison and bitwise instructions, including the overflow,
   division and shift checks of checked builds. Operands arrive already
   evaluated; each function returns the operand holding the result. *)
open Opal_llvm_text
module State = Opal_llvm_state

let pointer_bits (st : State.t) = Opal_target.pointer_bits st.target

let negate (st : State.t) typ (value : operand) =
  let ty = llvm_type st.target typ in
  let dst = State.fresh st in
  (match typ with
  | Opal_ir.F32 | Opal_ir.F64 -> instruction st.out "%s = fneg %s %s" dst ty value.name
  | (Opal_ir.Signed _ | Opal_ir.Isize) when st.runtime_checks ->
      let width = match typ with Opal_ir.Signed n -> n | _ -> pointer_bits st in
      let wide = wide_integer_type width in
      let extended = State.fresh st in
      let negated = State.fresh st in
      let reduced = State.fresh st in
      let restored = State.fresh st in
      let overflow = State.fresh st in
      instruction st.out "%s = sext %s %s to %s" extended ty value.name wide;
      instruction st.out "%s = sub %s 0, %s" negated wide extended;
      instruction st.out "%s = trunc %s %s to %s" reduced wide negated ty;
      instruction st.out "%s = sext %s %s to %s" restored ty reduced wide;
      compare_integers st.out ~dst:overflow "ne" wide restored negated;
      State.trap_if st overflow;
      instruction st.out "%s = trunc %s %s to %s" dst wide negated ty
  | _ -> instruction st.out "%s = sub %s 0, %s" dst ty value.name);
  operand ty dst

let unary (st : State.t) operator typ (value : operand) =
  let dst = State.fresh st in
  (match operator with
  | Opal_ir.Bitwise_not ->
      instruction st.out "%s = xor %s %s, -1" dst (llvm_type st.target typ) value.name
  | Opal_ir.Logical_not -> instruction st.out "%s = xor i1 %s, true" dst value.name);
  operand (llvm_type st.target typ) dst

let comparison_predicate operator ~floating ~signed =
  match operator with
  | Opal_ir.Equal -> if floating then "oeq" else "eq"
  | Opal_ir.Not_equal -> if floating then "une" else "ne"
  | Opal_ir.Less_than -> if floating then "olt" else if signed then "slt" else "ult"
  | Opal_ir.Less_equal -> if floating then "ole" else if signed then "sle" else "ule"
  | Opal_ir.Greater_than -> if floating then "ogt" else if signed then "sgt" else "ugt"
  | Opal_ir.Greater_equal -> if floating then "oge" else if signed then "sge" else "uge"
  | _ -> invalid_arg "comparison_predicate: not a comparison"

(* Division and remainder trap on a zero divisor and, for signed types, on MIN / -1. *)
let check_division (st : State.t) ~operand_type ~signed ~width (lhs : operand) (rhs : operand) =
  let zero = State.fresh st in
  compare_integers st.out ~dst:zero "eq" operand_type rhs.name "0";
  if signed then begin
    let minimum = "-" ^ Opal_integer.power_of_two (width - 1) in
    let is_min = State.fresh st in
    let is_neg_one = State.fresh st in
    let overflow = State.fresh st in
    let invalid = State.fresh st in
    compare_integers st.out ~dst:is_min "eq" operand_type lhs.name minimum;
    compare_integers st.out ~dst:is_neg_one "eq" operand_type rhs.name "-1";
    instruction st.out "%s = and i1 %s, %s" overflow is_min is_neg_one;
    instruction st.out "%s = or i1 %s, %s" invalid zero overflow;
    State.trap_if st invalid
  end
  else State.trap_if st zero

(* Shifts by the operand width or more are defined: they yield 0 (or the sign for
   arithmetic right shifts) and trap in checked builds. *)
let shift (st : State.t) ~dst ~opname ~operand_type ~operator ~signed ~width ~right_type
    (lhs : operand) (rhs : operand) =
  let shift_type = llvm_type st.target right_type in
  let count = rhs.name in
  let too_large = State.fresh st in
  compare_integers st.out ~dst:too_large "uge" shift_type count (string_of_int width);
  State.trap_if st too_large;
  let shift_count =
    if shift_type = operand_type then count
    else begin
      let cast_name = State.fresh st in
      let source_width =
        try int_of_string (String.sub shift_type 1 (String.length shift_type - 1)) with _ -> width
      in
      let cast_op = if source_width > width then "trunc" else "zext" in
      instruction st.out "%s = %s %s %s to %s" cast_name cast_op shift_type count operand_type;
      cast_name
    end
  in
  let computed = State.fresh st in
  instruction st.out "%s = %s %s %s, %s" computed opname operand_type lhs.name shift_count;
  let fallback =
    if operator = Opal_ir.Shift_right && signed then begin
      let sign = State.fresh st in
      instruction st.out "%s = ashr %s %s, %d" sign operand_type lhs.name (width - 1);
      sign
    end
    else "0"
  in
  select st.out ~dst too_large operand_type fallback computed

(* Add, subtract and multiply are computed in a type twice as wide; the result traps when it does not round-trip. *)
let checked_arithmetic (st : State.t) ~dst ~opname ~operand_type ~signed ~width (lhs : operand)
    (rhs : operand) =
  let wide = wide_integer_type width in
  let extend = if signed then "sext" else "zext" in
  let lhs_w = State.fresh st in
  let rhs_w = State.fresh st in
  let result_w = State.fresh st in
  let narrow = State.fresh st in
  let restored = State.fresh st in
  let overflow = State.fresh st in
  instruction st.out "%s = %s %s %s to %s" lhs_w extend operand_type lhs.name wide;
  instruction st.out "%s = %s %s %s to %s" rhs_w extend operand_type rhs.name wide;
  instruction st.out "%s = %s %s %s, %s" result_w opname wide lhs_w rhs_w;
  instruction st.out "%s = trunc %s %s to %s" narrow wide result_w operand_type;
  instruction st.out "%s = %s %s %s to %s" restored extend operand_type narrow wide;
  compare_integers st.out ~dst:overflow "ne" wide restored result_w;
  State.trap_if st overflow;
  instruction st.out "%s = trunc %s %s to %s" dst wide result_w operand_type

(* Non-short-circuit binary operators. *)
let binary (st : State.t) ~operator ~typ ~left_type ~right_type (lhs : operand) (rhs : operand) =
  let operand_type = llvm_type st.target left_type in
  let dst = State.fresh st in
  let floating = float_type left_type in
  let signed = signed_type left_type in
  let opcode =
    match operator with
    | Opal_ir.Add -> if floating then "fadd" else "add"
    | Opal_ir.Subtract -> if floating then "fsub" else "sub"
    | Opal_ir.Multiply -> if floating then "fmul" else "mul"
    | Opal_ir.Divide -> if floating then "fdiv" else if signed then "sdiv" else "udiv"
    | Opal_ir.Remainder -> if signed then "srem" else "urem"
    | Opal_ir.Shift_left -> "shl"
    | Opal_ir.Shift_right -> if signed then "ashr" else "lshr"
    | Opal_ir.Bitwise_and -> "and"
    | Opal_ir.Bitwise_xor -> "xor"
    | Opal_ir.Bitwise_or -> "or"
    | Opal_ir.Equal | Opal_ir.Not_equal | Opal_ir.Less_than | Opal_ir.Less_equal
    | Opal_ir.Greater_than | Opal_ir.Greater_equal ->
        "icmp"
    | Opal_ir.Logical_and | Opal_ir.Logical_or ->
        invalid_arg "Opal_llvm_arith.binary: logical operator"
  in
  let result_type, opname =
    match operator with
    | Opal_ir.Equal | Opal_ir.Not_equal | Opal_ir.Less_than | Opal_ir.Less_equal
    | Opal_ir.Greater_than | Opal_ir.Greater_equal ->
        let predicate = comparison_predicate operator ~floating ~signed in
        ("i1", if floating then "fcmp " ^ predicate else "icmp " ^ predicate)
    | _ -> (llvm_type st.target typ, opcode)
  in
  let width = type_width st.target left_type in
  (match operator with
  | (Opal_ir.Divide | Opal_ir.Remainder) when st.runtime_checks && not floating ->
      check_division st ~operand_type ~signed ~width lhs rhs;
      instruction st.out "%s = %s %s %s, %s" dst opname operand_type lhs.name rhs.name
  | Opal_ir.Shift_left | Opal_ir.Shift_right ->
      shift st ~dst ~opname ~operand_type ~operator ~signed ~width ~right_type lhs rhs
  | (Opal_ir.Add | Opal_ir.Subtract | Opal_ir.Multiply) when st.runtime_checks && not floating ->
      checked_arithmetic st ~dst ~opname ~operand_type ~signed ~width lhs rhs
  | _ -> instruction st.out "%s = %s %s %s, %s" dst opname operand_type lhs.name rhs.name);
  operand result_type dst
