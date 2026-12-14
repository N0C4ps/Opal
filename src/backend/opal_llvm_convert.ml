(* Numeric conversions between Opal primitive types. *)
open Opal_llvm_text
module State = Opal_llvm_state

(* Largest finite value and the infinities of a float type, as LLVM constants. *)
type float_limits = {
  maximum : string;
  negative_maximum : string;
  infinity : string;
  negative_infinity : string;
}

let float_limits target_type =
  if target_type = Opal_ir.F32 then
    {
      maximum = float_constant Opal_ir.F32 "3.40282346638528859811704183484516925440e38";
      negative_maximum = float_constant Opal_ir.F32 "-3.40282346638528859811704183484516925440e38";
      infinity = Printf.sprintf "0x%016LX" (Int64.bits_of_float (Int32.float_of_bits 0x7f800000l));
      negative_infinity =
        Printf.sprintf "0x%016LX" (Int64.bits_of_float (Int32.float_of_bits 0xff800000l));
    }
  else
    {
      maximum = float_constant Opal_ir.F64 "1.797693134862315708145274237317043567981e308";
      negative_maximum = float_constant Opal_ir.F64 "-1.797693134862315708145274237317043567981e308";
      infinity = "0x7FF0000000000000";
      negative_infinity = "0xFFF0000000000000";
    }

(* Emits the conversion of [value] from [source_type] to [target_type] under [policy]. *)
let convert (st : State.t) (policy : Opal_ir.conversion_policy) ~source_type ~target_type
    (value : operand) =
  let target = st.target in
  let out = st.out in
  let source = value.name in
  let source_llvm = llvm_type target source_type in
  let destination_llvm = llvm_type target target_type in
  let source_width = type_width target source_type in
  let destination_width = type_width target target_type in
  let dst = State.fresh st in
  let simple opcode from_type v to_type =
    instruction out "%s = %s %s %s to %s" dst opcode from_type v to_type
  in
  let signed_source = signed_type source_type in
  let cast_numeric () =
    if source_llvm = destination_llvm then source
    else if
      (integer_type source_type && integer_type target_type)
      || (source_type = Opal_ir.Char && integer_type target_type)
      || (integer_type source_type && target_type = Opal_ir.Char)
    then begin
      let opcode =
        if source_width > destination_width then "trunc"
        else if signed_source then "sext"
        else "zext"
      in
      simple opcode source_llvm source destination_llvm;
      dst
    end
    else if (source_type = Opal_ir.Bool || source_type = Opal_ir.Char) && integer_type target_type
    then begin
      simple "zext" source_llvm source destination_llvm;
      dst
    end
    else if integer_type source_type && target_type = Opal_ir.Bool then begin
      compare_integers out ~dst "ne" source_llvm source "0";
      dst
    end
    else if float_type source_type && target_type = Opal_ir.Bool then begin
      compare_floats out ~dst "one" source_llvm source "0.0";
      dst
    end
    else if integer_type source_type || source_type = Opal_ir.Char || source_type = Opal_ir.Bool
    then begin
      simple (if signed_source then "sitofp" else "uitofp") source_llvm source destination_llvm;
      dst
    end
    else if float_type source_type && float_type target_type then begin
      simple
        (if source_width < destination_width then "fpext" else "fptrunc")
        source_llvm source destination_llvm;
      dst
    end
    else if
      (float_type source_type && integer_type target_type)
      || (float_type source_type && target_type = Opal_ir.Char)
    then begin
      simple
        (if signed_type target_type then "fptosi" else "fptoui")
        source_llvm source destination_llvm;
      dst
    end
    else failwith "unsupported numeric conversion in LLVM backend"
  in
  (* Integer to integer: widen to 256 bits, clamp to the destination range, truncate. *)
  let saturate_integer () =
    let wide = "i256" in
    let extended = State.fresh st in
    let low = State.fresh st in
    let high = State.fresh st in
    let low_clamped = State.fresh st in
    let result = State.fresh st in
    let extension = if signed_source then "sext" else "zext" in
    instruction out "%s = %s %s %s to %s" extended extension source_llvm source wide;
    let low_value, high_value =
      match target_type with
      | Opal_ir.Signed _ | Opal_ir.Isize ->
          let bits = destination_width in
          ( "-" ^ Opal_integer.power_of_two (bits - 1),
            Opal_integer.subtract_one (Opal_integer.power_of_two (bits - 1)) )
      | _ -> ("0", Opal_integer.subtract_one (Opal_integer.power_of_two destination_width))
    in
    compare_integers out ~dst:low "slt" wide extended low_value;
    compare_integers out ~dst:high "sgt" wide extended high_value;
    select out ~dst:low_clamped low wide low_value extended;
    select out ~dst:result high wide high_value low_clamped;
    instruction out "%s = trunc %s %s to %s" dst wide result destination_llvm;
    dst
  in
  (* Float to integer uses LLVM's saturating intrinsic, named after the integer and float types. *)
  let saturate_float_to_integer () =
    let intrinsic =
      Printf.sprintf "@llvm.fpto%s.sat.i%d.%s"
        (if signed_type target_type then "si" else "ui")
        destination_width
        (if source_type = Opal_ir.F32 then "f32" else "f64")
    in
    instruction out "%s = call %s %s(%s %s)" dst destination_llvm intrinsic source_llvm source;
    dst
  in
  (* Overflow to infinity becomes the largest finite value. *)
  let clamp_infinities converted =
    let limits = float_limits target_type in
    let positive_infinity = State.fresh st in
    let negative_infinity_test = State.fresh st in
    let positive_clamp = State.fresh st in
    let infinity_clamp = State.fresh st in
    compare_floats out ~dst:positive_infinity "oeq" destination_llvm converted limits.infinity;
    compare_floats out ~dst:negative_infinity_test "oeq" destination_llvm converted
      limits.negative_infinity;
    select out ~dst:positive_clamp positive_infinity destination_llvm limits.maximum converted;
    select out ~dst:infinity_clamp negative_infinity_test destination_llvm limits.negative_maximum
      positive_clamp;
    infinity_clamp
  in
  let saturate_float_to_float () =
    let converted =
      if source_type = target_type then source
      else begin
        simple
          (if source_width < destination_width then "fpext" else "fptrunc")
          source_llvm source destination_llvm;
        dst
      end
    in
    let nan = State.fresh st in
    let positive_infinity = State.fresh st in
    let negative_infinity_test = State.fresh st in
    let positive_clamp = State.fresh st in
    let infinity_clamp = State.fresh st in
    let clamped_nan = State.fresh st in
    let limits = float_limits target_type in
    compare_floats out ~dst:nan "uno" destination_llvm converted converted;
    compare_floats out ~dst:positive_infinity "oeq" destination_llvm converted limits.infinity;
    compare_floats out ~dst:negative_infinity_test "oeq" destination_llvm converted
      limits.negative_infinity;
    select out ~dst:positive_clamp positive_infinity destination_llvm limits.maximum converted;
    select out ~dst:infinity_clamp negative_infinity_test destination_llvm limits.negative_maximum
      positive_clamp;
    select out ~dst:clamped_nan nan destination_llvm "0.0" infinity_clamp;
    clamped_nan
  in
  let saturate_integer_to_float () =
    let converted = State.fresh st in
    instruction out "%s = %s %s %s to %s" converted
      (if signed_source then "sitofp" else "uitofp")
      source_llvm source destination_llvm;
    clamp_infinities converted
  in
  let result =
    match policy with
    | Opal_ir.Safe_conversion | Opal_ir.Wrap_conversion | Opal_ir.Bits_conversion ->
        if policy = Opal_ir.Bits_conversion && (float_type source_type || float_type target_type)
        then
          if source_type = target_type then source
          else begin
            simple "bitcast" source_llvm source destination_llvm;
            dst
          end
        else cast_numeric ()
    | Opal_ir.Saturate_conversion ->
        if integer_type source_type && integer_type target_type then saturate_integer ()
        else if float_type source_type && integer_type target_type then saturate_float_to_integer ()
        else if float_type source_type && float_type target_type then saturate_float_to_float ()
        else if integer_type source_type && float_type target_type then saturate_integer_to_float ()
        else cast_numeric ()
  in
  operand destination_llvm result
