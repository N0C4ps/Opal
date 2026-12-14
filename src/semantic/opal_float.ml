external f32_bits_raw : string -> int32 = "opal_float32_bits"
external f64_bits_raw : string -> int64 = "opal_float64_bits"
external f32_binary : string -> int32 -> int32 -> int32 = "opal_float32_binary"
external f64_binary : string -> int64 -> int64 -> int64 = "opal_float64_binary"

let normalized spelling = String.to_seq spelling |> Seq.filter (fun c -> c <> '_') |> String.of_seq
let f32_bits spelling = f32_bits_raw (normalized spelling)
let f64_bits spelling = f64_bits_raw (normalized spelling)
let f32_finite bits = Int32.logand bits 0x7f800000l <> 0x7f800000l
let f64_finite bits = Int64.logand bits 0x7ff0000000000000L <> 0x7ff0000000000000L

let llvm_constant_f32 spelling =
  let value =
    if spelling = "NAN" then Int32.float_of_bits 0x7fc00000l
    else if spelling = "INFINITY" then Int32.float_of_bits 0x7f800000l
    else Int32.float_of_bits (f32_bits spelling)
  in
  Printf.sprintf "0x%016LX" (Int64.bits_of_float value)

let llvm_constant_f64 spelling =
  let bits =
    if spelling = "NAN" then Int64.bits_of_float nan
    else if spelling = "INFINITY" then Int64.bits_of_float infinity
    else f64_bits spelling
  in
  Printf.sprintf "0x%016LX" bits
