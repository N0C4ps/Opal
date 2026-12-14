(* Runtime support for the freestanding targets, which have no compiler-rt to link against.

   The generated code may call the usual compiler support routines: integer division on targets
   without a divide instruction, soft-float arithmetic, and 128-bit conversions. The routines are
   written in C (see runtime/opal_runtime.c) and compiled alongside the program. The 128-bit entry
   points cannot be written in C because their calling convention is whatever LLVM picks for the
   [i128] type on each target, so thin LLVM IR wrappers split the value into two 64-bit halves
   and call the C implementation. *)

let c_source = Opal_baremetal_runtime_source.c

(* Flags for compiling [c_source]: it must not turn its own loops back into library calls. *)
let c_flags = [ "-ffreestanding"; "-fno-builtin"; "-O2"; "-c"; "-x"; "c" ]

let declarations =
  "declare void @opal_int128_divide(i32, i64, i64, i64, i64, ptr)\n\
   declare void @opal_float_to_int128(i64, i32, i32, ptr)\n\
   declare i64 @opal_int128_to_float(i64, i64, i32, i32)\n\
   declare void @opal_int64_divmod(i32, i64, i64, ptr)\n"

(* On Win64 LLVM hands 128-bit libcall operands over as <2 x i64> vectors. *)
let wide ~win64 = if win64 then "<2 x i64>" else "i128"

let split ~win64 value =
  if win64 then
    Printf.sprintf
      "  %%%s.lo = extractelement <2 x i64> %%%s, i32 0\n\
      \  %%%s.hi = extractelement <2 x i64> %%%s, i32 1\n"
      value value value value
  else
    Printf.sprintf
      "  %%%s.lo = trunc i128 %%%s to i64\n\
      \  %%%s.shifted = lshr i128 %%%s, 64\n\
      \  %%%s.hi = trunc i128 %%%s.shifted to i64\n"
      value value value value value value

(* Loads the two halves written by a helper into [out] and returns them as one wide value. *)
let join ~win64 =
  let load =
    "  %out.lo = load i64, ptr %out\n\
    \  %out.hi.address = getelementptr i64, ptr %out, i64 1\n\
    \  %out.hi = load i64, ptr %out.hi.address\n"
  in
  if win64 then
    load
    ^ "  %joined.lo = insertelement <2 x i64> poison, i64 %out.lo, i32 0\n\
      \  %joined = insertelement <2 x i64> %joined.lo, i64 %out.hi, i32 1\n\
      \  ret <2 x i64> %joined\n"
  else
    load
    ^ "  %joined.lo = zext i64 %out.lo to i128\n\
      \  %joined.hi = zext i64 %out.hi to i128\n\
      \  %joined.shifted = shl i128 %joined.hi, 64\n\
      \  %joined = or i128 %joined.lo, %joined.shifted\n\
      \  ret i128 %joined\n"

let divide_wrapper ~win64 (name, flags) =
  let ty = wide ~win64 in
  Printf.sprintf
    "define %s @%s(%s %%a, %s %%b) {\n\
     %s%s\
    \  %%out = alloca [2 x i64], align 8\n\
    \  call void @opal_int128_divide(i32 %d, i64 %%a.lo, i64 %%a.hi, i64 %%b.lo, i64 %%b.hi, ptr \
     %%out)\n\
     %s}\n"
    ty name ty ty (split ~win64 "a") (split ~win64 "b") flags (join ~win64)

let float_to_integer_wrapper ~win64 (name, is_double, is_signed) =
  let ty = wide ~win64 in
  let float_ty = if is_double then "double" else "float" in
  let bits =
    if is_double then "  %bits = bitcast double %x to i64\n"
    else "  %narrow = bitcast float %x to i32\n  %bits = zext i32 %narrow to i64\n"
  in
  Printf.sprintf
    "define %s @%s(%s %%x) {\n\
     %s\
    \  %%out = alloca [2 x i64], align 8\n\
    \  call void @opal_float_to_int128(i64 %%bits, i32 %d, i32 %d, ptr %%out)\n\
     %s}\n"
    ty name float_ty bits (Bool.to_int is_double) (Bool.to_int is_signed) (join ~win64)

let integer_to_float_wrapper ~win64 (name, is_double, is_signed) =
  let ty = wide ~win64 in
  let float_ty = if is_double then "double" else "float" in
  let result =
    if is_double then "  %float = bitcast i64 %bits to double\n  ret double %float\n"
    else
      "  %narrow = trunc i64 %bits to i32\n  %float = bitcast i32 %narrow to float\n  ret float %float\n"
  in
  Printf.sprintf
    "define %s @%s(%s %%a) {\n\
     %s\
    \  %%bits = call i64 @opal_int128_to_float(i64 %%a.lo, i64 %%a.hi, i32 %d, i32 %d)\n\
     %s}\n"
    float_ty name ty (split ~win64 "a") (Bool.to_int is_double) (Bool.to_int is_signed) result

(* The ARM EABI returns the quotient in r0:r1 and the remainder in r2:r3. *)
let arm_divmod_wrapper (name, is_signed) =
  Printf.sprintf
    "define { i64, i64 } @%s(i64 %%n, i64 %%d) {\n\
    \  %%out = alloca [2 x i64], align 8\n\
    \  call void @opal_int64_divmod(i32 %d, i64 %%n, i64 %%d, ptr %%out)\n\
    \  %%q = load i64, ptr %%out\n\
    \  %%r.address = getelementptr i64, ptr %%out, i64 1\n\
    \  %%r = load i64, ptr %%r.address\n\
    \  %%pair.q = insertvalue { i64, i64 } poison, i64 %%q, 0\n\
    \  %%pair = insertvalue { i64, i64 } %%pair.q, i64 %%r, 1\n\
    \  ret { i64, i64 } %%pair\n\
     }\n"
    name (Bool.to_int is_signed)

(* LLVM IR for the entry points that cannot be written in C, appended to the program's module. *)
let wrappers ~win64 ~arm =
  let divides =
    List.map
      (divide_wrapper ~win64)
      [ ("__udivti3", 0); ("__divti3", 1); ("__umodti3", 2); ("__modti3", 3) ]
  in
  let to_integer =
    List.map
      (float_to_integer_wrapper ~win64)
      [
        ("__fixsfti", false, true);
        ("__fixunssfti", false, false);
        ("__fixdfti", true, true);
        ("__fixunsdfti", true, false);
      ]
  in
  let to_float =
    List.map
      (integer_to_float_wrapper ~win64)
      [
        ("__floattisf", false, true);
        ("__floatuntisf", false, false);
        ("__floattidf", true, true);
        ("__floatuntidf", true, false);
      ]
  in
  let arm_wrappers =
    if arm then List.map arm_divmod_wrapper [ ("__aeabi_ldivmod", true); ("__aeabi_uldivmod", false) ]
    else []
  in
  "\n" ^ declarations ^ "\n" ^ String.concat "\n" (divides @ to_integer @ to_float @ arm_wrappers)
