#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/mlvalues.h>
#include <fenv.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

static int parse_rounding_mode(void) {
  int mode = fegetround();
  if (mode == -1) return -1;
  if (mode != FE_TONEAREST && fesetround(FE_TONEAREST) != 0) return -1;
  return mode;
}

static void restore_rounding_mode(int mode) {
  if (mode != -1 && mode != FE_TONEAREST) (void)fesetround(mode);
}

CAMLprim value opal_float32_bits(value input) {
  int old_mode = parse_rounding_mode();
  if (old_mode == -1) caml_failwith("cannot set IEEE round-to-nearest mode");
  char *end = NULL;
  const char *text = String_val(input);
  float parsed = strtof(text, &end);
  restore_rounding_mode(old_mode);
  if (end == text || *end != '\0') caml_failwith("invalid f32 literal");
  int32_t bits;
  memcpy(&bits, &parsed, sizeof(bits));
  return caml_copy_int32(bits);
}

CAMLprim value opal_float64_bits(value input) {
  int old_mode = parse_rounding_mode();
  if (old_mode == -1) caml_failwith("cannot set IEEE round-to-nearest mode");
  char *end = NULL;
  const char *text = String_val(input);
  double parsed = strtod(text, &end);
  restore_rounding_mode(old_mode);
  if (end == text || *end != '\0') caml_failwith("invalid f64 literal");
  int64_t bits;
  memcpy(&bits, &parsed, sizeof(bits));
  return caml_copy_int64(bits);
}

CAMLprim value opal_float32_binary(value operation, value left_bits, value right_bits) {
  int old_mode = parse_rounding_mode();
  if (old_mode == -1) caml_failwith("cannot set IEEE round-to-nearest mode");
  uint32_t left_raw = (uint32_t)Int32_val(left_bits), right_raw = (uint32_t)Int32_val(right_bits);
  float left, right;
  memcpy(&left, &left_raw, sizeof(left)); memcpy(&right, &right_raw, sizeof(right));
  volatile float result;
  switch (String_val(operation)[0]) {
    case '+': result = left + right; break;
    case '-': result = left - right; break;
    case '*': result = left * right; break;
    case '/': result = left / right; break;
    default: restore_rounding_mode(old_mode); caml_failwith("invalid f32 constant-fold operation");
  }
  float rounded = result; uint32_t result_raw;
  memcpy(&result_raw, &rounded, sizeof(result_raw));
  restore_rounding_mode(old_mode);
  return caml_copy_int32((int32_t)result_raw);
}

CAMLprim value opal_float64_binary(value operation, value left_bits, value right_bits) {
  int old_mode = parse_rounding_mode();
  if (old_mode == -1) caml_failwith("cannot set IEEE round-to-nearest mode");
  uint64_t left_raw = (uint64_t)Int64_val(left_bits), right_raw = (uint64_t)Int64_val(right_bits);
  double left, right;
  memcpy(&left, &left_raw, sizeof(left)); memcpy(&right, &right_raw, sizeof(right));
  volatile double result;
  switch (String_val(operation)[0]) {
    case '+': result = left + right; break;
    case '-': result = left - right; break;
    case '*': result = left * right; break;
    case '/': result = left / right; break;
    default: restore_rounding_mode(old_mode); caml_failwith("invalid f64 constant-fold operation");
  }
  double rounded = result; uint64_t result_raw;
  memcpy(&result_raw, &rounded, sizeof(result_raw));
  restore_rounding_mode(old_mode);
  return caml_copy_int64((int64_t)result_raw);
}
