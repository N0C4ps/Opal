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
