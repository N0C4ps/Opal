/* Differential test: the freestanding runtime (compiled with the prefix t__) against the host. */
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

float t__addsf3(float, float);
float t__subsf3(float, float);
float t__mulsf3(float, float);
float t__divsf3(float, float);
double t__adddf3(double, double);
double t__subdf3(double, double);
double t__muldf3(double, double);
double t__divdf3(double, double);
int t__eqsf2(float, float), t__ltsf2(float, float), t__lesf2(float, float);
int t__gtsf2(float, float), t__gesf2(float, float), t__unordsf2(float, float);
int t__eqdf2(double, double), t__ltdf2(double, double), t__ledf2(double, double);
int t__gtdf2(double, double), t__gedf2(double, double), t__unorddf2(double, double);
double t__extendsfdf2(float);
float t__truncdfsf2(double);
int32_t t__fixsfsi(float);
uint32_t t__fixunssfsi(float);
int64_t t__fixsfdi(float);
uint64_t t__fixunssfdi(float);
int32_t t__fixdfsi(double);
uint32_t t__fixunsdfsi(double);
int64_t t__fixdfdi(double);
uint64_t t__fixunsdfdi(double);
float t__floatsisf(int32_t), t__floatunsisf(uint32_t), t__floatdisf(int64_t), t__floatundisf(uint64_t);
double t__floatsidf(int32_t), t__floatunsidf(uint32_t), t__floatdidf(int64_t), t__floatundidf(uint64_t);
uint64_t t__udivdi3(uint64_t, uint64_t), t__umoddi3(uint64_t, uint64_t);
int64_t t__divdi3(int64_t, int64_t), t__moddi3(int64_t, int64_t);
void opal_int128_divide(int, uint64_t, uint64_t, uint64_t, uint64_t, uint64_t *);
void opal_float_to_int128(uint64_t, int, int, uint64_t *);
uint64_t opal_int128_to_float(uint64_t, uint64_t, int, int);

static uint64_t state = 0x9E3779B97F4A7C15ull;
static uint64_t next(void) {
  state ^= state << 13;
  state ^= state >> 7;
  state ^= state << 17;
  return state;
}

static int failures = 0;
#define FAIL(...)                                                                                  \
  do {                                                                                             \
    if (failures++ < 20) {                                                                         \
      printf(__VA_ARGS__);                                                                         \
      printf("\n");                                                                                \
    }                                                                                              \
  } while (0)

static float f32_of(uint32_t b) { float f; memcpy(&f, &b, 4); return f; }
static double f64_of(uint64_t b) { double f; memcpy(&f, &b, 8); return f; }
static uint32_t bits32(float f) { uint32_t b; memcpy(&b, &f, 4); return b; }
static uint64_t bits64(double f) { uint64_t b; memcpy(&b, &f, 8); return b; }

/* Interesting patterns: a mix of fully random, tiny, huge and special exponents. */
static uint32_t pattern32(void) {
  uint32_t r = (uint32_t)next();
  switch (next() % 8) {
  case 0: return r & 0x807fffffu;                       /* subnormal or zero */
  case 1: return (r & 0x807fffffu) | 0x7f800000u;       /* infinity or NaN */
  case 2: return (r & 0x80000000u) | (0x7e + (r % 5)) << 23 | (r & 0x7fffff); /* near one */
  case 3: return (r & 0x807fffffu) | ((uint32_t)(r >> 24) % 6 + 1) << 23; /* tiny */
  case 4: return (r & 0x807fffffu) | (0xfa + (r >> 29)) << 23;  /* huge */
  default: return r;
  }
}
static uint64_t pattern64(void) {
  uint64_t r = next();
  switch (next() % 8) {
  case 0: return r & 0x800fffffffffffffull;
  case 1: return (r & 0x800fffffffffffffull) | 0x7ff0000000000000ull;
  case 2: return (r & 0x8000000000000000ull) | (uint64_t)(0x3fe + (r % 5)) << 52 | (r & 0xfffffffffffffull);
  case 3: return (r & 0x800fffffffffffffull) | ((uint64_t)(r >> 58) % 6 + 1) << 52;
  case 4: return (r & 0x800fffffffffffffull) | (uint64_t)(0x7f0 + (r >> 59)) << 52;
  default: return r;
  }
}

static int same32(float a, float b) { return (isnan(a) && isnan(b)) || bits32(a) == bits32(b); }
static int same64(double a, double b) { return (isnan(a) && isnan(b)) || bits64(a) == bits64(b); }

static int sign3(int c) { return c < 0 ? -1 : c > 0; }

int main(void) {
  for (int i = 0; i < 400000; i++) {
    float a = f32_of(pattern32()), b = f32_of(pattern32());
    volatile float ha = a, hb = b;
    if (!same32(t__addsf3(a, b), ha + hb)) FAIL("add32 %08x %08x", bits32(a), bits32(b));
    if (!same32(t__subsf3(a, b), ha - hb)) FAIL("sub32 %08x %08x", bits32(a), bits32(b));
    if (!same32(t__mulsf3(a, b), ha * hb)) FAIL("mul32 %08x %08x", bits32(a), bits32(b));
    if (!same32(t__divsf3(a, b), ha / hb)) FAIL("div32 %08x %08x", bits32(a), bits32(b));
    int u = isnan(a) || isnan(b);
    if (t__unordsf2(a, b) != u) FAIL("unord32");
    if ((t__eqsf2(a, b) == 0) != (ha == hb)) FAIL("eq32 %08x %08x", bits32(a), bits32(b));
    if ((t__ltsf2(a, b) < 0) != (ha < hb)) FAIL("lt32 %08x %08x", bits32(a), bits32(b));
    if ((t__lesf2(a, b) <= 0) != (ha <= hb)) FAIL("le32 %08x %08x", bits32(a), bits32(b));
    if ((t__gtsf2(a, b) > 0) != (ha > hb)) FAIL("gt32 %08x %08x", bits32(a), bits32(b));
    if ((t__gesf2(a, b) >= 0) != (ha >= hb)) FAIL("ge32 %08x %08x", bits32(a), bits32(b));

    double x = f64_of(pattern64()), y = f64_of(pattern64());
    volatile double hx = x, hy = y;
    if (!same64(t__adddf3(x, y), hx + hy)) FAIL("add64 %016llx %016llx", (unsigned long long)bits64(x), (unsigned long long)bits64(y));
    if (!same64(t__subdf3(x, y), hx - hy)) FAIL("sub64 %016llx %016llx", (unsigned long long)bits64(x), (unsigned long long)bits64(y));
    if (!same64(t__muldf3(x, y), hx * hy)) FAIL("mul64 %016llx %016llx", (unsigned long long)bits64(x), (unsigned long long)bits64(y));
    if (!same64(t__divdf3(x, y), hx / hy)) FAIL("div64 %016llx %016llx", (unsigned long long)bits64(x), (unsigned long long)bits64(y));
    if ((t__eqdf2(x, y) == 0) != (hx == hy)) FAIL("eq64");
    if ((t__ltdf2(x, y) < 0) != (hx < hy)) FAIL("lt64");
    if ((t__ledf2(x, y) <= 0) != (hx <= hy)) FAIL("le64");
    if ((t__gtdf2(x, y) > 0) != (hx > hy)) FAIL("gt64");
    if ((t__gedf2(x, y) >= 0) != (hx >= hy)) FAIL("ge64");
    if (t__unorddf2(x, y) != (isnan(x) || isnan(y))) FAIL("unord64");

    if (!same64(t__extendsfdf2(a), (double)ha)) FAIL("extend %08x", bits32(a));
    if (!same32(t__truncdfsf2(x), (float)hx)) FAIL("truncate %016llx", (unsigned long long)bits64(x));

    /* Integer to float, and float to integer in range. */
    int64_t s = (int64_t)next() >> (next() % 64);
    uint64_t un = next() >> (next() % 64);
    int32_t s32 = (int32_t)s;
    uint32_t u32 = (uint32_t)un;
    if (!same32(t__floatsisf(s32), (float)s32)) FAIL("si2sf %d", s32);
    if (!same32(t__floatunsisf(u32), (float)u32)) FAIL("ui2sf %u", u32);
    if (!same32(t__floatdisf(s), (float)s)) FAIL("di2sf %lld", (long long)s);
    if (!same32(t__floatundisf(un), (float)un)) FAIL("udi2sf %llu", (unsigned long long)un);
    if (!same64(t__floatsidf(s32), (double)s32)) FAIL("si2df");
    if (!same64(t__floatunsidf(u32), (double)u32)) FAIL("ui2df");
    if (!same64(t__floatdidf(s), (double)s)) FAIL("di2df %lld", (long long)s);
    if (!same64(t__floatundidf(un), (double)un)) FAIL("udi2df %llu", (unsigned long long)un);

    if (!isnan(x) && fabs(hx) < 9.2e18) {
      if (t__fixdfdi(x) != (int64_t)hx) FAIL("df2di %016llx", (unsigned long long)bits64(x));
      if (hx > -1.0 && hx < 1.8e19 && t__fixunsdfdi(x) != (uint64_t)hx) FAIL("df2udi");
      if (fabs(hx) < 2.1e9 && t__fixdfsi(x) != (int32_t)hx) FAIL("df2si");
    }
    if (!isnan(a) && fabsf(ha) < 9.2e18f) {
      if (t__fixsfdi(a) != (int64_t)ha) FAIL("sf2di %08x", bits32(a));
      if (fabsf(ha) < 2.1e9f && t__fixsfsi(a) != (int32_t)ha) FAIL("sf2si");
    }

    /* 64-bit division. */
    uint64_t n = next() >> (next() % 64), d = next() >> (next() % 64);
    if (d != 0) {
      if (t__udivdi3(n, d) != n / d) FAIL("udiv64");
      if (t__umoddi3(n, d) != n % d) FAIL("umod64");
      int64_t sn = (int64_t)n, sd = (int64_t)d;
      if (!(sn == INT64_MIN && sd == -1)) {
        if (t__divdi3(sn, sd) != sn / sd) FAIL("sdiv64 %lld %lld", (long long)sn, (long long)sd);
        if (t__moddi3(sn, sd) != sn % sd) FAIL("smod64 %lld %lld", (long long)sn, (long long)sd);
      }
    }

    /* 128-bit division and float conversions, against the host's __int128. */
    unsigned __int128 un128 = ((unsigned __int128)next() << 64 | next()) >> (next() % 128);
    unsigned __int128 ud128 = ((unsigned __int128)next() << 64 | next()) >> (next() % 128);
    if (ud128 != 0) {
      uint64_t out[2];
      opal_int128_divide(0, (uint64_t)un128, (uint64_t)(un128 >> 64), (uint64_t)ud128, (uint64_t)(ud128 >> 64), out);
      if ((((unsigned __int128)out[1] << 64) | out[0]) != un128 / ud128) FAIL("udiv128");
      opal_int128_divide(2, (uint64_t)un128, (uint64_t)(un128 >> 64), (uint64_t)ud128, (uint64_t)(ud128 >> 64), out);
      if ((((unsigned __int128)out[1] << 64) | out[0]) != un128 % ud128) FAIL("umod128");
      __int128 sn = (__int128)un128, sd = (__int128)ud128;
      if (!(sn == ((__int128)1 << 127) && sd == -1)) {
        opal_int128_divide(1, (uint64_t)un128, (uint64_t)(un128 >> 64), (uint64_t)ud128, (uint64_t)(ud128 >> 64), out);
        if ((((unsigned __int128)out[1] << 64) | out[0]) != (unsigned __int128)(sn / sd)) FAIL("sdiv128");
        opal_int128_divide(3, (uint64_t)un128, (uint64_t)(un128 >> 64), (uint64_t)ud128, (uint64_t)(ud128 >> 64), out);
        if ((((unsigned __int128)out[1] << 64) | out[0]) != (unsigned __int128)(sn % sd)) FAIL("smod128");
      }
    }
    {
      uint64_t lo = (uint64_t)un128, hi = (uint64_t)(un128 >> 64);
      if (opal_int128_to_float(lo, hi, 1, 0) != bits64((double)un128)) FAIL("u128 to f64");
      if (opal_int128_to_float(lo, hi, 0, 0) != bits32((float)un128)) FAIL("u128 to f32");
      if (opal_int128_to_float(lo, hi, 1, 1) != bits64((double)(__int128)un128)) FAIL("i128 to f64");
      if (opal_int128_to_float(lo, hi, 0, 1) != bits32((float)(__int128)un128)) FAIL("i128 to f32");
      uint64_t out[2];
      if (!isnan(x) && fabs(hx) < 1.7e38) {
        opal_float_to_int128(bits64(x), 1, 1, out);
        if ((((unsigned __int128)out[1] << 64) | out[0]) != (unsigned __int128)(__int128)hx) FAIL("f64 to i128 %016llx", (unsigned long long)bits64(x));
        if (hx > -1.0 && hx < 3.4e38) {
          opal_float_to_int128(bits64(x), 1, 0, out);
          if ((((unsigned __int128)out[1] << 64) | out[0]) != (unsigned __int128)hx) FAIL("f64 to u128");
        }
      }
      if (!isnan(a) && fabsf(ha) < 1.7e38f) {
        opal_float_to_int128(bits32(a), 0, 1, out);
        if ((((unsigned __int128)out[1] << 64) | out[0]) != (unsigned __int128)(__int128)ha) FAIL("f32 to i128 %08x", bits32(a));
      }
    }
  }

  /* Saturation and special values. */
  if (t__fixdfsi(1e30) != INT32_MAX || t__fixdfsi(-1e30) != INT32_MIN) FAIL("saturate si");
  if (t__fixunsdfsi(-5.0) != 0 || t__fixunsdfsi(1e30) != UINT32_MAX) FAIL("saturate usi");
  if (t__fixdfdi(NAN) != 0 || t__fixsfdi(INFINITY) != INT64_MAX) FAIL("saturate di");
  uint64_t out[2];
  opal_float_to_int128(bits64(1e300), 1, 0, out);
  if (out[0] != UINT64_MAX || out[1] != UINT64_MAX) FAIL("saturate u128");
  opal_float_to_int128(bits64(-1e300), 1, 1, out);
  if (out[0] != 0 || out[1] != 0x8000000000000000ull) FAIL("saturate i128");

  if (failures) {
    printf("%d failures\n", failures);
    return 1;
  }
  printf("runtime fuzz passed\n");
  return 0;
}
