/* Freestanding runtime for the bare-metal targets: the subset of compiler-rt that the code
   generator needs (integer division, soft-float, 128-bit conversions). Everything is written with
   integer operations only, so it never calls back into the routines it implements. */

typedef __UINT32_TYPE__ u32;
typedef __INT32_TYPE__ i32;
typedef __UINT64_TYPE__ u64;
typedef __INT64_TYPE__ i64;

#ifndef RT_PREFIX
#define RT_PREFIX __
#endif
#define RT_CAT2(a, b) a##b
#define RT_CAT(a, b) RT_CAT2(a, b)
#define RT(name) RT_CAT(RT_PREFIX, name)

/* ---- Memory routines that the code generator emits for array copies and fills ---- */

#ifndef RT_NO_MEMORY
typedef __SIZE_TYPE__ rt_size;

/* Volatile accesses keep the compiler from turning these loops back into calls to themselves. */
void *memmove(void *destination, const void *source, rt_size count) {
  volatile unsigned char *to = (volatile unsigned char *)destination;
  const volatile unsigned char *from = (const volatile unsigned char *)source;
  if (to < from || to >= from + count) {
    for (rt_size i = 0; i < count; i++) to[i] = from[i];
  } else {
    for (rt_size i = count; i > 0; i--) to[i - 1] = from[i - 1];
  }
  return destination;
}

void *memcpy(void *destination, const void *source, rt_size count) {
  return memmove(destination, source, count);
}

void *memset(void *destination, int value, rt_size count) {
  volatile unsigned char *to = (volatile unsigned char *)destination;
  for (rt_size i = 0; i < count; i++) to[i] = (unsigned char)value;
  return destination;
}

#if defined(__arm__)
/* The ARM EABI names the same routines differently, and clang lowers fills and copies to them.
   Note that __aeabi_memset takes the count before the value. */
void __aeabi_memclr(void *destination, rt_size count) { memset(destination, 0, count); }
void __aeabi_memclr4(void *destination, rt_size count) { memset(destination, 0, count); }
void __aeabi_memclr8(void *destination, rt_size count) { memset(destination, 0, count); }
void __aeabi_memset(void *destination, rt_size count, int value) { memset(destination, value, count); }
void __aeabi_memset4(void *destination, rt_size count, int value) { memset(destination, value, count); }
void __aeabi_memset8(void *destination, rt_size count, int value) { memset(destination, value, count); }
void __aeabi_memcpy(void *destination, const void *source, rt_size count) { memmove(destination, source, count); }
void __aeabi_memcpy4(void *destination, const void *source, rt_size count) { memmove(destination, source, count); }
void __aeabi_memcpy8(void *destination, const void *source, rt_size count) { memmove(destination, source, count); }
void __aeabi_memmove(void *destination, const void *source, rt_size count) { memmove(destination, source, count); }
void __aeabi_memmove4(void *destination, const void *source, rt_size count) { memmove(destination, source, count); }
void __aeabi_memmove8(void *destination, const void *source, rt_size count) { memmove(destination, source, count); }
#endif
#endif

/* ---- 64-bit and 128-bit integers ---- */

typedef struct {
  u64 hi, lo;
} u128;

static int clz64(u64 x) {
  int n = 0;
  if (!(x >> 32)) { n += 32; x <<= 32; }
  if (!(x >> 48)) { n += 16; x <<= 16; }
  if (!(x >> 56)) { n += 8; x <<= 8; }
  if (!(x >> 60)) { n += 4; x <<= 4; }
  if (!(x >> 62)) { n += 2; x <<= 2; }
  if (!(x >> 63)) { n += 1; }
  return n;
}

static u128 make128(u64 hi, u64 lo) {
  u128 r;
  r.hi = hi;
  r.lo = lo;
  return r;
}
static int is_zero128(u128 a) { return (a.hi | a.lo) == 0; }
static int ge128(u128 a, u128 b) { return a.hi > b.hi || (a.hi == b.hi && a.lo >= b.lo); }
static u128 add128(u128 a, u128 b) {
  u128 r;
  r.lo = a.lo + b.lo;
  r.hi = a.hi + b.hi + (r.lo < a.lo);
  return r;
}
static u128 sub128(u128 a, u128 b) {
  u128 r;
  r.lo = a.lo - b.lo;
  r.hi = a.hi - b.hi - (a.lo < b.lo);
  return r;
}
static u128 neg128(u128 a) { return sub128(make128(0, 0), a); }
static u128 shl128(u128 a, int s) {
  if (s <= 0) return a;
  if (s >= 128) return make128(0, 0);
  if (s >= 64) return make128(a.lo << (s - 64), 0);
  return make128((a.hi << s) | (a.lo >> (64 - s)), a.lo << s);
}
static u128 shr128(u128 a, int s) {
  if (s <= 0) return a;
  if (s >= 128) return make128(0, 0);
  if (s >= 64) return make128(0, a.hi >> (s - 64));
  return make128(a.hi >> s, (a.lo >> s) | (a.hi << (64 - s)));
}
static int clz128(u128 a) { return a.hi ? clz64(a.hi) : 64 + clz64(a.lo); }

/* Restoring division; a zero divisor yields quotient 0 and the dividend as remainder. */
static u64 udivmod64(u64 n, u64 d, u64 *rem) {
  u64 q = 0;
  if (d != 0 && n >= d) {
    int shift = clz64(d) - clz64(n);
    d <<= shift;
    for (int i = 0; i <= shift; i++) {
      q <<= 1;
      if (n >= d) {
        n -= d;
        q |= 1;
      }
      d >>= 1;
    }
  }
  if (rem) *rem = n;
  return q;
}

static u128 udivmod128(u128 n, u128 d, u128 *rem) {
  u128 q = make128(0, 0);
  if (!is_zero128(d) && ge128(n, d)) {
    if (n.hi == 0 && d.hi == 0) {
      u64 r;
      q.lo = udivmod64(n.lo, d.lo, &r);
      n = make128(0, r);
    } else {
      int shift = clz128(d) - clz128(n);
      d = shl128(d, shift);
      for (int i = 0; i <= shift; i++) {
        q = shl128(q, 1);
        if (ge128(n, d)) {
          n = sub128(n, d);
          q.lo |= 1;
        }
        d = shr128(d, 1);
      }
    }
  }
  if (rem) *rem = n;
  return q;
}

u64 RT(udivdi3)(u64 a, u64 b) { return udivmod64(a, b, 0); }
u64 RT(umoddi3)(u64 a, u64 b) {
  u64 r;
  udivmod64(a, b, &r);
  return r;
}
u64 RT(udivmoddi4)(u64 a, u64 b, u64 *rem) { return udivmod64(a, b, rem); }
i64 RT(divdi3)(i64 a, i64 b) {
  int negative = (a < 0) != (b < 0);
  u64 q = udivmod64(a < 0 ? -(u64)a : (u64)a, b < 0 ? -(u64)b : (u64)b, 0);
  return (i64)(negative ? -q : q);
}
i64 RT(moddi3)(i64 a, i64 b) {
  u64 r;
  udivmod64(a < 0 ? -(u64)a : (u64)a, b < 0 ? -(u64)b : (u64)b, &r);
  return (i64)(a < 0 ? -r : r);
}

/* Division and remainder on 128-bit values handed over as two 64-bit halves. [flags] bit 0 selects
   signed arithmetic and bit 1 selects the remainder instead of the quotient. */
void opal_int128_divide(int flags, u64 nlo, u64 nhi, u64 dlo, u64 dhi, u64 *out) {
  u128 n = make128(nhi, nlo), d = make128(dhi, dlo), r;
  int signed_mode = flags & 1, want_remainder = (flags >> 1) & 1;
  int n_negative = signed_mode && (nhi >> 63), d_negative = signed_mode && (dhi >> 63);
  if (n_negative) n = neg128(n);
  if (d_negative) d = neg128(d);
  u128 q = udivmod128(n, d, &r);
  u128 result = want_remainder ? r : q;
  if (want_remainder ? n_negative : (n_negative != d_negative)) result = neg128(result);
  out[0] = result.lo;
  out[1] = result.hi;
}

/* Signed and unsigned 64-bit division and remainder written through [out] (quotient, remainder). */
void opal_int64_divmod(int is_signed, u64 n, u64 d, u64 *out) {
  int n_negative = is_signed && ((i64)n < 0), d_negative = is_signed && ((i64)d < 0);
  u64 r;
  u64 q = udivmod64(n_negative ? -n : n, d_negative ? -d : d, &r);
  out[0] = (n_negative != d_negative) ? -q : q;
  out[1] = n_negative ? -r : r;
}

#if defined(__arm__)
int RT(aeabi_idiv)(int a, int b) { return (int)RT(divdi3)(a, b); }
unsigned RT(aeabi_uidiv)(unsigned a, unsigned b) { return (unsigned)udivmod64(a, b, 0); }
/* The quotient travels in r0 and the remainder in r1, which is how a 64-bit value is returned. */
u64 RT(aeabi_idivmod)(int a, int b) {
  u64 out[2];
  opal_int64_divmod(1, (u64)(i64)a, (u64)(i64)b, out);
  return (u64)(u32)out[0] | ((u64)(u32)out[1] << 32);
}
u64 RT(aeabi_uidivmod)(unsigned a, unsigned b) {
  u64 r;
  u64 q = udivmod64(a, b, &r);
  return (u64)(u32)q | ((u64)(u32)r << 32);
}
#endif

/* ---- Soft-float ---- */

#define CLASS_ZERO 0
#define CLASS_NORMAL 1
#define CLASS_INFINITY 2
#define CLASS_NAN 3

typedef struct {
  int sign, cls, exp;
  u64 sig; /* normalized: the top bit is set; value = sig * 2^(exp - 63) */
  u64 payload;
} unpacked;

static u64 mask(int bits) { return bits >= 64 ? ~(u64)0 : (((u64)1 << bits) - 1); }

static unpacked unpack(u64 bits, int mant, int ebits) {
  unpacked r;
  int bias = (1 << (ebits - 1)) - 1;
  u64 frac = bits & mask(mant);
  int e = (int)((bits >> mant) & mask(ebits));
  r.sign = (int)((bits >> (mant + ebits)) & 1);
  r.exp = 0;
  r.sig = 0;
  r.payload = 0;
  if (e == (1 << ebits) - 1) {
    r.cls = frac ? CLASS_NAN : CLASS_INFINITY;
    r.payload = frac;
  } else if (e == 0) {
    if (!frac) {
      r.cls = CLASS_ZERO;
    } else {
      int shift = clz64(frac);
      r.cls = CLASS_NORMAL;
      r.sig = frac << shift;
      r.exp = 64 - bias - mant - shift;
    }
  } else {
    r.cls = CLASS_NORMAL;
    r.sig = (frac | ((u64)1 << mant)) << (63 - mant);
    r.exp = e - bias;
  }
  return r;
}

static u64 pack_infinity(int sign, int mant, int ebits) {
  return ((u64)sign << (mant + ebits)) | (mask(ebits) << mant);
}
static u64 pack_zero(int sign, int mant, int ebits) { return (u64)sign << (mant + ebits); }
static u64 pack_nan(int sign, u64 payload, int mant, int ebits) {
  return ((u64)sign << (mant + ebits)) | (mask(ebits) << mant) | ((u64)1 << (mant - 1)) |
         (payload & mask(mant));
}

/* Rounds sig * 2^(exp - 63) (plus a sticky bit for anything below it) to nearest-even. */
static u64 round_pack(int sign, int exp, u64 sig, int sticky, int mant, int ebits) {
  int bias = (1 << (ebits - 1)) - 1, emin = 1 - bias, emax = bias;
  int shift = 64 - (mant + 1);
  u64 kept, round_bit, below;
  if (exp > emax) return pack_infinity(sign, mant, ebits);
  if (exp < emin) shift += emin - exp;
  if (shift >= 65) {
    kept = 0;
    round_bit = 0;
    below = 1;
  } else if (shift == 64) {
    kept = 0;
    round_bit = sig >> 63;
    below = ((sig << 1) != 0) || sticky;
  } else {
    kept = sig >> shift;
    round_bit = (sig >> (shift - 1)) & 1;
    below = ((sig & mask(shift - 1)) != 0) || sticky;
  }
  if (round_bit && (below || (kept & 1))) kept++;
  u64 bits;
  if (exp < emin) {
    bits = kept;
  } else {
    bits = ((u64)(exp + bias - 1) << mant) + kept;
    if ((bits >> mant) >= mask(ebits)) return pack_infinity(sign, mant, ebits);
  }
  return ((u64)sign << (mant + ebits)) | bits;
}

static u64 pack_value(unpacked v, int mant, int ebits) {
  return round_pack(v.sign, v.exp, v.sig, 0, mant, ebits);
}

static u128 mul64(u64 a, u64 b) {
  u64 a0 = a & 0xffffffffu, a1 = a >> 32, b0 = b & 0xffffffffu, b1 = b >> 32;
  u64 p00 = a0 * b0, p01 = a0 * b1, p10 = a1 * b0, p11 = a1 * b1;
  u64 middle = (p00 >> 32) + (p01 & 0xffffffffu) + (p10 & 0xffffffffu);
  return make128(p11 + (p01 >> 32) + (p10 >> 32) + (middle >> 32),
                 (middle << 32) | (p00 & 0xffffffffu));
}

static u64 float_add(u64 x, u64 y, int mant, int ebits) {
  unpacked a = unpack(x, mant, ebits), b = unpack(y, mant, ebits);
  if (a.cls == CLASS_NAN) return pack_nan(a.sign, a.payload, mant, ebits);
  if (b.cls == CLASS_NAN) return pack_nan(b.sign, b.payload, mant, ebits);
  if (a.cls == CLASS_INFINITY) {
    if (b.cls == CLASS_INFINITY && a.sign != b.sign) return pack_nan(1, 0, mant, ebits);
    return pack_infinity(a.sign, mant, ebits);
  }
  if (b.cls == CLASS_INFINITY) return pack_infinity(b.sign, mant, ebits);
  if (a.cls == CLASS_ZERO && b.cls == CLASS_ZERO) return pack_zero(a.sign && b.sign, mant, ebits);
  if (a.cls == CLASS_ZERO) return pack_value(b, mant, ebits);
  if (b.cls == CLASS_ZERO) return pack_value(a, mant, ebits);
  if (a.exp < b.exp || (a.exp == b.exp && a.sig < b.sig)) {
    unpacked t = a;
    a = b;
    b = t;
  }
  /* Both significands sit one bit below the top of a 128-bit word, leaving room for a carry. */
  u128 big = make128(a.sig >> 1, a.sig << 63), small = make128(b.sig >> 1, b.sig << 63);
  int distance = a.exp - b.exp, sticky = 0;
  if (distance >= 127) {
    small = make128(0, 0);
    sticky = 1;
  } else if (distance > 0) {
    u128 back = shl128(shr128(small, distance), distance);
    sticky = back.hi != small.hi || back.lo != small.lo;
    small = shr128(small, distance);
  }
  u128 sum;
  if (a.sign == b.sign) {
    sum = add128(big, small);
  } else {
    sum = sub128(big, small);
    if (sticky) sum = sub128(sum, make128(0, 1));
    if (is_zero128(sum) && !sticky) return pack_zero(0, mant, ebits);
  }
  int lead = clz128(sum);
  sum = shl128(sum, lead);
  return round_pack(a.sign, a.exp - lead + 1, sum.hi, sum.lo != 0 || sticky, mant, ebits);
}

static u64 flip_sign(u64 x, int mant, int ebits) { return x ^ ((u64)1 << (mant + ebits)); }

static u64 float_mul(u64 x, u64 y, int mant, int ebits) {
  unpacked a = unpack(x, mant, ebits), b = unpack(y, mant, ebits);
  int sign = a.sign ^ b.sign;
  if (a.cls == CLASS_NAN) return pack_nan(a.sign, a.payload, mant, ebits);
  if (b.cls == CLASS_NAN) return pack_nan(b.sign, b.payload, mant, ebits);
  if (a.cls == CLASS_INFINITY || b.cls == CLASS_INFINITY) {
    if (a.cls == CLASS_ZERO || b.cls == CLASS_ZERO) return pack_nan(1, 0, mant, ebits);
    return pack_infinity(sign, mant, ebits);
  }
  if (a.cls == CLASS_ZERO || b.cls == CLASS_ZERO) return pack_zero(sign, mant, ebits);
  u128 product = mul64(a.sig, b.sig);
  int exp = a.exp + b.exp;
  if (product.hi >> 63) {
    exp += 1;
  } else {
    product = shl128(product, 1);
  }
  return round_pack(sign, exp, product.hi, product.lo != 0, mant, ebits);
}

static u64 float_div(u64 x, u64 y, int mant, int ebits) {
  unpacked a = unpack(x, mant, ebits), b = unpack(y, mant, ebits);
  int sign = a.sign ^ b.sign;
  if (a.cls == CLASS_NAN) return pack_nan(a.sign, a.payload, mant, ebits);
  if (b.cls == CLASS_NAN) return pack_nan(b.sign, b.payload, mant, ebits);
  if (a.cls == CLASS_INFINITY) {
    if (b.cls == CLASS_INFINITY) return pack_nan(1, 0, mant, ebits);
    return pack_infinity(sign, mant, ebits);
  }
  if (b.cls == CLASS_INFINITY) return pack_zero(sign, mant, ebits);
  if (b.cls == CLASS_ZERO) {
    if (a.cls == CLASS_ZERO) return pack_nan(1, 0, mant, ebits);
    return pack_infinity(sign, mant, ebits);
  }
  if (a.cls == CLASS_ZERO) return pack_zero(sign, mant, ebits);
  u128 rem = make128(0, a.sig);
  int exp = a.exp - b.exp;
  if (a.sig < b.sig) {
    rem = shl128(rem, 1);
    exp -= 1;
  }
  u64 q = 0;
  for (int i = 0; i < 64; i++) {
    q <<= 1;
    if (ge128(rem, make128(0, b.sig))) {
      rem = sub128(rem, make128(0, b.sig));
      q |= 1;
    }
    rem = shl128(rem, 1);
  }
  return round_pack(sign, exp, q, !is_zero128(rem), mant, ebits);
}

/* Returns -1, 0 or 1, or 2 when the operands are unordered. */
static int float_compare(u64 x, u64 y, int mant, int ebits) {
  u64 sign_bit = (u64)1 << (mant + ebits);
  u64 infinity = pack_infinity(0, mant, ebits);
  u64 ma = x & ~sign_bit, mb = y & ~sign_bit;
  if (ma > infinity || mb > infinity) return 2;
  if (ma == 0 && mb == 0) return 0;
  int sa = (x & sign_bit) != 0, sb = (y & sign_bit) != 0;
  if (sa != sb) return sa ? -1 : 1;
  if (ma == mb) return 0;
  int below = ma < mb;
  return sa ? (below ? 1 : -1) : (below ? -1 : 1);
}

static u64 float_from_magnitude(int sign, u128 magnitude, int mant, int ebits) {
  if (is_zero128(magnitude)) return pack_zero(0, mant, ebits);
  int lead = clz128(magnitude);
  u128 normalized = shl128(magnitude, lead);
  return round_pack(sign, 127 - lead, normalized.hi, normalized.lo != 0, mant, ebits);
}

/* Truncates toward zero and saturates to a [width]-bit signed or unsigned integer; the result is
   the two's complement value in 128 bits. NaN converts to zero. */
static u128 float_to_integer(u64 bits, int mant, int ebits, int is_signed, int width) {
  unpacked v = unpack(bits, mant, ebits);
  u128 limit = width >= 128 ? make128(~(u64)0, ~(u64)0) : shr128(make128(~(u64)0, ~(u64)0), 128 - width);
  u128 positive_max = is_signed ? shr128(limit, 1) : limit;
  u128 negative_max = is_signed ? add128(positive_max, make128(0, 1)) : make128(0, 0);
  u128 magnitude = make128(0, 0);
  int overflow = 0;
  if (v.cls == CLASS_NAN) return make128(0, 0);
  if (v.cls == CLASS_INFINITY) {
    overflow = 1;
  } else if (v.cls == CLASS_NORMAL && v.exp >= 0) {
    if (v.exp >= 128) overflow = 1;
    else if (v.exp <= 63) magnitude = make128(0, v.sig >> (63 - v.exp));
    else magnitude = shl128(make128(0, v.sig), v.exp - 63);
  }
  if (v.sign) {
    if (!is_signed) return make128(0, 0);
    if (overflow || !ge128(negative_max, magnitude)) return neg128(negative_max);
    return neg128(magnitude);
  }
  if (overflow || !ge128(positive_max, magnitude)) return positive_max;
  return magnitude;
}

static u64 float_extend(u64 x) {
  unpacked v = unpack(x & 0xffffffffu, 23, 8);
  if (v.cls == CLASS_NAN) return pack_nan(v.sign, v.payload << 29, 52, 11);
  if (v.cls == CLASS_INFINITY) return pack_infinity(v.sign, 52, 11);
  if (v.cls == CLASS_ZERO) return pack_zero(v.sign, 52, 11);
  return pack_value(v, 52, 11);
}
static u64 float_truncate(u64 x) {
  unpacked v = unpack(x, 52, 11);
  if (v.cls == CLASS_NAN) return pack_nan(v.sign, v.payload >> 29, 23, 8);
  if (v.cls == CLASS_INFINITY) return pack_infinity(v.sign, 23, 8);
  if (v.cls == CLASS_ZERO) return pack_zero(v.sign, 23, 8);
  return pack_value(v, 23, 8);
}

static u128 sign_magnitude(i64 value, int *negative) {
  *negative = value < 0;
  return make128(0, value < 0 ? -(u64)value : (u64)value);
}

/* Conversions between 128-bit integers (two halves) and the bit patterns of f32/f64. */
void opal_float_to_int128(u64 bits, int is_double, int is_signed, u64 *out) {
  u128 r = is_double ? float_to_integer(bits, 52, 11, is_signed, 128)
                     : float_to_integer(bits, 23, 8, is_signed, 128);
  out[0] = r.lo;
  out[1] = r.hi;
}
u64 opal_int128_to_float(u64 lo, u64 hi, int is_double, int is_signed) {
  int negative = is_signed && (hi >> 63);
  u128 magnitude = negative ? neg128(make128(hi, lo)) : make128(hi, lo);
  return is_double ? float_from_magnitude(negative, magnitude, 52, 11)
                   : float_from_magnitude(negative, magnitude, 23, 8);
}

typedef union {
  float f;
  u32 bits;
} float_bits;
typedef union {
  double f;
  u64 bits;
} double_bits;

static u64 bits_of_float(float f) {
  float_bits v;
  v.f = f;
  return v.bits;
}
static float float_of_bits(u64 b) {
  float_bits v;
  v.bits = (u32)b;
  return v.f;
}
static u64 bits_of_double(double f) {
  double_bits v;
  v.f = f;
  return v.bits;
}
static double double_of_bits(u64 b) {
  double_bits v;
  v.bits = b;
  return v.f;
}

#define SF_BITS(x) bits_of_float(x)
#define DF_BITS(x) bits_of_double(x)

#define ARITHMETIC(suffix, type, from_bits, to_bits, mant, ebits)                               \
  type RT(add##suffix##3)(type a, type b) {                                                          \
    return from_bits(float_add(to_bits(a), to_bits(b), mant, ebits));                             \
  }                                                                                               \
  type RT(sub##suffix##3)(type a, type b) {                                                          \
    return from_bits(float_add(to_bits(a), flip_sign(to_bits(b), mant, ebits), mant, ebits));     \
  }                                                                                               \
  type RT(mul##suffix##3)(type a, type b) {                                                          \
    return from_bits(float_mul(to_bits(a), to_bits(b), mant, ebits));                             \
  }                                                                                               \
  type RT(div##suffix##3)(type a, type b) {                                                          \
    return from_bits(float_div(to_bits(a), to_bits(b), mant, ebits));                             \
  }                                                                                               \
  int RT(eq##suffix##2)(type a, type b) {                                                         \
    int c = float_compare(to_bits(a), to_bits(b), mant, ebits);                                   \
    return c == 0 ? 0 : 1;                                                                        \
  }                                                                                               \
  int RT(ne##suffix##2)(type a, type b) {                                                         \
    int c = float_compare(to_bits(a), to_bits(b), mant, ebits);                                   \
    return c == 0 ? 0 : 1;                                                                        \
  }                                                                                               \
  int RT(lt##suffix##2)(type a, type b) {                                                         \
    int c = float_compare(to_bits(a), to_bits(b), mant, ebits);                                   \
    return c == 2 ? 1 : c;                                                                        \
  }                                                                                               \
  int RT(le##suffix##2)(type a, type b) {                                                         \
    int c = float_compare(to_bits(a), to_bits(b), mant, ebits);                                   \
    return c == 2 ? 1 : c;                                                                        \
  }                                                                                               \
  int RT(gt##suffix##2)(type a, type b) {                                                         \
    int c = float_compare(to_bits(a), to_bits(b), mant, ebits);                                   \
    return c == 2 ? -1 : c;                                                                       \
  }                                                                                               \
  int RT(ge##suffix##2)(type a, type b) {                                                         \
    int c = float_compare(to_bits(a), to_bits(b), mant, ebits);                                   \
    return c == 2 ? -1 : c;                                                                       \
  }                                                                                               \
  int RT(unord##suffix##2)(type a, type b) {                                                      \
    return float_compare(to_bits(a), to_bits(b), mant, ebits) == 2;                               \
  }                                                                                               \
  i32 RT(fix##suffix##si)(type a) {                                                               \
    return (i32)float_to_integer(to_bits(a), mant, ebits, 1, 32).lo;                              \
  }                                                                                               \
  u32 RT(fixuns##suffix##si)(type a) {                                                            \
    return (u32)float_to_integer(to_bits(a), mant, ebits, 0, 32).lo;                              \
  }                                                                                               \
  i64 RT(fix##suffix##di)(type a) {                                                               \
    return (i64)float_to_integer(to_bits(a), mant, ebits, 1, 64).lo;                              \
  }                                                                                               \
  u64 RT(fixuns##suffix##di)(type a) {                                                            \
    return float_to_integer(to_bits(a), mant, ebits, 0, 64).lo;                                   \
  }                                                                                               \
  type RT(floatsi##suffix)(i32 a) {                                                               \
    int negative;                                                                                 \
    u128 m = sign_magnitude(a, &negative);                                                        \
    return from_bits(float_from_magnitude(negative, m, mant, ebits));                             \
  }                                                                                               \
  type RT(floatunsi##suffix)(u32 a) {                                                             \
    return from_bits(float_from_magnitude(0, make128(0, a), mant, ebits));                        \
  }                                                                                               \
  type RT(floatdi##suffix)(i64 a) {                                                               \
    int negative;                                                                                 \
    u128 m = sign_magnitude(a, &negative);                                                        \
    return from_bits(float_from_magnitude(negative, m, mant, ebits));                             \
  }                                                                                               \
  type RT(floatundi##suffix)(u64 a) {                                                             \
    return from_bits(float_from_magnitude(0, make128(0, a), mant, ebits));                        \
  }

ARITHMETIC(sf, float, float_of_bits, SF_BITS, 23, 8)
ARITHMETIC(df, double, double_of_bits, DF_BITS, 52, 11)

double RT(extendsfdf2)(float a) { return double_of_bits(float_extend(bits_of_float(a))); }
float RT(truncdfsf2)(double a) { return float_of_bits(float_truncate(bits_of_double(a))); }

#if defined(__arm__)
/* ARM EABI names: comparisons return a plain truth value and unordered operands compare false. */
#define AEABI_FLOAT(prefix, type, suffix)                                                         \
  type RT(aeabi_##prefix##add)(type a, type b) { return RT(add##suffix##3)(a, b); }                \
  type RT(aeabi_##prefix##sub)(type a, type b) { return RT(sub##suffix##3)(a, b); }                \
  type RT(aeabi_##prefix##mul)(type a, type b) { return RT(mul##suffix##3)(a, b); }                \
  type RT(aeabi_##prefix##div)(type a, type b) { return RT(div##suffix##3)(a, b); }                \
  int RT(aeabi_##prefix##cmpeq)(type a, type b) { return RT(eq##suffix##2)(a, b) == 0; }           \
  int RT(aeabi_##prefix##cmplt)(type a, type b) {                                                  \
    return RT(unord##suffix##2)(a, b) ? 0 : RT(lt##suffix##2)(a, b) < 0;                           \
  }                                                                                                \
  int RT(aeabi_##prefix##cmple)(type a, type b) {                                                  \
    return RT(unord##suffix##2)(a, b) ? 0 : RT(le##suffix##2)(a, b) <= 0;                          \
  }                                                                                                \
  int RT(aeabi_##prefix##cmpge)(type a, type b) {                                                  \
    return RT(unord##suffix##2)(a, b) ? 0 : RT(ge##suffix##2)(a, b) >= 0;                          \
  }                                                                                                \
  int RT(aeabi_##prefix##cmpgt)(type a, type b) {                                                  \
    return RT(unord##suffix##2)(a, b) ? 0 : RT(gt##suffix##2)(a, b) > 0;                           \
  }                                                                                                \
  int RT(aeabi_##prefix##cmpun)(type a, type b) { return RT(unord##suffix##2)(a, b); }             \
  int RT(aeabi_##prefix##2iz)(type a) { return RT(fix##suffix##si)(a); }                           \
  unsigned RT(aeabi_##prefix##2uiz)(type a) { return RT(fixuns##suffix##si)(a); }                  \
  i64 RT(aeabi_##prefix##2lz)(type a) { return RT(fix##suffix##di)(a); }                           \
  u64 RT(aeabi_##prefix##2ulz)(type a) { return RT(fixuns##suffix##di)(a); }                       \
  type RT(aeabi_i2##prefix)(int a) { return RT(floatsi##suffix)(a); }                              \
  type RT(aeabi_ui2##prefix)(unsigned a) { return RT(floatunsi##suffix)(a); }                      \
  type RT(aeabi_l2##prefix)(i64 a) { return RT(floatdi##suffix)(a); }                              \
  type RT(aeabi_ul2##prefix)(u64 a) { return RT(floatundi##suffix)(a); }
AEABI_FLOAT(f, float, sf)
AEABI_FLOAT(d, double, df)
double RT(aeabi_f2d)(float a) { return RT(extendsfdf2)(a); }
float RT(aeabi_d2f)(double a) { return RT(truncdfsf2)(a); }
#endif
