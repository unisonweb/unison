// A packed array's header and its elements, whatever width they are stored
// in (Unison.Runtime.PrimitiveArray, which this follows; PrimitiveArray/README.md
// has the design). An array is its header word, then its elements:
//
//   header = length << 4 | width << 2 | kind
//   kind:  0 Floats, 1 Ints, 2 Nats, 3 Bits
//   width: 0 64 bits, 1 32 bits, 2 16 bits, 3 8 bits (Bits: 0, its words)
//
// A read widens an element to its value's word (a Nat with zeros, an Int
// with its sign, a Float exactly); a write narrows the word (the low bits
// of an Int or a Nat, a Float rounded once to the nearest of the width,
// ties to even).

#ifndef UNISON_NUMERIC_ARRAY_H
#define UNISON_NUMERIC_ARRAY_H

#include <stdint.h>
#include <string.h>

#define PARR_SIZE(h) (((uint64_t)(h) << 1) >> 5)
#define PARR_VIEW(h) ((uint64_t)(h) >> 63)
#define PARR_KIND(h) ((int)((h) & 3))
#define PARR_TAG(h) ((int)((h) & 15))
// Floats, Ints or Nats stored in 64 bits: element i is word i of arr_data
#define PARR_WORDS(h) (((h) & 15) < 3)
#define PARR_BITS(h) (((h) & 15) == 3)

// The address of the elements of the array at a: after its header, or
// where a view says they are.
static inline uint64_t *arr_data(const uint64_t *a) {
  return PARR_VIEW(a[0]) ? (uint64_t *)(uintptr_t)a[1] : (uint64_t *)(a + 1);
}

// A Float's bits as the nearest IEEE binary16, rounded once (by way of a
// 32-bit float some values round twice, to another answer). Too large is
// an infinity; a NaN is a quiet NaN with the top of its payload.
static inline uint16_t arr_half_of_double(uint64_t w) {
  uint16_t sign = (uint16_t)((w >> 48) & 0x8000);
  int e = (int)((w >> 52) & 0x7ff);
  uint64_t m = w & 0x000fffffffffffffull;
  if (e == 0x7ff) return (uint16_t)(sign | (m == 0 ? 0x7c00 : (0x7e00 | (m >> 42))));
  if (e == 0) return sign; // below 2^-1022: zero
  int he = e - 1023 + 15; // the binary16 exponent field, were the value normal there
  if (he >= 31) return (uint16_t)(sign | 0x7c00);
  uint64_t x;
  int s;
  uint64_t top;
  if (he >= 1) {
    x = m, s = 42, top = (uint64_t)he << 10 | (m >> 42);
  } else {
    // a subnormal: so many bits of the significand are below its last
    s = 43 - he;
    if (s >= 64) return sign;
    x = m | 0x0010000000000000ull, top = x >> s;
  }
  uint64_t rest = x & ((1ull << s) - 1), half = 1ull << (s - 1);
  if (rest > half || (rest == half && ((x >> s) & 1))) top++;
  return (uint16_t)(sign | top);
}

// The Float (its bits) an IEEE binary16 is, exactly; a NaN is quiet.
static inline uint64_t arr_double_of_half(uint16_t h) {
  uint64_t sign = (uint64_t)(h & 0x8000) << 48;
  int e = (h >> 10) & 31;
  uint64_t m = h & 0x3ff;
  if (e == 31) return sign | 0x7ff0000000000000ull | (m == 0 ? 0 : (0x0008000000000000ull | (m << 42)));
  if (e == 0) {
    double d = (double)m * 0x1p-24;
    uint64_t w;
    memcpy(&w, &d, 8);
    return sign | w;
  }
  return sign | ((uint64_t)(e - 15 + 1023) << 52) | (m << 42);
}

// element j of the array at a (its header word), as its value's word
static inline uint64_t arr_get(const uint64_t *a, uint64_t j) {
  const uint8_t *p = (const uint8_t *)arr_data(a);
  switch (a[0] & 15) {
  case 0: case 1: case 2: return ((const uint64_t *)p)[j];
  case 3: return (((const uint64_t *)p)[j >> 6] >> (j & 63)) & 1;
  case 4: { float f; double d; uint64_t w; memcpy(&f, p + 4 * j, 4); d = (double)f; memcpy(&w, &d, 8); return w; }
  case 5: { int32_t v; memcpy(&v, p + 4 * j, 4); return (uint64_t)(int64_t)v; }
  case 6: { uint32_t v; memcpy(&v, p + 4 * j, 4); return v; }
  case 8: { uint16_t v; memcpy(&v, p + 2 * j, 2); return arr_double_of_half(v); }
  case 9: { int16_t v; memcpy(&v, p + 2 * j, 2); return (uint64_t)(int64_t)v; }
  case 10: { uint16_t v; memcpy(&v, p + 2 * j, 2); return v; }
  case 13: return (uint64_t)(int64_t)(int8_t)p[j];
  case 14: return p[j];
  default: return 0;
  }
}

// sets element j from its value's word
static inline void arr_put(uint64_t *a, uint64_t j, uint64_t w) {
  uint8_t *p = (uint8_t *)arr_data(a);
  switch (a[0] & 15) {
  case 0: case 1: case 2: ((uint64_t *)p)[j] = w; return;
  case 3: {
    uint64_t m = 1ull << (j & 63);
    if (w) ((uint64_t *)p)[j >> 6] |= m; else ((uint64_t *)p)[j >> 6] &= ~m;
    return;
  }
  case 4: { double d; float f; memcpy(&d, &w, 8); f = (float)d; memcpy(p + 4 * j, &f, 4); return; }
  case 5: case 6: { uint32_t v = (uint32_t)w; memcpy(p + 4 * j, &v, 4); return; }
  case 8: { uint16_t v = arr_half_of_double(w); memcpy(p + 2 * j, &v, 2); return; }
  case 9: case 10: { uint16_t v = (uint16_t)w; memcpy(p + 2 * j, &v, 2); return; }
  case 13: case 14: p[j] = (uint8_t)w; return;
  default: return;
  }
}

// A word's key in the sort's order of its kind (kernels.c, sort_key): the
// keys compare as Nats. Floats: -0.0 before +0.0, every NaN the largest.
static inline uint64_t arr_sort_key(uint64_t w, int kind) {
  switch (kind) {
  case 0:
    if ((w & 0x7ff0000000000000ull) == 0x7ff0000000000000ull && (w & 0x000fffffffffffffull) != 0) return UINT64_MAX;
    return (w >> 63) ? ~w : (w ^ (1ull << 63));
  case 1: return w ^ (1ull << 63);
  default: return w;
  }
}

// The place of the word q in the array at a, taken as sorted: the binary
// search of search.indices (PrimitiveArray/README.md) over all of it. On a
// sorted array, how many of its elements are less than q.
static inline uint64_t arr_search(const uint64_t *a, uint64_t q) {
  int kind = PARR_KIND(a[0]), words = PARR_WORDS(a[0]);
  uint64_t qk = arr_sort_key(q, kind), lo = 0, m = PARR_SIZE(a[0]);
  const uint64_t *d = arr_data(a);
  while (m > 0) {
    uint64_t h = m / 2;
    uint64_t x = words ? d[lo + h] : arr_get(a, lo + h);
    if (arr_sort_key(x, kind) < qk) { lo = lo + h + 1; m = m - h - 1; }
    else m = h;
  }
  return lo;
}

// A Float in 16 bits, where the compiler has the type: the same
// conversions as the two functions above (the widening is exact, the
// narrowing one rounding from 64 bits), as the machine's instructions or
// the compiler's library, for the loops below.
#if defined(__FLT16_MANT_DIG__) && !defined(UNISON_NO_FLOAT16)
#define PARR_HALF_NATIVE 1
static inline uint64_t arr_widen_half(uint16_t v) {
  _Float16 h;
  double d;
  uint64_t w;
  memcpy(&h, &v, 2);
  d = (double)h;
  memcpy(&w, &d, 8);
  return w;
}
static inline uint16_t arr_narrow_half(uint64_t w) {
  double d;
  _Float16 h;
  uint16_t v;
  memcpy(&d, &w, 8);
  h = (_Float16)d;
  memcpy(&v, &h, 2);
  return v;
}
#else
#define PARR_HALF_NATIVE 0
static inline uint64_t arr_widen_half(uint16_t v) { return arr_double_of_half(v); }
static inline uint16_t arr_narrow_half(uint64_t w) { return arr_half_of_double(w); }
#endif

// n elements of the array at a, from element `from`, as words into d: one
// loop for the array's width, with nothing decided inside it
static inline void arr_widen_run(const uint64_t *a, uint64_t from, int64_t n, uint64_t *d) {
  const uint8_t *p = (const uint8_t *)arr_data(a);
  switch (a[0] & 15) {
  case 0: case 1: case 2: memcpy(d, (const uint64_t *)p + from, (size_t)n * 8); return;
  case 3: for (int64_t i = 0; i < n; i++) d[i] = (((const uint64_t *)p)[(from + (uint64_t)i) >> 6] >> ((from + (uint64_t)i) & 63)) & 1; return;
  case 4: {
    const uint8_t *q = p + 4 * from;
    for (int64_t i = 0; i < n; i++) { float f; double x; memcpy(&f, q + 4 * i, 4); x = (double)f; memcpy(d + i, &x, 8); }
    return;
  }
  case 5: {
    const uint8_t *q = p + 4 * from;
    for (int64_t i = 0; i < n; i++) { int32_t v; memcpy(&v, q + 4 * i, 4); d[i] = (uint64_t)(int64_t)v; }
    return;
  }
  case 6: {
    const uint8_t *q = p + 4 * from;
    for (int64_t i = 0; i < n; i++) { uint32_t v; memcpy(&v, q + 4 * i, 4); d[i] = v; }
    return;
  }
  case 8: {
    const uint8_t *q = p + 2 * from;
    for (int64_t i = 0; i < n; i++) { uint16_t v; memcpy(&v, q + 2 * i, 2); d[i] = arr_widen_half(v); }
    return;
  }
  case 9: {
    const uint8_t *q = p + 2 * from;
    for (int64_t i = 0; i < n; i++) { int16_t v; memcpy(&v, q + 2 * i, 2); d[i] = (uint64_t)(int64_t)v; }
    return;
  }
  case 10: {
    const uint8_t *q = p + 2 * from;
    for (int64_t i = 0; i < n; i++) { uint16_t v; memcpy(&v, q + 2 * i, 2); d[i] = v; }
    return;
  }
  case 13: for (int64_t i = 0; i < n; i++) d[i] = (uint64_t)(int64_t)(int8_t)p[from + (uint64_t)i]; return;
  case 14: for (int64_t i = 0; i < n; i++) d[i] = p[from + (uint64_t)i]; return;
  default: return;
  }
}

// n words of s as the elements of the array at a from element `at`, each
// as a write of it would store it: again one loop for the array's width
static inline void arr_narrow_run(uint64_t *a, uint64_t at, int64_t n, const uint64_t *s) {
  uint8_t *p = (uint8_t *)arr_data(a);
  switch (a[0] & 15) {
  case 0: case 1: case 2: memmove((uint64_t *)p + at, s, (size_t)n * 8); return;
  case 3: for (int64_t i = 0; i < n; i++) arr_put(a, at + (uint64_t)i, s[i]); return;
  case 4: {
    uint8_t *q = p + 4 * at;
    for (int64_t i = 0; i < n; i++) { double x; float f; memcpy(&x, s + i, 8); f = (float)x; memcpy(q + 4 * i, &f, 4); }
    return;
  }
  case 5: case 6: {
    uint8_t *q = p + 4 * at;
    for (int64_t i = 0; i < n; i++) { uint32_t v = (uint32_t)s[i]; memcpy(q + 4 * i, &v, 4); }
    return;
  }
  case 8: {
    uint8_t *q = p + 2 * at;
    for (int64_t i = 0; i < n; i++) { uint16_t v = arr_narrow_half(s[i]); memcpy(q + 2 * i, &v, 2); }
    return;
  }
  case 9: case 10: {
    uint8_t *q = p + 2 * at;
    for (int64_t i = 0; i < n; i++) { uint16_t v = (uint16_t)s[i]; memcpy(q + 2 * i, &v, 2); }
    return;
  }
  case 13: case 14: for (int64_t i = 0; i < n; i++) p[at + (uint64_t)i] = (uint8_t)s[i]; return;
  default: return;
  }
}

#endif
