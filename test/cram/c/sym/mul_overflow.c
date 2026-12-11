#include <owi.h>
#include <stdint.h>

/* Both compile to calls to __multi3. */

static int ovf(int64_t a, int64_t b, int64_t *r) {
  return __builtin_mul_overflow(a, b, r);
}

int main(void) {
  int64_t r;

  owi_assert(!ovf(6000, 3, &r) && r == 18000);
  owi_assert(!ovf(-7, 9, &r) && r == -63);
  owi_assert(!ovf(-7, -9, &r) && r == 63);
  owi_assert(!ovf(3037000499LL, 3037000499LL, &r) && r == 9223372030926249001LL);
  owi_assert(ovf(3037000500LL, 3037000500LL, &r));
  owi_assert(ovf(INT64_MIN, -1, &r));
  owi_assert(!ovf(INT64_MIN, 1, &r) && r == INT64_MIN);
  owi_assert(ovf(INT64_MAX, 2, &r));

  volatile unsigned __int128 x = 0xFFFFFFFFFFFFFFFFULL;
  unsigned __int128 p = x * x; /* 2^128 - 2^65 + 1 */
  owi_assert((uint64_t)p == 1 && (uint64_t)(p >> 64) == 0xFFFFFFFFFFFFFFFEULL);

  volatile __int128 m = -3;
  __int128 q = m * (__int128)((unsigned __int128)1 << 70); /* -3 * 2^70 */
  owi_assert((uint64_t)q == 0 && (uint64_t)(q >> 64) == (uint64_t)(-3LL << 6));

  int64_t s = owi_int64(), t = owi_int64();
  owi_assume(s > -100000 && s < 100000 && t > -100000 && t < 100000);
  owi_assert(!ovf(s, t, &r) && r == s * t);

  return 0;
}
