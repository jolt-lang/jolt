/* esp32_helpers.c — call0 replacements for the libgcc runtime helpers the
   jolt-emb runtime pulls in (64-bit divide/modulo, multiply, and double
   divide). The Espressif xtensa-esp-elf libgcc is built windowed (entry/retw),
   which faults under the call0 ABI; these call0 implementations avoid linking
   it. Straightforward shift-subtract / direct ops — slow but correct, and the
   M1 programs only render small integers and do occasional division. */
#include <stdint.h>

uint64_t __udivdi3(uint64_t n, uint64_t d) {
  uint64_t q = 0, rem = 0;
  for (int i = 63; i >= 0; i--) {
    rem = (rem << 1) | ((n >> i) & 1);
    if (rem >= d) { rem -= d; q |= (uint64_t)1 << i; }
  }
  return q;
}

uint64_t __umoddi3(uint64_t n, uint64_t d) {
  uint64_t rem = 0;
  for (int i = 63; i >= 0; i--) {
    rem = (rem << 1) | ((n >> i) & 1);
    if (rem >= d) rem -= d;
  }
  return rem;
}

int64_t __divdi3(int64_t a, int64_t b) {
  uint64_t ua = a < 0 ? (uint64_t)(-(a + 1)) + 1u : (uint64_t)a;
  uint64_t ub = b < 0 ? (uint64_t)(-(b + 1)) + 1u : (uint64_t)b;
  uint64_t q = __udivdi3(ua, ub);
  return (a < 0) != (b < 0) ? -(int64_t)q : (int64_t)q;
}

int64_t __moddi3(int64_t a, int64_t b) {
  uint64_t ua = a < 0 ? (uint64_t)(-(a + 1)) + 1u : (uint64_t)a;
  uint64_t ub = b < 0 ? (uint64_t)(-(b + 1)) + 1u : (uint64_t)b;
  uint64_t r = __umoddi3(ua, ub);
  return a < 0 ? -(int64_t)r : (int64_t)r;
}

uint64_t __muldi3(uint64_t a, uint64_t b) { return a * b; }

/* 64-bit shifts (gcc calls __ashldi3 / __lshrdi3). Implement via 32-bit halves:
   using `<<`/`>>` on a uint64_t compiles to a call back to these very helpers
   (infinite recursion), so shift the 32-bit halves explicitly. */
uint64_t __ashldi3(uint64_t a, int n) {
  uint32_t hi = (uint32_t)(a >> 32);
  uint32_t lo = (uint32_t)a;
  if (n <= 0) return n == 0 ? a : 0;
  if (n >= 64) return 0;
  if (n == 32) { uint64_t r = lo; return r; }
  if (n < 32) {
    uint32_t nhi = (hi << n) | (lo >> (32 - n));
    uint32_t nlo = (lo << n);
    return ((uint64_t)nhi << 32) | nlo;
  }
  /* n > 32 */
  int m = n - 32;
  uint32_t nhi = (m == 0) ? lo : (lo << m);
  uint32_t nlo = 0;
  return ((uint64_t)nhi << 32) | nlo;
}

uint64_t __lshrdi3(uint64_t a, int n) {
  uint32_t hi = (uint32_t)(a >> 32);
  uint32_t lo = (uint32_t)a;
  if (n <= 0) return n == 0 ? a : 0;
  if (n >= 64) return 0;
  if (n == 32) { return lo; }
  if (n < 32) {
    uint32_t nhi = (hi >> n);
    uint32_t nlo = (lo >> n) | (hi << (32 - n));
    return ((uint64_t)nhi << 32) | nlo;
  }
  int m = n - 32;
  uint32_t nhi = 0;
  uint32_t nlo = (m == 0) ? hi : (hi >> m);
  return ((uint64_t)nhi << 32) | nlo;
}

double __divdf3(double a, double b) { return a / b; }
