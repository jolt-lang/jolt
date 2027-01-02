/* esp32_helpers.c — call0 replacements for the libgcc INTEGER runtime helpers
   the jolt-emb runtime pulls in (64-bit divide/modulo, multiply, shift). The
   Espressif xtensa-esp-elf libgcc is built windowed (entry/retw), which faults
   under the call0 ABI; these call0 implementations avoid linking it.
   Straightforward shift-subtract / direct ops — slow but correct. The DOUBLE
   soft-float helpers (__adddf3, __muldf3, __eqdf2, ...) are NOT here: they are
   compiled call0 from GCC's portable soft-fp sources at build time (see
   bin/jolt-emb build_softfp + emb/bsp/sfp-machine.h), because hand-writing
   IEEE arithmetic is error-prone. */
#include <stdint.h>
#include <stddef.h>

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
/* 64-bit shifts (gcc calls __ashldi3 / __lshrdi3). Implement via 32-bit halves.
   hi/lo are split and the result reassembled through a union so NO 64-bit shift
   is used anywhere here — a `<<`/`>>` on a uint64_t compiles to a call back to
   these very helpers (infinite recursion), and assembling with
   `(uint64_t)hi << 32` would call __ashldi3(x,32) and hit the very bug being
   fixed. Little-endian: w[0] = low word, w[1] = high word. */
typedef union { uint64_t u; uint32_t w[2]; } je_u64w;

uint64_t __ashldi3(uint64_t a, int n) {
  if (n <= 0) return n == 0 ? a : 0;
  if (n >= 64) return 0;
  je_u64w au; au.u = a;
  uint32_t lo = au.w[0], hi = au.w[1];
  uint32_t rhi, rlo;
  if (n < 32)      { rhi = (hi << n) | (lo >> (32 - n)); rlo = lo << n; }
  else if (n == 32){ rhi = lo; rlo = 0; }
  else             { rhi = lo << (n - 32); rlo = 0; }
  je_u64w ru; ru.w[0] = rlo; ru.w[1] = rhi;
  return ru.u;
}

uint64_t __lshrdi3(uint64_t a, int n) {
  if (n <= 0) return n == 0 ? a : 0;
  if (n >= 64) return 0;
  je_u64w au; au.u = a;
  uint32_t lo = au.w[0], hi = au.w[1];
  uint32_t rhi, rlo;
  if (n < 32)      { rhi = hi >> n; rlo = (lo >> n) | (hi << (32 - n)); }
  else if (n == 32){ rhi = 0; rlo = hi; }
  else             { rhi = 0; rlo = hi >> (n - 32); }
  je_u64w ru; ru.w[0] = rlo; ru.w[1] = rhi;
  return ru.u;
}

/* Arithmetic right shift of a SIGNED 64-bit (gcc calls __ashrdi3 for `>>` on
   int64_t). MUST NOT use a 64-bit `>>`: gcc lowers it to the xtensa `sra`
   instruction, which returns garbage under this QEMU/call0 config (the rotate
   `src` works, `sra` does not — verified by disassembly + QEMU run). Split
   into 32-bit halves: the high half uses a 32-bit arithmetic shift (a 32-bit
   `sra` works), the low half is reassembled from the high half's low bits, and
   the result is rebuilt through the union so NO 64-bit shift is used. */
int64_t __ashrdi3(int64_t a, int n) {
  if (n <= 0) return n == 0 ? a : 0;
  if (n >= 64) return a < 0 ? -1 : 0;
  je_u64w au; au.u = (uint64_t)a;
  uint32_t lo = au.w[0], hi = au.w[1];
  uint32_t rhi, rlo;
  if (n < 32) {
    rhi = (uint32_t)((int32_t)hi >> n);            /* 32-bit arithmetic shr */
    rlo = (lo >> n) | (hi << (32 - n));            /* low gets hi's low bits */
  } else if (n == 32) {
    rhi = (hi & 0x80000000u) ? 0xFFFFFFFFu : 0u;   /* all sign bits */
    rlo = hi;
  } else {
    rhi = (hi & 0x80000000u) ? 0xFFFFFFFFu : 0u;
    rlo = (uint32_t)((int32_t)hi >> (n - 32));
  }
  je_u64w ru; ru.w[0] = rlo; ru.w[1] = rhi;
  return (int64_t)ru.u;
}

/* ---- portable C string routines ----
   The xtensa picolibc strlen/memcpy asm uses word-at-a-time loops and the
   XCHAL_HAVE_LOOPS path; under QEMU's esp32 model strlen miscounts (returns 3
   for "hello world"), which silently truncated every rendered string. Plain C
   versions are slower than the asm but correct everywhere; the linker prefers
   these strong definitions over libc.a's. */
size_t strlen(const char *s) {
  const char *p = s;
  while (*p) p++;
  return (size_t)(p - s);
}
void *memcpy(void *dst, const void *src, size_t n) {
  unsigned char *d = (unsigned char *)dst;
  const unsigned char *s = (const unsigned char *)src;
  while (n--) *d++ = *s++;
  return dst;
}
void *memmove(void *dst, const void *src, size_t n) {
  unsigned char *d = (unsigned char *)dst;
  const unsigned char *s = (const unsigned char *)src;
  if (d == s || n == 0) return dst;
  if (d < s) { while (n--) *d++ = *s++; }
  else { d += n; s += n; while (n--) *--d = *--s; }
  return dst;
}
int memcmp(const void *a, const void *b, size_t n) {
  const unsigned char *x = (const unsigned char *)a, *y = (const unsigned char *)b;
  while (n--) { if (*x != *y) return (int)*x - (int)*y; x++; y++; }
  return 0;
}
int strcmp(const char *a, const char *b) {
  while (*a && *a == *b) { a++; b++; }
  return (int)(unsigned char)*a - (int)(unsigned char)*b;
}

