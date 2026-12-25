/* jolt_emb.c — the Jolt embedded runtime, M1. Freestanding core.

   No libc printf/inttypes/stdio: integer and double rendering are hand-rolled
   so the same core compiles for AVR (avr-libc), ARM (newlib), and ESP32
   (ESP-IDF/newlib) without pulling in a formatted-printf. Output goes through
   the BSP-provided je_out_putc; je_boot is BSP init. je_alloc (malloc) and
   je_halt (loop) are weak defaults a BSP may override.

   M1 memory model: malloc, never free the program objects (no GC yet).
   Temporary render buffers are freed. Errors render via je_out_putc and halt
   via je_halt. */
#include "jolt_emb.h"

#include <stdlib.h>
#include <string.h>

#define JE_NORETURN __attribute__((noreturn))

/* Portable NaN/Inf tests without libm: GCC builtins expand to comparisons and
   need no library call on any of our targets. */
#if defined(__GNUC__)
#  define je_isnan(x) __builtin_isnan(x)
#  define je_isinf(x) __builtin_isinf(x)
#else
#  include <math.h>
#  define je_isnan(x) isnan(x)
#  define je_isinf(x) isinf(x)
#endif

static bool eq_deep(je_val a, je_val b);

/* ---- weak lifecycle defaults (a BSP may override any of these) ---- */
__attribute__((weak)) void *je_alloc(size_t n) {
  void *p = malloc(n ? n : 1);
  if (!p) je_fail("out of memory");
  return p;
}

__attribute__((weak)) JE_NORETURN void je_halt(void) { for (;;) { } }

/* Targets without an input device (AVR, baremetal) report "no input"; the
   BSPs with a console (esp32 UART0, host stdin) override this. */
__attribute__((weak)) int je_in_getc(bool block) { (void)block; return -1; }

JE_NORETURN void je_fail(const char *msg) {
  static const char pre[] = "jolt-emb: ";
  for (const char *s = pre; *s; s++) je_out_putc((unsigned char)*s);
  for (const char *s = msg ? msg : "(null)"; *s; s++) je_out_putc((unsigned char)*s);
  je_out_putc('\n');
  je_halt();
}

const char *je_kind_name(je_kind k) {
  switch (k) {
    case JE_NIL: return "nil"; case JE_BOOL: return "bool";
    case JE_LONG: return "long"; case JE_DOUBLE: return "double";
    case JE_CHAR: return "char"; case JE_KEYWORD: return "keyword";
    case JE_SYMBOL: return "symbol"; case JE_STRING: return "string";
    case JE_VECTOR: return "vector"; case JE_MAP: return "map";
    case JE_CLOSURE: return "closure"; case JE_NATIVE: return "native";
  }
  return "?";
}

je_val je_as_val(je_obj *o) { je_val v; v.kind = o->kind; v.u.p = o; return v; }

/* ---- interning (keywords, symbols) ---- */
static je_obj **interned;
static int64_t n_interned, cap_interned;

static je_obj *intern_find(const char *name, int64_t len, je_kind kind) {
  for (int64_t i = 0; i < n_interned; i++) {
    je_obj *o = interned[i];
    if (o->kind == kind && o->len == len && !memcmp(o->u.str, name, (size_t)len)) return o;
  }
  return NULL;
}

je_val je_intern(const char *name, je_kind kind) {
  int64_t len = (int64_t)strlen(name);
  je_obj *o = intern_find(name, len, kind);
  if (!o) {
    if (n_interned == cap_interned) {
      cap_interned = cap_interned ? cap_interned * 2 : 16;
      interned = realloc(interned, (size_t)cap_interned * sizeof(je_obj *));
      if (!interned) je_fail("out of memory");
    }
    o = je_alloc(sizeof(je_obj));
    o->kind = kind; o->len = len;
    o->u.str = je_alloc((size_t)len + 1);
    memcpy(o->u.str, name, (size_t)len); o->u.str[len] = 0;
    interned[n_interned++] = o;
  }
  return je_as_val(o);
}

je_val je_string(const char *s, int64_t len) {
  je_obj *o = je_alloc(sizeof(je_obj));
  o->kind = JE_STRING; o->len = len;
  o->u.str = je_alloc((size_t)len + 1);
  memcpy(o->u.str, s, (size_t)len); o->u.str[len] = 0;
  return je_as_val(o);
}

/* ---- accessors ---- */
int64_t je_as_long(je_val v) {
  if (v.kind != JE_LONG) je_fail("expected long, got ");
  return v.u.i;
}
double je_as_double(je_val v) {
  if (v.kind == JE_LONG) return (double)v.u.i;
  if (v.kind == JE_DOUBLE) return v.u.d;
  je_fail("expected number, got non-number");
  return 0;
}
je_obj *je_as_obj(je_val v, je_kind need) {
  if (v.kind != need) je_fail("unexpected kind");
  return v.u.p;
}
bool je_truthy(je_val v) {
  return !(v.kind == JE_NIL || (v.kind == JE_BOOL && !v.u.i));
}

/* ---- hand-rolled number rendering (no printf) ---- */
/* int64 -> decimal into buf, returns char count (no NUL written). */
static int je_itoa(char *buf, int64_t v) {
  int i = 0;
  bool neg = v < 0;
  uint64_t u = neg ? (uint64_t)(-(v + 1)) + 1u : (uint64_t)v; /* safe for INT64_MIN */
  char tmp[24];
  int n = 0;
  if (u == 0) tmp[n++] = '0';
  while (u) { tmp[n++] = (char)('0' + (u % 10)); u /= 10; }
  if (neg) buf[i++] = '-';
  while (n) buf[i++] = tmp[--n];
  return i;
}

/* finite double -> fixed-notation decimal into buf (NUL-terminated), up to 15
   fractional digits with trailing zeros trimmed and at least one after the
   point. Returns char count excluding NUL. */
static int je_dtoa(char *buf, double v) {
  int i = 0;
  if (v < 0) { buf[i++] = '-'; v = -v; }
  int64_t ip = (int64_t)v;                    /* M1 programs stay in range */
  i += je_itoa(buf + i, ip);
  double frac = v - (double)ip;
  buf[i++] = '.';
  char f[20];
  int fn = 0;
  for (int d = 0; d < 15 && frac > 0.0; d++) {
    frac *= 10.0;
    int digit = (int)frac;
    if (digit > 9) digit = 9;
    f[fn++] = (char)('0' + digit);
    frac -= (double)digit;
  }
  while (fn > 0 && f[fn - 1] == '0') fn--;
  if (fn == 0) buf[i++] = '0';
  else { for (int d = 0; d < fn; d++) buf[i++] = f[d]; }
  buf[i] = 0;
  return i;
}

/* ---- growable buffer for rendering ---- */
typedef struct { char *b; int64_t len, cap; } je_buf;

static void buf_ensure(je_buf *o, int64_t extra) {
  if (o->len + extra > o->cap) {
    o->cap = o->cap ? o->cap * 2 : 64;
    while (o->len + extra > o->cap) o->cap *= 2;
    o->b = realloc(o->b, (size_t)o->cap);
    if (!o->b) je_fail("out of memory");
  }
}
static void buf_putc(je_buf *o, char c) { buf_ensure(o, 1); o->b[o->len++] = c; }
static void buf_puts(je_buf *o, const char *s) {
  int64_t n = (int64_t)strlen(s);
  buf_ensure(o, n);
  memcpy(o->b + o->len, s, (size_t)n); o->len += n;
}
static void buf_put_i64(je_buf *o, int64_t v) {
  char tmp[24];
  int n = je_itoa(tmp, v);
  buf_ensure(o, n);
  memcpy(o->b + o->len, tmp, (size_t)n); o->len += n;
}
static void buf_put_double(je_buf *o, double v) {
  char tmp[40];
  int n = je_dtoa(tmp, v);
  buf_ensure(o, n);
  memcpy(o->b + o->len, tmp, (size_t)n); o->len += n;
}

/* ---- rendering ---- */
static void render(je_val v, je_buf *out, bool qs) {
  switch (v.kind) {
    case JE_NIL: buf_puts(out, "nil"); break;
    case JE_BOOL: buf_puts(out, v.u.i ? "true" : "false"); break;
    case JE_LONG: buf_put_i64(out, v.u.i); break;
    case JE_DOUBLE:
      if (je_isnan(v.u.d)) { buf_puts(out, "##NaN"); break; }
      if (je_isinf(v.u.d)) { buf_puts(out, v.u.d < 0 ? "##-Inf" : "##Inf"); break; }
      buf_put_double(out, v.u.d);
      break;
    case JE_CHAR: buf_putc(out, v.u.c); break;
    case JE_KEYWORD: buf_putc(out, ':'); buf_puts(out, v.u.p->u.str); break;
    case JE_SYMBOL: buf_puts(out, v.u.p->u.str); break;
    case JE_STRING:
      if (!qs) { buf_puts(out, v.u.p->u.str); break; }
      buf_putc(out, '"');
      for (int64_t i = 0; i < v.u.p->len; i++) {
        char c = v.u.p->u.str[i];
        if (c == '"' || c == '\\') buf_putc(out, '\\');
        if (c == '\n') { buf_puts(out, "\\n"); continue; }
        if (c == '\t') { buf_puts(out, "\\t"); continue; }
        buf_putc(out, c);
      }
      buf_putc(out, '"');
      break;
    case JE_VECTOR:
      buf_putc(out, '[');
      for (int64_t i = 0; i < v.u.p->len; i++) {
        if (i) buf_putc(out, ' ');
        render(v.u.p->u.items[i], out, true);
      }
      buf_putc(out, ']');
      break;
    case JE_MAP:
      buf_putc(out, '{');
      for (int64_t i = 0; i < v.u.p->len; i++) {
        if (i) buf_putc(out, ' ');
        render(v.u.p->u.map.keys[i], out, true);
        buf_putc(out, ' ');
        render(v.u.p->u.map.vals[i], out, true);
      }
      buf_putc(out, '}');
      break;
    case JE_CLOSURE: buf_puts(out, "#<jolt-closure>"); break;
    case JE_NATIVE:
      buf_puts(out, "#<native ");
      buf_puts(out, v.u.p->u.native.name ? v.u.p->u.native.name : "?");
      buf_putc(out, '>');
      break;
  }
}

je_val je_str(je_val v) {
  je_buf b = {0};
  render(v, &b, false);
  je_val r = je_string(b.b ? b.b : "", b.len);
  free(b.b);
  return r;
}

void je_print(je_val v, bool quote_strings, bool newline) {
  je_buf b = {0};
  render(v, &b, quote_strings);
  for (int64_t i = 0; i < b.len; i++) je_out_putc((unsigned char)b.b[i]);
  if (newline) je_out_putc('\n');
  free(b.b);
}

JE_NORETURN void je_fail_obj(je_val v) {
  je_val s = je_str(v);
  je_fail(s.u.p->u.str);
}

/* ---- collections ---- */
je_val je_vec_new(int64_t n) {
  je_obj *o = je_alloc(sizeof(je_obj));
  o->kind = JE_VECTOR; o->len = n; o->cap = n;
  o->u.items = n ? je_alloc((size_t)n * sizeof(je_val)) : NULL;
  if (n) memset(o->u.items, 0, (size_t)n * sizeof(je_val)); /* JE_NIL is all-zero */
  return je_as_val(o);
}

je_val je_rest(je_val *args, int64_t start, int64_t n) {
  je_val v = je_vec_new(n > start ? n - start : 0);
  for (int64_t i = start; i < n; i++) je_vec_push(v, args[i]);
  return v;
}

je_val je_strn(je_val *args, int64_t n) {
  je_buf b = {0};
  for (int64_t i = 0; i < n; i++) render(args[i], &b, false);
  je_val r = je_string(b.b ? b.b : "", b.len);
  free(b.b);
  return r;
}

void je_vec_push(je_val v, je_val x) {
  je_obj *o = je_as_obj(v, JE_VECTOR);
  if (o->len == o->cap) {
    int64_t nc = o->cap ? o->cap * 2 : 4;
    je_val *ni = realloc(o->u.items, (size_t)nc * sizeof(je_val));
    if (!ni) je_fail("out of memory");
    o->u.items = ni; o->cap = nc;
  }
  o->u.items[o->len++] = x;
}

int64_t je_count(je_val v) {
  switch (v.kind) {
    case JE_STRING: case JE_VECTOR: case JE_MAP: return v.u.p->len;
  }
  je_fail("count of non-collection");
  return 0;
}

je_val je_vec_nth(je_val v, int64_t i, je_val dflt, bool has_dflt) {
  je_obj *o = je_as_obj(v, JE_VECTOR);
  if (i < 0 || i >= o->len) return has_dflt ? dflt : (je_fail("index out of bounds"), JE_NILV);
  return o->u.items[i];
}

je_val je_map_new(void) {
  je_obj *o = je_alloc(sizeof(je_obj));
  o->kind = JE_MAP;
  return je_as_val(o);
}

static void map_grow(je_obj *o) {
  int64_t nc = o->cap ? o->cap * 2 : 4;
  je_val *nk = realloc(o->u.map.keys, (size_t)nc * sizeof(je_val));
  je_val *nv = realloc(o->u.map.vals, (size_t)nc * sizeof(je_val));
  if (!nk || !nv) je_fail("out of memory");
  o->u.map.keys = nk; o->u.map.vals = nv; o->cap = nc;
}

static bool map_find(je_val m, je_val k, je_val *out) {
  je_obj *o = je_as_obj(m, JE_MAP);
  for (int64_t i = 0; i < o->len; i++)
    if (eq_deep(o->u.map.keys[i], k)) { *out = o->u.map.vals[i]; return true; }
  return false;
}

je_val je_map_get(je_val m, je_val k, je_val dflt, bool has_dflt) {
  je_val out;
  return map_find(m, k, &out) ? out : (has_dflt ? dflt : JE_NILV);
}

je_val je_map_assoc(je_val m, je_val k, je_val x) {
  je_obj *o = je_as_obj(m, JE_MAP);
  je_val old;
  if (map_find(m, k, &old)) {
    for (int64_t i = 0; i < o->len; i++)
      if (eq_deep(o->u.map.keys[i], k)) { o->u.map.vals[i] = x; return m; }
  }
  if (o->len == o->cap) map_grow(o);
  o->u.map.keys[o->len] = k;
  o->u.map.vals[o->len] = x;
  o->len++;
  return m;
}

je_val je_get(je_val coll, je_val k, je_val dflt, bool has_dflt) {
  if (coll.kind == JE_VECTOR) {
    int64_t i = je_as_long(k);
    je_obj *o = coll.u.p;
    return (i >= 0 && i < o->len) ? o->u.items[i] : (has_dflt ? dflt : JE_NILV);
  }
  if (coll.kind == JE_MAP) return je_map_get(coll, k, dflt, has_dflt);
  je_fail("get from non-collection");
  return JE_NILV;
}

je_val je_assoc(je_val coll, je_val k, je_val x) {
  if (coll.kind == JE_MAP) return je_map_assoc(coll, k, x);
  if (coll.kind == JE_VECTOR) {
    int64_t i = je_as_long(k);
    je_obj *o = coll.u.p;
    if (i < 0 || i >= o->len) je_fail("assoc index out of bounds");
    o->u.items[i] = x;
    return coll;
  }
  je_fail("assoc into non-collection");
  return JE_NILV;
}

je_val je_nth(je_val v, je_val i, je_val dflt, bool has_dflt) {
  return je_vec_nth(v, je_as_long(i), dflt, has_dflt);
}

je_val je_vec_of(je_val items) {
  je_obj *src = je_as_obj(items, JE_VECTOR);
  je_val v = je_vec_new(src->len);
  memcpy(v.u.p->u.items, src->u.items, (size_t)src->len * sizeof(je_val));
  return v;
}

/* ---- closures ---- */
je_val je_make_closure(je_fn f, je_val *env, int64_t n) {
  je_obj *o = je_alloc(sizeof(je_obj));
  o->kind = JE_CLOSURE; o->len = n;
  o->u.closure.fn = f;
  if (n) {
    o->u.closure.env = je_alloc((size_t)n * sizeof(je_val));
    memcpy(o->u.closure.env, env, (size_t)n * sizeof(je_val));
  }
  return je_as_val(o);
}

je_val je_call(je_val f, je_val *args, int64_t n) {
  if (f.kind == JE_NATIVE) return f.u.p->u.native.fn(NULL, args, n);
  je_obj *o = je_as_obj(f, JE_CLOSURE);
  return o->u.closure.fn(o->u.closure.env, args, n);
}

je_val je_native(je_fn f, const char *name) {
  je_obj *o = je_alloc(sizeof(je_obj));
  o->kind = JE_NATIVE;
  o->u.native.fn = f; o->u.native.name = name;
  return je_as_val(o);
}

/* ---- numeric ops ---- */
static bool num_p(je_val v) { return v.kind == JE_LONG || v.kind == JE_DOUBLE; }

static void num_check2(je_val a, je_val b, const char *what) {
  if (!num_p(a) || !num_p(b)) je_fail(what);
}

static je_val binop(je_val a, je_val b, const char *what, int kind) {
  num_check2(a, b, what);
  bool dbl = a.kind == JE_DOUBLE || b.kind == JE_DOUBLE;
  if (dbl) {
    double r = kind == 0 ? je_as_double(a) + je_as_double(b)
               : kind == 1 ? je_as_double(a) - je_as_double(b)
               : je_as_double(a) * je_as_double(b);
    return je_double(r);
  }
  int64_t r = kind == 0 ? a.u.i + b.u.i : kind == 1 ? a.u.i - b.u.i : a.u.i * b.u.i;
  return je_int(r);
}

je_val je_add(je_val a, je_val b) { return binop(a, b, "arithmetic on non-number", 0); }
je_val je_sub(je_val a, je_val b) { return binop(a, b, "arithmetic on non-number", 1); }
je_val je_mul(je_val a, je_val b) { return binop(a, b, "arithmetic on non-number", 2); }

je_val je_div(je_val a, je_val b) {
  num_check2(a, b, "division of non-number");
  return je_double(je_as_double(a) / je_as_double(b));   /* M1: always double */
}

je_val je_quot(je_val a, je_val b) {
  int64_t x = je_as_long(a), y = je_as_long(b);
  if (y == 0) je_fail("divide by zero");
  return je_int(x / y);
}

je_val je_rem(je_val a, je_val b) {
  int64_t x = je_as_long(a), y = je_as_long(b);
  if (y == 0) je_fail("divide by zero");
  return je_int(x % y);
}

je_val je_neg(je_val a) {
  if (a.kind == JE_LONG) return je_int(-a.u.i);
  if (a.kind == JE_DOUBLE) return je_double(-a.u.d);
  je_fail("neg of non-number");
  return JE_NILV;
}

bool je_num_cmp(je_val a, je_val b, int op) {
  num_check2(a, b, "comparison of non-number");
  double x = je_as_double(a), y = je_as_double(b);
  bool r = op == 0 ? x < y : op == 1 ? x <= y : op == 2 ? x > y : x >= y;
  return r;
}

je_val je_not(je_val a) { return je_bool(!je_truthy(a)); }

je_val je_to_double(je_val v) {
  if (v.kind == JE_LONG) return je_double((double)v.u.i);
  if (v.kind == JE_DOUBLE) return v;
  je_fail("cast to double of non-number");
  return JE_NILV;
}

je_val je_to_long(je_val v) {
  if (v.kind == JE_LONG) return v;
  if (v.kind == JE_DOUBLE) return je_int(je_isnan(v.u.d) ? 0 : (int64_t)v.u.d);
  je_fail("cast to long of non-number");
  return JE_NILV;
}

/* ---- deep equality ---- */
static bool eq_deep(je_val a, je_val b) {
  if (a.kind == JE_LONG && b.kind == JE_DOUBLE) return (double)a.u.i == b.u.d;
  if (a.kind == JE_DOUBLE && b.kind == JE_LONG) return a.u.d == (double)b.u.i;
  if (a.kind != b.kind) return false;
  switch (a.kind) {
    case JE_NIL: return true;
    case JE_BOOL: return a.u.i == b.u.i;
    case JE_CHAR: return a.u.c == b.u.c;
    case JE_LONG: return a.u.i == b.u.i;
    case JE_DOUBLE: return a.u.d == b.u.d;
    case JE_STRING: return a.u.p->len == b.u.p->len &&
                           !memcmp(a.u.p->u.str, b.u.p->u.str, (size_t)a.u.p->len);
    case JE_VECTOR:
      if (a.u.p->len != b.u.p->len) return false;
      for (int64_t i = 0; i < a.u.p->len; i++)
        if (!eq_deep(a.u.p->u.items[i], b.u.p->u.items[i])) return false;
      return true;
    case JE_MAP: {
      if (a.u.p->len != b.u.p->len) return false;
      for (int64_t i = 0; i < a.u.p->len; i++) {
        je_val v;
        if (!map_find(b, a.u.p->u.map.keys[i], &v) || !eq_deep(v, a.u.p->u.map.vals[i]))
          return false;
      }
      return true;
    }
    default: return a.u.p == b.u.p;   /* interned keywords/symbols, closures */
  }
}

je_val je_eq(je_val a, je_val b) { return je_bool(eq_deep(a, b)); }

/* ---- memory-mapped I/O ----
   Raw 32-bit register access for target drivers written in jolt (Phase 1:
   ESP32 GPIO blink/button). je_as_long fails on non-numbers, so the address
   and value are validated like every other cast. */
je_val je_mmio_read(je_val addr) {
  return je_int((int64_t)(*(volatile uint32_t *)(uintptr_t)je_as_long(addr)));
}

je_val je_mmio_write(je_val addr, je_val val) {
  *(volatile uint32_t *)(uintptr_t)je_as_long(addr) = (uint32_t)je_as_long(val);
  return JE_NILV;
}

/* ---- bitwise ops (jolt.core bit-and/bit-or/bit-xor/bit-not/bit-shift-*) ----
   64-bit semantics on the long tower, like clojure.core on the JVM; shifts
   out of range yield 0 (Clojure's long-shift behavior), never C UB. */
je_val je_bit_and(je_val a, je_val b) {
  return je_int((int64_t)((uint64_t)je_as_long(a) & (uint64_t)je_as_long(b)));
}

je_val je_bit_or(je_val a, je_val b) {
  return je_int((int64_t)((uint64_t)je_as_long(a) | (uint64_t)je_as_long(b)));
}

je_val je_bit_xor(je_val a, je_val b) {
  return je_int((int64_t)((uint64_t)je_as_long(a) ^ (uint64_t)je_as_long(b)));
}

je_val je_bit_not(je_val a) { return je_int(~je_as_long(a)); }

je_val je_bit_shift_left(je_val a, je_val b) {
  int64_t n = je_as_long(b);
  return je_int((n < 0 || n > 63) ? 0 : (je_as_long(a) << n));
}

je_val je_bit_shift_right(je_val a, je_val b) {
  int64_t n = je_as_long(b);
  return je_int((n < 0 || n > 63) ? 0 : (je_as_long(a) >> n));
}
