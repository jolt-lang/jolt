/* jolt_emb.h — the Jolt embedded runtime: a tiny object model behind the
   jolt.backend-c output, for Arduino (AVR), ESP32, and Raspberry Pi targets.

   M1 memory model: every heap object is malloc'd and never freed. The je_alloc
   seam below is where the real strategies land: libgc (Boehm) on ESP32/RPi, a
   compile-time static arena on AVR. Values are kind-tagged structs passed by
   value; heap objects live behind pointers inside them.

   M1 semantic deviations from the JVM Clojure core (documented, gated by
   jolt.backend-c): `/` on two longs yields a double (no rationals), `&` rest
   params bind to a vector (not a lazy seq), no exceptions (je_fail halts). */
#ifndef JOLT_EMB_H
#define JOLT_EMB_H

#include <stdint.h>
#include <stdbool.h>
#include <stddef.h>

#define JE_NORETURN __attribute__((noreturn))

typedef struct je_obj je_obj;

typedef enum {
  JE_NIL, JE_BOOL, JE_LONG, JE_DOUBLE, JE_CHAR,
  JE_KEYWORD, JE_SYMBOL, JE_STRING, JE_VECTOR, JE_MAP,
  JE_CLOSURE, JE_NATIVE
} je_kind;

typedef struct {
  uint8_t kind;
  union { int64_t i; double d; char c; je_obj *p; } u;
} je_val;

/* What a closure dispatches to: captured env, argument array, argument count. */
typedef je_val (*je_fn)(je_val *env, je_val *args, int64_t n);

struct je_obj {
  uint8_t kind;
  int64_t len;              /* string / vector / map length */
  int64_t cap;              /* vector/map capacity (0 for strings) */
  union {
    char *str;              /* JE_STRING: NUL-terminated */
    je_val *items;          /* JE_VECTOR */
    struct { je_val *keys; je_val *vals; } map;                /* JE_MAP */
    struct { je_fn fn; je_val *env; } closure;                 /* JE_CLOSURE */
    struct { je_fn fn; const char *name; } native;             /* JE_NATIVE */
  } u;
};

/* ---- lifecycle / allocation seam ----
   je_boot and je_out_putc are PROVIDED BY THE BSP (emb/bsp): je_boot does
   target init (serial baud, etc.) and je_out_putc writes one char to the
   target console. je_alloc and je_halt have weak defaults in the core (malloc
   and an infinite loop) that a BSP may override. */
void je_boot(void);                       /* BSP: target init */
void je_out_putc(int c);                  /* BSP: one char to the console */
int je_in_getc(bool block);               /* BSP: one console input char, or -1 (none/EOF) */
void *je_alloc(size_t n);                 /* weak: malloc; BSP may override */
JE_NORETURN void je_halt(void);           /* weak: loop; host overrides to exit */
void je_fail(const char *msg);            /* render + je_halt (noreturn) */
void je_fail_obj(je_val v);               /* render value + fail (for :throw) */

/* ---- value constructors ---- */
static inline je_val je_nil(void) { je_val v; v.kind = JE_NIL; v.u.i = 0; return v; }
static inline je_val je_bool(bool b) { je_val v; v.kind = JE_BOOL; v.u.i = b; return v; }
static inline je_val je_int(int64_t i) { je_val v; v.kind = JE_LONG; v.u.i = i; return v; }
static inline je_val je_double(double d) { je_val v; v.kind = JE_DOUBLE; v.u.d = d; return v; }
static inline je_val je_char(char c) { je_val v; v.kind = JE_CHAR; v.u.c = c; return v; }

#define JE_NILV   ((je_val){JE_NIL, {.i = 0}})
#define JE_TRUEV  ((je_val){JE_BOOL, {.i = 1}})
#define JE_FALSEV ((je_val){JE_BOOL, {.i = 0}})

je_val je_string(const char *s, int64_t len);       /* copies */
je_val je_intern(const char *name, je_kind kind);   /* KEYWORD/SYMBOL, cached */
const char *je_kind_name(je_kind k);

/* ---- accessors (fail on kind mismatch) ---- */
int64_t je_as_long(je_val v);
double je_as_double(je_val v);
bool je_truthy(je_val v);
je_obj *je_as_obj(je_val v, je_kind need);
je_val je_as_val(je_obj *o);

/* ---- collections ---- */
je_val je_vec_new(int64_t n);
void je_vec_push(je_val v, je_val x);
int64_t je_count(je_val v);
je_val je_vec_nth(je_val v, int64_t i, je_val dflt, bool has_dflt);
je_val je_map_new(void);
je_val je_map_get(je_val m, je_val k, je_val dflt, bool has_dflt);
je_val je_map_assoc(je_val m, je_val k, je_val x);
je_val je_get(je_val coll, je_val k, je_val dflt, bool has_dflt);
je_val je_assoc(je_val coll, je_val k, je_val x);
je_val je_nth(je_val v, je_val i, je_val dflt, bool has_dflt);
je_val je_vec_of(je_val items);        /* (vec coll): copy a vector */
je_val je_rest(je_val *args, int64_t start, int64_t n); /* & rest param -> vector */
je_val je_strn(je_val *args, int64_t n);                /* (str a b ...): render+concat */

/* ---- closures ---- */
je_val je_make_closure(je_fn f, je_val *env, int64_t n);
je_val je_call(je_val f, je_val *args, int64_t n);
je_val je_native(je_fn f, const char *name);

/* ---- numeric ops (M1 semantics, see header note) ---- */
je_val je_add(je_val a, je_val b);
je_val je_sub(je_val a, je_val b);
je_val je_mul(je_val a, je_val b);
je_val je_div(je_val a, je_val b);     /* double result */
je_val je_quot(je_val a, je_val b);
je_val je_rem(je_val a, je_val b);
je_val je_neg(je_val a);
bool je_num_cmp(je_val a, je_val b, int op);   /* 0:< 1:<= 2:> 3:>= */
je_val je_eq(je_val a, je_val b);     /* deep equality */
je_val je_not(je_val a);
je_val je_to_double(je_val v);
je_val je_to_long(je_val v);

/* ---- memory-mapped I/O (target drivers written in jolt; see emb/PROJECTS.md) ----
   Raw 32-bit register access: je_mmio_read returns the register as a long,
   je_mmio_write stores one and yields nil. On esp32 these reach the GPIO,
   UART, timer and peripheral registers. */
je_val je_mmio_read(je_val addr);
je_val je_mmio_write(je_val addr, je_val val);

/* ---- bitwise ops (jolt.core bit-and/bit-or/... lowered by jolt.backend-c) ---- */
je_val je_bit_and(je_val a, je_val b);
je_val je_bit_or(je_val a, je_val b);
je_val je_bit_xor(je_val a, je_val b);
je_val je_bit_not(je_val a);
je_val je_bit_shift_left(je_val a, je_val b);
je_val je_bit_shift_right(je_val a, je_val b);

/* ---- text ---- */
je_val je_str(je_val v);              /* render any value to a string */
void je_print(je_val v, bool quote_strings, bool newline);

#endif
