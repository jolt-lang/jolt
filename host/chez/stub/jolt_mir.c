/* jolt's JIT for native regions (stdlib/jolt/native): a region's C, compiled
   in this process by MIR's C compiler (vendor/mir, c2mir) the first time the
   region's call site loads, so a region runs as native code in the REPL and
   under jolt run as it does in a binary jolt build linked it into.

   The release jolt links this file and MIR in (build-jolt.ss), and jolt build
   --jit links them into a binary, compiled for the machine it is for
   (build.ss bld-mir-objects); a source checkout loads them as one shared
   object, target/mir/libjoltmir (make mirlib).
   host/chez/java/natives-array.ss finds jolt_mir_compile in each case.

   A region's C reaches the JIT exactly as cc sees it in a build, but c2mir
   predefines __MIRC__, and under it the prelude (stdlib/jolt/native/emit.clj)
   takes three things from here rather than from headers a machine without a
   C toolchain may not carry:
     jolt_mir_status       the status of the region this thread ran last. MIR
                           has no thread-local storage, so every JIT'd region
                           shares this one, as every region a build links
                           shares the translation unit's.
     jolt_mir_stack_limit  the lowest stack address a recursive helper may
                           enter at (the thread's stack less HEADROOM).
     jolt_mir_frame        an address in the caller's frame, for the helper's
                           check against that limit.
   Everything else a region calls (malloc, sqrt, a defextern's function) is
   resolved in the process's global scope, then by the resolver jolt passes
   in (host/chez/java/ffi.ss jolt-mir-resolver-entry), which looks in each
   library ffi/load-library or :jolt/native opened and then in Chez's own
   foreign-entry (jolt_mir_find_symbol). */
#if defined(_WIN32)
/* GetCurrentThreadStackLimits is Windows 8's; mingw declares it only from there,
   as of the first header that reads this */
#if !defined(_WIN32_WINNT) || _WIN32_WINNT < 0x0602
#undef _WIN32_WINNT
#define _WIN32_WINNT 0x0602
#endif
#elif !defined(_GNU_SOURCE)
#define _GNU_SOURCE /* RTLD_DEFAULT, on glibc */
#endif
/* What jolt build --jit --target may ask of MIR that it can't do, said here in a
   sentence: this file is compiled first. */
#if defined(__APPLE__)
#include <TargetConditionals.h>
#if TARGET_OS_IPHONE
#error "MIR cannot generate code in an iOS app, so it cannot make native regions: build without --jit"
#endif
#endif
#if !defined(__x86_64__) && !defined(_M_AMD64) && !defined(__aarch64__) && !defined(__PPC64__) \
  && !defined(__s390x__) && !(defined(__riscv) && __riscv_xlen == 64)
#error "MIR has no code generator for this machine, so it cannot make native regions: build without --jit"
#endif
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <setjmp.h>
#include <stdarg.h>
#include "mir.h"
#include "mir-gen.h"
#include "c2mir/c2mir.h"
/* MIR's own calls for mapping code pages; mir.o has the first name already */
#define default_mem_protect jolt_mir_mem_protect
#include "mir-code-alloc-default.c"
#undef default_mem_protect
#ifndef JOLT_MIR_PATCHES
#error "compile MIR from the patched copy host/chez/mir-source.sh prints, not vendor/mir"
#endif
#if (defined(__x86_64__) || defined(_M_X64)) && (defined(__GNUC__) || defined(__clang__))
#include <cpuid.h>
#endif

#if defined(_WIN32)
#include <windows.h>
#define JOLT_MIR_EXPORT __declspec(dllexport)
#else
#include <pthread.h>
#include <dlfcn.h>
#define JOLT_MIR_EXPORT __attribute__((visibility("default")))
#endif

/* the layout of the prelude's jn_out */
typedef struct {
  int64_t code; int64_t a; int64_t b; double d; int64_t len;
  uintptr_t stack_lo; uintptr_t stack_thr;
} jolt_mir_out;

static _Thread_local jolt_mir_out jolt_mir_tls;

JOLT_MIR_EXPORT jolt_mir_out *jolt_mir_status(void) { return &jolt_mir_tls; }

JOLT_MIR_EXPORT __attribute__((noinline)) uintptr_t jolt_mir_frame(void) {
  volatile char here = 0;
  return (uintptr_t)&here;
}

#if defined(__linux__)
int pthread_getattr_np(pthread_t, pthread_attr_t *);
#endif

/* The prelude's jn_stack_limit_slow, for the JIT: read once per thread. */
JOLT_MIR_EXPORT uintptr_t jolt_mir_stack_limit(uintptr_t headroom) {
  if (jolt_mir_tls.stack_lo) return jolt_mir_tls.stack_lo;
  uintptr_t lo = 0, size = 0;
#if defined(__APPLE__)
  uintptr_t hi = (uintptr_t)pthread_get_stackaddr_np(pthread_self());
  size = pthread_get_stacksize_np(pthread_self());
  lo = hi - size;
#elif defined(__linux__)
  pthread_attr_t at; void *addr; size_t sz;
  if (pthread_getattr_np(pthread_self(), &at) == 0) {
    if (pthread_attr_getstack(&at, &addr, &sz) == 0) { lo = (uintptr_t)addr; size = sz; }
    pthread_attr_destroy(&at);
  }
#elif defined(_WIN32)
  ULONG_PTR l = 0, h = 0;
  GetCurrentThreadStackLimits(&l, &h);
  lo = (uintptr_t)l; size = (uintptr_t)(h - l);
#endif
  uintptr_t head = size / 4 < headroom ? size / 4 : headroom;
  jolt_mir_tls.stack_lo = size ? lo + head : 1;
  return jolt_mir_tls.stack_lo;
}

/* --- the compiler ----------------------------------------------------------
   Each compile has a MIR context of its own, used under the caller's lock (Chez
   holds a mutex around every call here) and finished before the compile
   returns, so what a region costs once it is compiled is its code and
   constants: MIR's own data for one, some 800 KB, goes back. A program that
   makes regions while it runs (jolt.native/native-fn) would otherwise keep all
   of it. What generated code uses is taken out of the context first
   (jolt_mir_keep). A failure MIR reports through its error function longjmps
   back to jolt_mir_compile, where the context cannot be trusted enough to
   finish: it is abandoned, which leaks it and touches no other region. */
static MIR_context_t jolt_mir_ctx;
static int64_t jolt_mir_abandoned_n;
static long jolt_mir_modules;
static jmp_buf *jolt_mir_jmp;
static char jolt_mir_msg[4096];
static void *(*jolt_mir_resolver)(const char *);

static void MIR_NO_RETURN jolt_mir_on_error(MIR_error_type_t type, const char *fmt, ...) {
  va_list ap;
  (void)type;
  va_start(ap, fmt);
  vsnprintf(jolt_mir_msg, sizeof jolt_mir_msg, fmt, ap);
  va_end(ap);
  if (jolt_mir_jmp) longjmp(*jolt_mir_jmp, 1);
  abort();
}

/* A name first resolves in the process's global scope, which is where a call
   from a region jolt build linked in binds: an interposed definition (an
   LD_PRELOADed ASan or jemalloc) wins there. Chez's foreign-entry walks its
   shared objects newest first, each in its own local scope, so it answered by
   whichever object was loaded last: with libjoltmir newest, glibc's free (it
   does not link the interposer); with a sanitized object newest, ASan's calloc.
   MIR keeps the first answer for a name in the context, so regions compiled
   at different points paired one allocator's calloc with the other's free.
   jolt's resolver is the fallback, for a name the global scope lacks: it
   dlsyms each library ffi/load-library or :jolt/native opened (RTLD_LOCAL, so
   not in the global scope), as a defcfn binding of the name would, then asks
   Chez's foreign-entry. */
static void *jolt_mir_find_symbol(const char *name) {
  void *p = NULL;
#if !defined(_WIN32)
  p = dlsym(RTLD_DEFAULT, name);
#endif
  if (p == NULL && jolt_mir_resolver) p = jolt_mir_resolver(name);
  return p;
}

/* The link's resolver: the import check before it already found every name,
   so a miss here is MIR's own (an internal one it did not report earlier). */
static void *jolt_mir_resolve(const char *name) {
  void *p = jolt_mir_find_symbol(name);
  /* MIR's link raises on a NULL: name the symbol rather than its message */
  if (p == NULL) {
    snprintf(jolt_mir_msg, sizeof jolt_mir_msg, "undefined symbol %s", name);
    if (jolt_mir_jmp) longjmp(*jolt_mir_jmp, 1);
  }
  return p;
}

/* Where c2mir looks for a header a region includes (a defextern's :header)
   beyond the system's own: each directory JOLT_MIR_INCLUDE lists, and on
   Android Termux's $PREFIX/include, which c2mir's /usr/include misses. Read
   once; the strings live as long as the process. */
#if defined(_WIN32)
#define JOLT_MIR_PATH_SEP ';'
#else
#define JOLT_MIR_PATH_SEP ':'
#endif
static const char *jolt_mir_incs[64];
/* zero-initialized, so .bss: the footprint gate keeps .data to the boot arrays */
static size_t jolt_mir_incs_n;
static int jolt_mir_incs_ready;
static void jolt_mir_add_inc(const char *dir, size_t len) {
  if (len == 0 || jolt_mir_incs_n >= 64) return;
  char *d = malloc(len + 1);
  if (!d) return;
  memcpy(d, dir, len);
  d[len] = 0;
  jolt_mir_incs[jolt_mir_incs_n++] = d;
}
static void jolt_mir_init_incs(void) {
  if (jolt_mir_incs_ready) return;
  jolt_mir_incs_ready = 1;
  const char *env = getenv("JOLT_MIR_INCLUDE");
  while (env && *env) {
    const char *end = strchr(env, JOLT_MIR_PATH_SEP);
    size_t len = end ? (size_t)(end - env) : strlen(env);
    jolt_mir_add_inc(env, len);
    env = end ? end + 1 : NULL;
  }
#if defined(__ANDROID__)
  const char *prefix = getenv("PREFIX");
  if (prefix && *prefix) {
    char buf[1024];
    int n = snprintf(buf, sizeof buf, "%s/include", prefix);
    if (n > 0 && (size_t)n < sizeof buf) jolt_mir_add_inc(buf, (size_t)n);
  }
#endif
}

/* --- the machine the JIT compiles for -------------------------------------------
   A region's (on guard ...) bodies are chosen by the C preprocessor. jolt build
   compiles for the build machine's baseline (no -march), so __AVX2__ and its
   kin are off there; the JIT compiles on the machine that runs the code, so it
   defines the GCC macro of each feature this CPU has, as cc -march=native
   does, and a guard picks the body for it. Bit k of jolt_mir_cpu_features is
   feature k of jolt_mir_feature_macro; JOLT_MIR_CPU=baseline keeps only what
   every core of the architecture has (Advanced SIMD on AArch64, which cc
   defines __ARM_NEON for by default; x86-64's SSE and SSE2 are always on). */
#define JOLT_MIR_NFEATURES 14
static const char *jolt_mir_feature_macro(int k) {
  switch (k) {
  case 0: return "__SSE4_1__";
  case 1: return "__SSE4_2__";
  case 2: return "__POPCNT__";
  case 3: return "__AVX__";
  case 4: return "__AVX2__";
  case 5: return "__FMA__";
  case 6: return "__BMI2__";
  case 7: return "__AVX512F__";
  case 8: return "__ARM_NEON";
  case 9: return "__SSE3__";
  case 10: return "__SSSE3__";
  case 11: return "__BMI__";
  case 12: return "__F16C__";
  case 13: return "__LZCNT__";
  default: return NULL;
  }
}

JOLT_MIR_EXPORT const char *jolt_mir_feature_name(int64_t k) {
  return k >= 0 && k < JOLT_MIR_NFEATURES ? jolt_mir_feature_macro((int)k) : NULL;
}

JOLT_MIR_EXPORT int64_t jolt_mir_cpu_features(void) {
  int64_t f = 0;
#if defined(__aarch64__) || defined(_M_ARM64)
  f |= 1 << 8; /* Advanced SIMD is part of every AArch64 core */
#endif
  const char *env = getenv("JOLT_MIR_CPU");
  if (env && strcmp(env, "baseline") == 0) return f;
#if (defined(__x86_64__) || defined(_M_X64)) && (defined(__GNUC__) || defined(__clang__))
  __builtin_cpu_init();
  if (__builtin_cpu_supports("sse3")) f |= 1 << 9;
  if (__builtin_cpu_supports("ssse3")) f |= 1 << 10;
  if (__builtin_cpu_supports("bmi")) f |= 1 << 11;
  if (__builtin_cpu_supports("sse4.1")) f |= 1 << 0;
  if (__builtin_cpu_supports("sse4.2")) f |= 1 << 1;
  if (__builtin_cpu_supports("popcnt")) f |= 1 << 2;
  if (__builtin_cpu_supports("avx")) f |= 1 << 3;
  if (__builtin_cpu_supports("avx2")) f |= 1 << 4;
  if (__builtin_cpu_supports("fma")) f |= 1 << 5;
  if (__builtin_cpu_supports("bmi2")) f |= 1 << 6;
  if (__builtin_cpu_supports("avx512f")) f |= 1 << 7;
  {
    /* F16C and LZCNT by CPUID: not every compiler's __builtin_cpu_supports
       knows their names. F16C is VEX-encoded, so it needs the OS's AVX state
       too, which the avx answer above already checked. */
    unsigned a, b, c, d;
    if ((f & (1 << 3)) && __get_cpuid(1, &a, &b, &c, &d) && (c & (1u << 29))) f |= 1 << 12;
    if (__get_cpuid(0x80000001u, &a, &b, &c, &d) && (c & (1u << 5))) f |= 1 << 13;
  }
#endif
  return f;
}

typedef struct { const char *s; size_t i; } jolt_mir_src;
static int jolt_mir_getc(void *data) {
  jolt_mir_src *src = data;
  unsigned char c = (unsigned char)src->s[src->i];
  if (c == 0) return EOF;
  src->i++;
  return c;
}

/* How many contexts a failure inside MIR has abandoned (the native gate checks
   that a region which does not link is not one). */
JOLT_MIR_EXPORT int64_t jolt_mir_abandoned(void) { return jolt_mir_abandoned_n; }

/* A compiled region: the address of each function its C defines. */
typedef struct { char *name; void *addr; } jolt_mir_fn;
typedef struct { size_t n; jolt_mir_fn fn[]; } jolt_mir_code;

/* --- where a region's code goes ------------------------------------------------
   Regions lie one after another in blocks of address space mapped here and never
   unmapped: MIR reserves 128 MB of it for each context, too much to leave behind for
   every region. The next one's code starts at jolt_mir_next. A compile's context
   takes its pages from there on, and only a compile that succeeded moves
   jolt_mir_next, past the code it wrote (jolt_mir_keep_code). What a failed one took
   is taken again by the next, so no context is handed a byte of a region that was
   kept. */
#define JOLT_MIR_BLOCK ((size_t)1 << 20)
static uint8_t *jolt_mir_next;
static uint8_t *jolt_mir_taken; /* the end of what this compile's context asked for */
static uint8_t *jolt_mir_last;  /* the start of what it asked for last */
static uint8_t *jolt_mir_bound; /* the end of the block they are in */

static void *jolt_mir_map(size_t len, void *user_data) {
  if ((size_t)(jolt_mir_bound - jolt_mir_taken) < len) {
    size_t size = 2 * len < JOLT_MIR_BLOCK ? JOLT_MIR_BLOCK : 2 * len;
    uint8_t *mem = default_mem_map(size, user_data);
    if (mem == MAP_FAILED) {
      /* without the reservation it asks for as the context is made, MIR maps a page
         at a time; without those it writes through what it gets here */
      if (jolt_mir_ctx != NULL) jolt_mir_on_error(MIR_alloc_error, "no memory for its code");
      return mem;
    }
    jolt_mir_next = jolt_mir_taken = mem;
    jolt_mir_bound = mem + size;
  }
  jolt_mir_last = jolt_mir_taken;
  jolt_mir_taken += len;
  return jolt_mir_last;
}

static int jolt_mir_unmap(void *addr, size_t len, void *user_data) {
  (void)addr; (void)len; (void)user_data;
  return 0;
}

static uintptr_t jolt_mir_page(void) {
#if defined(_WIN32)
  SYSTEM_INFO info;
  GetSystemInfo(&info);
  return info.dwPageSize;
#else
  return (uintptr_t)sysconf(_SC_PAGESIZE);
#endif
}

/* MIR passes the address a range starts at, which mprotect wants to be a page's. */
static int jolt_mir_protect(void *addr, size_t len, MIR_mem_protect_t prot, void *user_data) {
  uintptr_t start = (uintptr_t)addr / jolt_mir_page() * jolt_mir_page();
  if (jolt_mir_mem_protect((void *)start, (uintptr_t)addr + len - start, prot, user_data) == 0)
    return 0;
  /* it would write the code all the same */
  jolt_mir_on_error(MIR_alloc_error, "the system does not allow writing its code");
}

/* The code CTX wrote is kept, and may run on any thread from here on. The next region
   starts right behind it, and nothing writes to a byte of it again. The page the two
   may share is written while a thread runs the first: it stays executable all the
   while, since the protection MIR gives a page it writes includes that, and on Apple
   silicon the switch to writing is the compiling thread's alone
   (pthread_jit_write_protect_np).
     An x86-64 macOS build runs under Rosetta on Apple silicon, where a write to a page
   that another thread is running can fault however the page is protected. There the
   next region starts a page later, so that no page with code is written again; and as
   far into that page as this one's code ended, since caches place code by the low bits
   of its address, and with every region at the start of a page, calls to eight or more
   take each other's place.
     Branch predictors go by those bits too. So the next region starts 16 bytes further
   into a cache line than this one did: with all of them at the same place in one,
   calls to 64 regions in turn take a quarter longer.
     MIR fills each range it took from its start, and goes back to an earlier one only
   for a function that fits what is left of it: then all it took counts as written. */
#if defined(__APPLE__) && defined(__x86_64__)
#define JOLT_MIR_OWN_PAGES 1
#else
#define JOLT_MIR_OWN_PAGES 0
#endif
static void jolt_mir_keep_code(MIR_context_t ctx) {
  uint8_t *end = _MIR_get_new_code_addr(ctx, 0);
  if (end < jolt_mir_last || end > jolt_mir_taken) end = jolt_mir_taken;
  uintptr_t at = ((uintptr_t)end + 15) / 16 * 16 + (JOLT_MIR_OWN_PAGES ? jolt_mir_page() : 0);
  at += ((uintptr_t)jolt_mir_next + 16 - at) % 64;
  jolt_mir_next = at < (uintptr_t)jolt_mir_bound ? (uint8_t *)at : jolt_mir_bound;
}

/* filled in by jolt_mir_compile, so .bss: the footprint gate keeps .data to the
   boot arrays */
static struct MIR_code_alloc jolt_mir_code_alloc;

/* Take what MODULE's code uses out of the context, and answer its functions, or
   NULL without memory for them (having taken nothing). Besides its own pages
   the code reads each data and bss item's section, which MIR frees with the
   item whose address starts it (section_head_p), and a floating constant right
   where its data item holds it (u.data->u.els, in every mir-gen target): both
   are left allocated, for as long as the code is. */
static jolt_mir_code *jolt_mir_keep(MIR_module_t module) {
  size_t n = 0;
  MIR_item_t it;
  for (it = DLIST_HEAD(MIR_item_t, module->items); it != NULL; it = DLIST_NEXT(MIR_item_t, it))
    if (it->item_type == MIR_func_item) n++;
  jolt_mir_code *code = malloc(sizeof *code + n * sizeof code->fn[0]);
  if (code == NULL) return NULL;
  code->n = 0;
  for (it = DLIST_HEAD(MIR_item_t, module->items); it != NULL; it = DLIST_NEXT(MIR_item_t, it)) {
    if (it->item_type != MIR_func_item) continue;
    size_t len = strlen(it->u.func->name) + 1;
    char *name = malloc(len);
    if (name == NULL) {
      while (code->n > 0) free(code->fn[--code->n].name);
      free(code);
      return NULL;
    }
    memcpy(name, it->u.func->name, len);
    code->fn[code->n].name = name;
    code->fn[code->n++].addr = it->addr;
  }
  for (it = DLIST_HEAD(MIR_item_t, module->items); it != NULL; it = DLIST_NEXT(MIR_item_t, it)) {
    it->section_head_p = 0;
    if (it->item_type == MIR_data_item) it->u.data = NULL; /* freed as free(NULL) */
  }
  return code;
}

/* Finish the context. An error in here abandons it instead, and leaves what the
   compile reported alone. */
static void jolt_mir_finish(void) {
  jmp_buf here;
  static char reported[sizeof jolt_mir_msg];
  memcpy(reported, jolt_mir_msg, sizeof reported);
  jolt_mir_jmp = &here;
  if (setjmp(here)) {
    jolt_mir_abandoned_n++;
    memcpy(jolt_mir_msg, reported, sizeof reported);
  } else {
    c2mir_finish(jolt_mir_ctx);
    MIR_gen_finish(jolt_mir_ctx);
    MIR_finish(jolt_mir_ctx);
  }
  jolt_mir_ctx = NULL;
  jolt_mir_jmp = NULL;
}

/* What the last failed compile reported. */
JOLT_MIR_EXPORT const char *jolt_mir_error(void) { return jolt_mir_msg; }

/* Compile SRC, a region's C, and generate its code. Answers what jolt_mir_lookup
   finds its functions in, or NULL with the reason in jolt_mir_error.
   RESOLVE answers the address of a C name the source uses but does not define,
   or NULL. */
JOLT_MIR_EXPORT void *jolt_mir_compile(const char *src, void *(*resolve)(const char *)) {
  jmp_buf here;
  MIR_module_t module = NULL;
  FILE *volatile messages = NULL; /* assigned after setjmp, read on its longjmp path */
  jolt_mir_msg[0] = 0;
  jolt_mir_resolver = resolve;
  jolt_mir_jmp = &here;
  if (setjmp(here)) {
    if (jolt_mir_ctx != NULL) jolt_mir_abandoned_n++;
    jolt_mir_ctx = NULL;
    jolt_mir_jmp = NULL;
    if (messages) fclose(messages);
    if (!jolt_mir_msg[0]) snprintf(jolt_mir_msg, sizeof jolt_mir_msg, "MIR failed");
    return NULL;
  }
  jolt_mir_code_alloc.mem_map = jolt_mir_map;
  jolt_mir_code_alloc.mem_unmap = jolt_mir_unmap;
  jolt_mir_code_alloc.mem_protect = jolt_mir_protect;
  jolt_mir_taken = jolt_mir_next;
  jolt_mir_ctx = NULL; /* until it is made (jolt_mir_map) */
  jolt_mir_ctx = MIR_init2(NULL, &jolt_mir_code_alloc);
  MIR_set_error_func(jolt_mir_ctx, jolt_mir_on_error);
  c2mir_init(jolt_mir_ctx);
  MIR_gen_init(jolt_mir_ctx);
  MIR_gen_set_optimize_level(jolt_mir_ctx, 2);
  struct c2mir_options opts;
  memset(&opts, 0, sizeof opts);
  messages = tmpfile();
  opts.message_file = messages;
  opts.module_num = ++jolt_mir_modules;
  jolt_mir_init_incs();
  opts.include_dirs = jolt_mir_incs;
  opts.include_dirs_num = jolt_mir_incs_n;
  /* the running CPU's feature macros, and SSE/SSE2, which every x86-64 has */
  struct c2mir_macro_command macros[JOLT_MIR_NFEATURES + 2];
  size_t nmacros = 0;
#if defined(__x86_64__) || defined(_M_X64)
  macros[nmacros].def_p = 1; macros[nmacros].name = "__SSE__"; macros[nmacros].def = "1"; nmacros++;
  macros[nmacros].def_p = 1; macros[nmacros].name = "__SSE2__"; macros[nmacros].def = "1"; nmacros++;
#endif
  int64_t feats = jolt_mir_cpu_features();
  for (int k = 0; k < JOLT_MIR_NFEATURES; k++)
    if (feats & ((int64_t)1 << k)) {
      macros[nmacros].def_p = 1;
      macros[nmacros].name = jolt_mir_feature_macro(k);
      macros[nmacros].def = "1";
      nmacros++;
    }
  opts.macro_commands = macros;
  opts.macro_commands_num = nmacros;
  jolt_mir_src in = {src, 0};
  int ok = c2mir_compile(jolt_mir_ctx, &opts, jolt_mir_getc, &in, "native-region.c", NULL);
  if (!ok) {
    size_t n = 0;
    if (messages) {
      rewind(messages);
      n = fread(jolt_mir_msg, 1, sizeof jolt_mir_msg - 1, messages);
    }
    jolt_mir_msg[n] = 0;
    if (n == 0) snprintf(jolt_mir_msg, sizeof jolt_mir_msg, "c2mir could not compile the region");
    if (messages) fclose(messages);
    jolt_mir_finish();
    return NULL;
  }
  if (messages) fclose(messages);
  messages = NULL;
  module = DLIST_TAIL(MIR_module_t, *MIR_get_module_list(jolt_mir_ctx));
  /* every name it imports must resolve before anything is loaded: MIR's link
     reports a missing one through the error function, after which the context
     cannot be trusted. The names MIR's generator adds itself (mir.*) come
     later, during the link. A region imports nothing from another region, so
     jolt_mir_find_symbol answers for every name, as at the link. */
  for (MIR_item_t it = DLIST_HEAD(MIR_item_t, module->items); it != NULL;
       it = DLIST_NEXT(MIR_item_t, it)) {
    if (it->item_type != MIR_import_item) continue;
    const char *name = it->u.import_id;
    if (jolt_mir_find_symbol(name) != NULL) continue;
    snprintf(jolt_mir_msg, sizeof jolt_mir_msg, "undefined symbol %s", name);
    jolt_mir_finish();
    return NULL;
  }
  MIR_load_module(jolt_mir_ctx, module);
  MIR_link(jolt_mir_ctx, MIR_set_gen_interface, jolt_mir_resolve);
  jolt_mir_code *code = jolt_mir_keep(module);
  if (code != NULL)
    jolt_mir_keep_code(jolt_mir_ctx);
  else
    snprintf(jolt_mir_msg, sizeof jolt_mir_msg, "out of memory");
  jolt_mir_finish();
  return code;
}

/* The address of the function NAME in CODE, a region jolt_mir_compile answered,
   or NULL. */
JOLT_MIR_EXPORT void *jolt_mir_lookup(void *code, const char *name) {
  jolt_mir_code *c = code;
  for (size_t i = 0; i < c->n; i++)
    if (strcmp(c->fn[i].name, name) == 0) return c->fn[i].addr;
  return NULL;
}

/* Hand ADD (Chez's Sforeign_symbol) every function here that jolt or a region's
   code asks for by name. A library's stub calls it: a host that opens the library
   RTLD_LOCAL hides these from the lookups that find them in an executable. */
JOLT_MIR_EXPORT void jolt_mir_register(void (*add)(const char *, void *)) {
#define JOLT_MIR_ADD(f) add(#f, (void *)f)
  JOLT_MIR_ADD(jolt_mir_compile);
  JOLT_MIR_ADD(jolt_mir_lookup);
  JOLT_MIR_ADD(jolt_mir_error);
  JOLT_MIR_ADD(jolt_mir_abandoned);
  JOLT_MIR_ADD(jolt_mir_cpu_features);
  JOLT_MIR_ADD(jolt_mir_feature_name);
  JOLT_MIR_ADD(jolt_mir_status);
  JOLT_MIR_ADD(jolt_mir_stack_limit);
  JOLT_MIR_ADD(jolt_mir_frame);
#undef JOLT_MIR_ADD
}
