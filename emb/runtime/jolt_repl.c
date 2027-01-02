/* jolt_repl.c — a read-eval-print loop over the jolt numeric tower.

   Phase 2 of the jolt-emb project ladder: the REPL is the agent's own
   debugging channel — type an expression on the console (QEMU serial, host
   stdin), get the result back. It is the same C on every target: the BSP
   supplies je_in_getc (esp32 UART0 RX, host stdin) and je_out_putc.

   M1 semantics, matching the runtime: `/` on two longs yields a double
   (2.5, not 1/2), strings render quoted in results, errors are messages that
   keep the loop alive (the REPL type-checks before calling runtime ops, so no
   je_fail path can halt the firmware). Supported: numbers (int/double),
   true/false/nil, "strings", + - * / quot rem, < <= > >= =, not, neg, str,
   and (quit).

   Built as its own firmware image (bin/jolt-emb build esp32-repl /
   host-repl); a jolt program image carries the compiled program, not this. */
#include "jolt_emb.h"

#include <stdbool.h>
#include <stdlib.h>
#include <string.h>

#define REPL_LINE_MAX 256

static char repl_line[REPL_LINE_MAX + 1];
static int repl_line_len;
static bool repl_quit;

static void repl_puts(const char *s) { while (*s) je_out_putc((unsigned char)*s++); }

/* ---- line reading with echo (Phase 2 step 1: UART echo) ----
   Backspace/DEL erases; \n or \r ends the line. Returns false on input EOF
   (host: end of a piped script — the REPL exits; esp32: never, it polls). */
static bool repl_read_line(void) {
  repl_line_len = 0;
  for (;;) {
    int c = je_in_getc(true);
    if (c < 0) { repl_puts("\n"); return false; }
    je_out_putc(c);                                    /* echo */
    if (c == '\n' || c == '\r') { je_out_putc('\n'); break; }
    if (c == 127 || c == 8) {
      if (repl_line_len > 0) {
        repl_line_len--;
        je_out_putc(8); je_out_putc(' '); je_out_putc(8);
      }
      continue;
    }
    if (repl_line_len < REPL_LINE_MAX) repl_line[repl_line_len++] = (char)c;
    /* longer lines: ignore the overflow, keep what fits */
  }
  repl_line[repl_line_len] = 0;
  return true;
}

/* ---- parse & eval: single pass over the line, errors as messages ---- */

typedef struct { const char *s; int pos; const char *err; } repl_p;

static void repl_skip_ws(repl_p *p) {
  while (p->s[p->pos] == ' ' || p->s[p->pos] == '\t') p->pos++;
}
static bool repl_at_end(repl_p *p) { return p->s[p->pos] == 0; }
static bool repl_set_err(repl_p *p, const char *msg) { if (!p->err) p->err = msg; return false; }

static char repl_errbuf[96];
static const char *repl_errf2(const char *a, const char *b) {
  int i = 0;
  while (*a && i < (int)sizeof repl_errbuf - 1) repl_errbuf[i++] = *a++;
  while (*b && i < (int)sizeof repl_errbuf - 1) repl_errbuf[i++] = *b++;
  repl_errbuf[i] = 0;
  return repl_errbuf;
}

/* Read a bare atom (up to whitespace / ')' / end) into buf; returns length. */
static int repl_read_atom(repl_p *p, char *buf, int cap) {
  int n = 0;
  repl_skip_ws(p);
  while (!repl_at_end(p) && p->s[p->pos] != ')' &&
         p->s[p->pos] != ' ' && p->s[p->pos] != '\t') {
    if (n < cap - 1) buf[n++] = p->s[p->pos];
    p->pos++;
  }
  buf[n] = 0;
  return n;
}

static bool repl_parse_string(repl_p *p, je_val *out) {
  p->pos++;                                   /* opening quote */
  char buf[REPL_LINE_MAX];
  int n = 0;
  for (;;) {
    char c = p->s[p->pos];
    if (c == 0) return repl_set_err(p, "unterminated string");
    p->pos++;
    if (c == '\\' && p->s[p->pos]) {
      char e = p->s[p->pos++];
      if (e == 'n') c = '\n';
      else if (e == 't') c = '\t';
      else c = e;
    } else if (c == '"') break;
    if (n < REPL_LINE_MAX - 1) buf[n++] = c;
  }
  *out = je_string(buf, n);
  return true;
}

/* an atom is a number literal when: optional '-', digits, at most one '.' */
static bool repl_number_p(const char *a) {
  const char *s = a;
  if (*s == '-') s++;
  bool dot = false, digit = false;
  while (*s) {
    if (*s >= '0' && *s <= '9') digit = true;
    else if (*s == '.' && !dot) dot = true;
    else return false;
    s++;
  }
  return digit;
}

static bool repl_parse_val(repl_p *p, je_val *out);

static bool repl_parse_form(repl_p *p, je_val *out) {
  p->pos++;                                   /* opening ( */
  char op[32];
  repl_read_atom(p, op, sizeof op);
  if (!op[0]) return repl_set_err(p, "empty form");

  if (!strcmp(op, "quit")) {
    while (!repl_at_end(p) && p->s[p->pos] != ')') p->pos++;
    if (!repl_at_end(p)) p->pos++;
    repl_quit = true;
    *out = JE_NILV;
    return true;
  }

  if (!strcmp(op, "str")) {
    je_val args[16];
    int n = 0;
    for (;;) {
      repl_skip_ws(p);
      if (repl_at_end(p)) return repl_set_err(p, "unterminated form");
      if (p->s[p->pos] == ')') { p->pos++; break; }
      if (n == 16) return repl_set_err(p, "str: too many args");
      if (!repl_parse_val(p, &args[n++])) return false;
    }
    *out = je_strn(args, n);
    return true;
  }

  if (!strcmp(op, "not") || !strcmp(op, "neg")) {
    je_val v;
    bool ok = repl_parse_val(p, &v);
    repl_skip_ws(p);
    if (!repl_at_end(p) && p->s[p->pos] == ')') p->pos++;
    if (!ok) return false;
    if (!strcmp(op, "not")) { *out = je_not(v); return true; }
    if (v.kind != JE_LONG && v.kind != JE_DOUBLE)
      return repl_set_err(p, "neg: expected a number");
    *out = je_neg(v);
    return true;
  }

  if (!strcmp(op, "+") || !strcmp(op, "-") || !strcmp(op, "*") || !strcmp(op, "/")) {
    je_val acc = JE_NILV;
    bool have = false;
    int nargs = 0;
    for (;;) {
      repl_skip_ws(p);
      if (repl_at_end(p)) return repl_set_err(p, "unterminated form");
      if (p->s[p->pos] == ')') { p->pos++; break; }
      je_val v;
      if (!repl_parse_val(p, &v)) return false;
      if (v.kind != JE_LONG && v.kind != JE_DOUBLE)
        return repl_set_err(p, "arithmetic on non-number");
      if (!have) { acc = v; have = true; }
      else if (!strcmp(op, "+")) acc = je_add(acc, v);
      else if (!strcmp(op, "-")) acc = je_sub(acc, v);
      else if (!strcmp(op, "*")) acc = je_mul(acc, v);
      else acc = je_div(acc, v);              /* M1: / always yields a double */
      nargs++;
    }
    if (!have) return repl_set_err(p, "missing operand");
    if (!strcmp(op, "-") && nargs == 1) acc = je_neg(acc);
    *out = acc;
    return true;
  }

  if (!strcmp(op, "quot") || !strcmp(op, "rem")) {
    je_val a, b;
    if (!repl_parse_val(p, &a)) return false;
    repl_skip_ws(p);
    if (repl_at_end(p)) return repl_set_err(p, "unterminated form");
    if (!repl_parse_val(p, &b)) return false;
    repl_skip_ws(p);
    if (!repl_at_end(p) && p->s[p->pos] == ')') p->pos++;
    if (a.kind != JE_LONG || b.kind != JE_LONG)
      return repl_set_err(p, "quot/rem: expected longs");
    if (b.u.i == 0) return repl_set_err(p, "divide by zero");
    *out = !strcmp(op, "quot") ? je_quot(a, b) : je_rem(a, b);
    return true;
  }

  if (!strcmp(op, "<") || !strcmp(op, "<=") || !strcmp(op, ">") || !strcmp(op, ">=")) {
    je_val a, b;
    if (!repl_parse_val(p, &a)) return false;
    repl_skip_ws(p);
    if (repl_at_end(p)) return repl_set_err(p, "unterminated form");
    if (!repl_parse_val(p, &b)) return false;
    repl_skip_ws(p);
    if (!repl_at_end(p) && p->s[p->pos] == ')') p->pos++;
    if ((a.kind != JE_LONG && a.kind != JE_DOUBLE) ||
        (b.kind != JE_LONG && b.kind != JE_DOUBLE))
      return repl_set_err(p, "comparison of non-number");
    int idx = !strcmp(op, "<") ? 0 : !strcmp(op, "<=") ? 1 : !strcmp(op, ">") ? 2 : 3;
    *out = je_bool(je_num_cmp(a, b, idx));
    return true;
  }

  if (!strcmp(op, "=")) {
    je_val a, b;
    if (!repl_parse_val(p, &a)) return false;
    repl_skip_ws(p);
    if (repl_at_end(p)) return repl_set_err(p, "unterminated form");
    if (!repl_parse_val(p, &b)) return false;
    repl_skip_ws(p);
    if (!repl_at_end(p) && p->s[p->pos] == ')') p->pos++;
    *out = je_eq(a, b);
    return true;
  }

  return repl_set_err(p, repl_errf2("unknown op: ", op));
}

static bool repl_parse_val(repl_p *p, je_val *out) {
  repl_skip_ws(p);
  if (repl_at_end(p)) return repl_set_err(p, "unexpected end of input");
  char c = p->s[p->pos];
  if (c == '(') return repl_parse_form(p, out);
  if (c == ')') return repl_set_err(p, "unexpected )");
  if (c == '"') return repl_parse_string(p, out);
  char atom[64];
  repl_read_atom(p, atom, sizeof atom);
  if (!atom[0]) return repl_set_err(p, "empty atom");
  if (!strcmp(atom, "true"))  { *out = JE_TRUEV;  return true; }
  if (!strcmp(atom, "false")) { *out = JE_FALSEV; return true; }
  if (!strcmp(atom, "nil"))   { *out = JE_NILV;   return true; }
  if (repl_number_p(atom)) {
    *out = strchr(atom, '.') ? je_double(strtod(atom, NULL))
                             : je_int(strtol(atom, NULL, 10));
    return true;
  }
  return repl_set_err(p, repl_errf2("unknown symbol: ", atom));
}

/* ---- the loop ---- */

void je_repl_main(void) {
  je_boot();
  repl_puts("jolt-emb REPL - the jolt numeric tower on bare metal\n");
  repl_puts("try: (+ 1 2)  (/ 10 4)  (str \"hi\" 1)  (quit)\n");
  for (;;) {
    repl_quit = false;
    repl_puts("> ");
    if (!repl_read_line()) break;              /* EOF (host pipe ended) */
    repl_p p = { repl_line, 0, NULL };
    repl_skip_ws(&p);
    if (repl_at_end(&p)) continue;             /* blank line: prompt again */
    je_val v;
    bool ok = repl_parse_val(&p, &v);
    if (repl_quit) { repl_puts("bye\n"); break; }   /* (quit) was the form */
    if (ok) {
      repl_skip_ws(&p);
      if (!repl_at_end(&p)) repl_puts("error: trailing input\n");
      else je_print(v, true, true);
    } else {
      repl_puts("error: ");
      repl_puts(p.err ? p.err : "parse error");
      repl_puts("\n");
    }
  }
  /* return: the host main() exits 0; the esp32 reset vector spins */
}

int main(void) { je_repl_main(); return 0; }
