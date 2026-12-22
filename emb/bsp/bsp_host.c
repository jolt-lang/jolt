/* bsp_host.c — board support for the host (Linux/macOS) target. Output via
   stdio, halt via exit. Used by the jolt.backend-c smoke test and any host
   build of generated C. */
#include "jolt_emb.h"

#include <stdio.h>
#include <stdlib.h>

void je_out_putc(int c) { putchar(c); }

/* Console input: blocking read from stdin; EOF (end of a piped script) is
   reported as -1 so the REPL exits cleanly. Non-blocking peek is not
   portable, so it reports "nothing ready" — nothing uses it. */
int je_in_getc(bool block) {
  if (!block) return -1;
  int c = getchar();
  return c == EOF ? -1 : c;
}

void je_boot(void) { /* nothing to init on the host */ }

JE_NORETURN void je_halt(void) { exit(1); }
