/* bsp_host.c — board support for the host (Linux/macOS) target. Output via
   stdio, halt via exit. Used by the jolt.backend-c smoke test and any host
   build of generated C. */
#include "jolt_emb.h"

#include <stdio.h>
#include <stdlib.h>

void je_out_putc(int c) { putchar(c); }

void je_boot(void) { /* nothing to init on the host */ }

JE_NORETURN void je_halt(void) { exit(1); }
