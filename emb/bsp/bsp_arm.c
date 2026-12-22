/* bsp_arm.c — board support for generic ARM Cortex-M bare metal via ARM
   semihosting (Angel SWI). je_out_putc writes one char through the semihosting
   SysWrite console channel (0x05 is SYS_WRITE0 for NUL-terminated; we use the
   console write via SWI 0xAB). This runs under QEMU -semihosting and OpenOCD;
   on real hardware replace je_out_putc with a UART driver.

   The runtime's je_halt weak default (infinite loop) is fine here. */
#include "jolt_emb.h"

/* ARM semihosting SWI number for ADP_Stopped / ops live in r0; the console
   output op is SYS_WRITE0 (0x04) for a NUL-terminated string. We buffer a char
   + NUL and call SYS_WRITE0. */
static inline int je_semihosting_call(int op, void *arg) {
  register int r0 __asm__("r0") = op;
  register void *r1 __asm__("r1") = arg;
  __asm__ volatile("swi 0xAB" : "+r"(r0) : "r"(r1) : "memory");
  return r0;
}

#define JE_SEMI_SYS_WRITE0 0x04

void je_boot(void) { /* semihosting needs no init */ }

void je_out_putc(int c) {
  char buf[2] = { (char)c, 0 };
  je_semihosting_call(JE_SEMI_SYS_WRITE0, buf);
}
