/* bsp_arm_cm.c — board support for ARM Cortex-M bare metal via ARM semihosting,
   using the Cortex-M trap. je_out_putc writes one char through the semihosting
   SYS_WRITE0 channel (0x04, NUL-terminated): we buffer the char + NUL and call
   it per char.

   The trap is `bkpt 0xAB`, NOT `swi 0xAB`. On Cortex-M (Thumb) `swi` raises an
   SVCall exception instead of trapping ARM semihosting, so the swi-based
   bsp_arm.c produces no console output under QEMU's cortex-m machines; `bkpt
   0xAB` is the instruction QEMU's cortex-m semihosting intercepts. This runs
   under QEMU -semihosting; on real hardware replace je_out_putc with a UART
   driver.

   Used by the cortex-m board baselines (Uno R4 / cortex-m4, Teensy 4.0 /
   cortex-m7) and the nORA W306 / cortex-m33 build baseline. */
#include "jolt_emb.h"

/* Semihosting op lives in r0, the argument pointer in r1; the result returns in
   r0. SYS_WRITE0 (0x04) writes a NUL-terminated string to the console. */
static inline int je_semihosting_call(int op, void *arg) {
  register int r0 __asm__("r0") = op;
  register void *r1 __asm__("r1") = arg;
  __asm__ volatile("bkpt 0xAB" : "+r"(r0) : "r"(r1) : "memory");
  return r0;
}

#define JE_SEMI_SYS_WRITE0 0x04

void je_boot(void) { /* semihosting needs no init */ }

void je_out_putc(int c) {
  char buf[2] = { (char)c, 0 };
  je_semihosting_call(JE_SEMI_SYS_WRITE0, buf);
}
