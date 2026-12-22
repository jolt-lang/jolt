/* bsp_arm_qemu.c — board support for verifying jolt-emb ARM (Cortex-M) output
   under QEMU. QEMU's cortex-m machines raise SVCall on `swi` instead of trapping
   ARM semihosting, so console output can't go through semihosting here. Instead
   je_out_putc appends to a global RAM buffer (je_qemu_serial) that a harness
   reads back with gdb/QEMU after the program runs. On real hardware use
   bsp_arm.c (semihosting) or a UART driver. */
#include "jolt_emb.h"

#define JE_QEMU_SERIAL_CAP 4096

/* Read by the verification harness (gdb `x/s je_qemu_serial`). */
char je_qemu_serial[JE_QEMU_SERIAL_CAP];
int je_qemu_n = 0;

void je_boot(void) { /* nothing to init */ }

void je_out_putc(int c) {
  if (je_qemu_n < JE_QEMU_SERIAL_CAP)
    je_qemu_serial[je_qemu_n++] = (char)c;
}
