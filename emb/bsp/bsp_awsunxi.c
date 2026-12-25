/* bsp_awsunxi.c — board support for Allwinner (sunxi) SoCs on arm-none-eabi,
   for QEMU (qemu-system-arm -machine orangepi-pc / cubieboard, Allwinner H3)
   and silicon.

   Console: the sunxi UART0 (16550-style register map, base 0x01c28000 on the
   H3). THR/RHR share +0x00 (write to transmit, read to receive); LSR at +0x14
   with THRE (TX hold register empty) in bit 6. je_out_putc waits until the TX
   hold register is empty, then writes the char. Override the base with
   -DJE_UART_BASE for other sunxi SoCs / UARTs.

   This is the Allwinner baseline: the jolt runtime (jolt_emb.c) compiled for
   cortex-a7 in ARM mode, linked into the H3's SDRAM window, printing over
   UART0. Richer examples (GPIO, I2C, the Allwinner peripherals) hang off this. */
#include "jolt_emb.h"

#include <stdint.h>

#ifndef JE_UART_BASE
#define JE_UART_BASE 0x01c28000UL
#endif

#define JE_UART_RHR_THR 0x00  /* read = receive, write = transmit */
#define JE_UART_LSR     0x14  /* bit 6 = THRE (TX hold empty), bit 0 = DR (RX ready) */
#define JE_UART_LSR_THRE_SHIFT 6
#define JE_UART_LSR_DR_SHIFT    0

static inline void bsp_mmio_write(uintptr_t addr, uint32_t v) {
  *(volatile uint32_t *)addr = v;
}
static inline uint32_t bsp_mmio_read(uintptr_t addr) {
  return *(volatile uint32_t *)addr;
}

void je_boot(void) {
  /* QEMU's sunxi UART transmits as soon as a char is written; no baud/pin
     configuration is required for the emulated console. On silicon you would
     configure the UART clock divisor, line control, and the pin mux here. */
}

void je_out_putc(int c) {
  uintptr_t base = JE_UART_BASE;
  /* wait until the TX hold register is empty (THRE) */
  while (((bsp_mmio_read(base + JE_UART_LSR) >> JE_UART_LSR_THRE_SHIFT) & 1) == 0) {
    /* spin */
  }
  bsp_mmio_write(base + JE_UART_RHR_THR, (uint32_t)c);
}
