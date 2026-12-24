/* bsp_esp32.c — board support for ESP32 (Xtensa LX6) on the Espressif
   xtensa-esp-elf toolchain, for QEMU (espressif/qemu -M esp32) and silicon.

   Console: ESP32 UART0. Register map (QEMU's hw/char/esp32_uart.c, matching
   ESP-IDF): UART_FIFO at +0x00 (write a char to transmit), UART_STATUS at +0x1C
   with TXFIFO_CNT in bits 16..23 (number of chars queued). je_out_putc waits
   until the TX FIFO has room, then writes the char to the FIFO; QEMU forwards it
   to the chardev (the -nographic console). UART0 base 0x3ff40000; override with
   -DJE_UART_BASE for ESP32-S3/C3 (0x60000000). */
#include "jolt_emb.h"

#include <stdint.h>

#ifndef JE_UART_BASE
#define JE_UART_BASE 0x3ff40000UL
#endif

#define JE_UART_FIFO    0x00   /* write a char to transmit; read to pop RX */
#define JE_UART_STATUS  0x1C   /* RXFIFO_CNT bits 0..7, TXFIFO_CNT bits 16..23 */
#define JE_UART_RXFIFO_CNT_SHIFT 0
#define JE_UART_TXFIFO_CNT_SHIFT 16

static inline void bsp_mmio_write(uintptr_t addr, uint32_t v) {
  *(volatile uint32_t *)addr = v;
}
static inline uint32_t bsp_mmio_read(uintptr_t addr) {
  return *(volatile uint32_t *)addr;
}

void je_boot(void) {
  /* QEMU's UART model transmits as soon as a char is written to the FIFO; no
     baud/pin configuration is required for the emulated console. On silicon you
     would configure the UART clock divisor, line control, and the IO matrix here
     (ESP-IDF's uart_param / gpio_matrix config). */
}

void je_out_putc(int c) {
  uintptr_t base = JE_UART_BASE;
  /* wait until the TX FIFO has room (TXFIFO_CNT < FIFO size, 128 bytes) */
  while (((bsp_mmio_read(base + JE_UART_STATUS) >> JE_UART_TXFIFO_CNT_SHIFT) & 0xff) >= 127) {
    /* spin */
  }
  bsp_mmio_write(base + JE_UART_FIFO, (uint32_t)c);
}

/* UART0 RX (Phase 2): read STATUS.RXFIFO_CNT (bits 0..7 in Espressif's QEMU
   model); when > 0, pop one char from the FIFO. block=true polls until a char
   arrives (never returns -1 on the esp32); block=false returns -1 when the
   FIFO is empty. Offsets per QEMU's hw/char/esp32_uart.c — re-verify against
   ESP-IDF's uart_types.h before trusting them on silicon. */
int je_in_getc(bool block) {
  uintptr_t base = JE_UART_BASE;
  for (;;) {
    uint32_t st = bsp_mmio_read(base + JE_UART_STATUS);
    if (((st >> JE_UART_RXFIFO_CNT_SHIFT) & 0xff) > 0)
      return (int)(bsp_mmio_read(base + JE_UART_FIFO) & 0xff);
    if (!block) return -1;
    /* else poll */
  }
}
