/* bsp_rp2040.c — board support for the RP2040 (Cortex-M0+, e.g. the Raspberry
   Pi Pico), the build-only baseline target.

   No open-source emulator runs an RP2040 image (upstream QEMU has no rp2040
   machine), so — like nano-every — this target is verified by compile+link,
   not execution: tools/emb-verify-rp2040.sh asserts the built image's vector
   table and symbols. The register map below is the RP2040's own (UART0 @
   0x4003c000, RESETS @ 0x40008000; offsets/bits per the RP2040 datasheet and
   pico-sdk's generated regs), so this BSP is the starting point for real
   hardware bring-up. Remaining bring-up TODOs, noted inline: the clock tree
   (set clk_uart explicitly and recompute the baud divisors — the values below
   assume the reset-default 48 MHz) and the flash boot flow (the boot ROM loads
   the vector table from external QSPI flash; rp2040.ld places code at
   0x10000000 for XIP, and picotool/OpenOCD load the image). */
#include <stdint.h>

#define RP2040_UART0   0x4003c000u
#define RP2040_RESETS  0x40008000u

#define UART_DR    (*(volatile uint32_t *)(RP2040_UART0 + 0x00))
#define UART_FR    (*(volatile uint32_t *)(RP2040_UART0 + 0x18))
#define UART_IBRD  (*(volatile uint32_t *)(RP2040_UART0 + 0x24))
#define UART_FBRD  (*(volatile uint32_t *)(RP2040_UART0 + 0x28))
#define UART_LCR_H (*(volatile uint32_t *)(RP2040_UART0 + 0x2c))
#define UART_CR    (*(volatile uint32_t *)(RP2040_UART0 + 0x30))
#define RESETS_RESET (*(volatile uint32_t *)(RP2040_RESETS + 0x00))
#define RESETS_DONE  (*(volatile uint32_t *)(RP2040_RESETS + 0x08))

#define UART_FR_TXFE    (1u << 7)   /* transmit FIFO empty */
#define UART_CR_UARTEN  (1u << 0)   /* UART enable */
#define LCR_H_FEN       (1u << 4)   /* enable FIFOs */
#define LCR_H_WLEN8     (3u << 6)   /* 8-bit word (8N1 with no parity/2-stop) */
#define RESETS_UART0    (1u << 22)  /* UART0 reset/clock-enable bit */

void je_boot(void) {
  /* Release UART0 from reset (this is its clock enable) and wait for done. */
  RESETS_RESET &= ~RESETS_UART0;
  while (!(RESETS_DONE & RESETS_UART0)) { }
  /* 8N1, FIFOs on. Baud divisors for 115200 assume the reset-default 48 MHz
     clock tree (BRD = 48e6/(16*115200) = 26.04 -> IBRD 26, FBRD 3).
     TODO(bring-up): select clk_uart explicitly (pico-sdk clocks_init does) and
     recompute the divisors for the chosen clock. */
  UART_IBRD = 26;
  UART_FBRD = 3;
  UART_LCR_H = LCR_H_FEN | LCR_H_WLEN8;
  UART_CR = UART_CR_UARTEN;
}

void je_out_putc(unsigned char c) {
  while (!(UART_FR & UART_FR_TXFE)) { }
  UART_DR = c;
}
