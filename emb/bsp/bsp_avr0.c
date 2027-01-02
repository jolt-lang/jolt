/* bsp_avr0.c — board support for AVR 0-series (ATmega4809, Arduino Nano Every)
   on avr-gcc.

   The megaAVR 0-series USART differs from the classic AVR USART: a 16-bit BAUD
   register, CTRLB.TXEN/RXEN to enable the transceivers, a STATUS.DRE flag (not
   UCSR0A.UDRE), and split TXDATAL/TXDATAH (we use TXDATAL for 8-bit data).

   This backs the `nano-every` BUILD-ONLY baseline: there is no open-source
   0-series simulator (simavr is classic-AVR-only, and no other open emulator
   runs the ATmega4809), so the baseline is verified by compile+link, not by
   execution. The baud formula and register setup should be confirmed against the
   ATmega4809 datasheet on real hardware (see the simavr 0-series forks tracked
   in emb/TODO.md for any future runnable option). */
#include "jolt_emb.h"

#include <avr/io.h>

#ifndef F_CPU
#define F_CPU 16000000UL /* the Nano Every runs at 16 MHz */
#endif

#ifndef JE_BAUD
#define JE_BAUD 9600
#endif

/* 0-series USART baud divider. Verify against the ATmega4809 datasheet on real
   hardware — there is no simulator here to check it. */
#define JE_BAUD_VALUE ((F_CPU) / (16UL * JE_BAUD))

void je_boot(void) {
  USART0_BAUD = (uint16_t)JE_BAUD_VALUE;     /* 16-bit baud register */
  USART0_CTRLB |= (1 << USART_TXEN_bp);      /* enable the transmitter */
  /* reset defaults give asynchronous, 8 data bits, no parity, 1 stop bit */
}

void je_out_putc(int c) {
  while (!(USART0_STATUS & (1 << USART_DREIF_bp))) { /* wait: TXDATA empty */ }
  USART0_TXDATAL = (uint8_t)c;
}
