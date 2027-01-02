/* bsp_avr.c — board support for ATmega328P (Arduino Uno / Nano) on avr-gcc.

   Direct UART0 at the Arduino default 9600 baud on a 16 MHz clock (override
   with -DF_CPU and -DJE_BAUD). je_halt uses the core's weak infinite-loop
   default. The entry point comes from the generated C: :baremetal emits
   int main (avr-libc crt0 calls it); :arduino emits setup/loop for linking
   with the Arduino core. */
#include "jolt_emb.h"

#include <avr/io.h>

#ifndef F_CPU
#define F_CPU 16000000UL
#endif

#ifndef JE_BAUD
#define JE_BAUD 9600
#endif

#define JE_UBRR_VALUE ((F_CPU) / (16UL * JE_BAUD) - 1)

void je_boot(void) {
  UBRR0H = (uint8_t)(JE_UBRR_VALUE >> 8);
  UBRR0L = (uint8_t)JE_UBRR_VALUE;
  UCSR0A = 0;                                 /* normal speed, no parity */
  UCSR0B = (1 << TXEN0);                      /* transmitter enable */
  UCSR0C = (1 << UCSZ01) | (1 << UCSZ00);     /* 8 data, 1 stop */
}

void je_out_putc(int c) {
  while (!(UCSR0A & (1 << UDRE0))) { /* wait for TX hold register empty */ }
  UDR0 = (uint8_t)c;
}
