/* startup_cm4.c — minimal Cortex-M vector table + reset handler for bare-metal
   QEMU/OpenOCD. Full 16-entry table so every exception (incl. SVCall at index
   11) has a valid target. Reset calls main, then loops. */
#include <stdint.h>

extern int main(void);
extern uint32_t _estack;   /* provided by the linker script */

void reset_handler(void) {
  main();
  for (;;) { }
}

static void default_handler(void) { for (;;) { } }

/* Cortex-M vector table: 0 SP, 1 Reset, 2 NMI, 3 HardFault, 4 MemManage,
   5 BusFault, 6 UsageFault, 7-10 reserved, 11 SVCall, 12 DebugMon, 13 reserved,
   14 PendSV, 15 SysTick. */
__attribute__((section(".isr_vector"), used))
void (*const __vector_table[])(void) = {
  (void (*)(void))&_estack,
  reset_handler,
  default_handler, default_handler, default_handler, default_handler,
  default_handler, default_handler, default_handler, default_handler,
  default_handler, default_handler, default_handler,
  default_handler, default_handler, default_handler,
};
