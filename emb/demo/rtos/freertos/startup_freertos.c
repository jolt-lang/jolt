/* startup_freertos.c — vector table + reset for the jolt-emb FreeRTOS proof.
   Same shape as emb/bsp/startup_cm4.c, but the SVCall (11), PendSV (14) and
   SysTick (15) slots route to the FreeRTOS ARM_CM3 port's handlers: the
   scheduler's context switch and tick depend on them, and startup_cm4.c points
   those slots at a trap loop, which would never switch tasks. Everything else
   traps to a loop, as there. */
#include <stdint.h>

extern int main(void);
extern uint32_t _estack;   /* provided by the linker script (cm4.ld) */

/* FreeRTOS ARM_CM3 port handlers (portable/GCC/ARM_CM3/port.c). */
extern void vPortSVCHandler(void);
extern void xPortPendSVHandler(void);
extern void xPortSysTickHandler(void);

static void default_handler(void) { for (;;) { } }

/* Global (not static): cm4.ld's ENTRY(reset_handler) needs a linker-visible
   symbol, matching emb/bsp/startup_cm4.c. */
void reset_handler(void) {
  main();
  for (;;) { }
}

/* Cortex-M vector table: 0 SP, 1 Reset, 2 NMI, 3 HardFault, 4 MemManage,
   5 BusFault, 6 UsageFault, 7-10 reserved, 11 SVCall, 12 DebugMon, 13 reserved,
   14 PendSV, 15 SysTick. */
__attribute__((section(".isr_vector"), used))
void (*const __vector_table[])(void) = {
  (void (*)(void))&_estack,
  reset_handler,
  default_handler, default_handler, default_handler, default_handler, default_handler,
  default_handler, default_handler, default_handler, default_handler,
  vPortSVCHandler,
  default_handler,
  default_handler,
  xPortPendSVHandler,
  xPortSysTickHandler,
};
