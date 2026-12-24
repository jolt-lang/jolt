/* jolt_freertos_bsp.c — the jolt-emb FreeRTOS proof.
   Runs a jolt program as a FreeRTOS task on bare-metal Cortex-M4 (QEMU),
   reusing jolt-emb's proven pieces and mapping the runtime's five hooks onto
   the RTOS:
     - console:  emb/bsp/bsp_arm_cm.c (bkpt semihosting, SYS_WRITE0) provides
                 je_boot (no-op) and je_out_putc.
     - heap:     je_alloc is backed by FreeRTOS heap_4 (pvPortMalloc).
     - halt:     je_halt suspends the calling task; the scheduler keeps idling.
     - startup:  startup_freertos.c routes SVCall/PendSV/SysTick to the port;
                 cm4.ld provides the memory map.
   The jolt program's entry (prog.c's main) is compiled as jolt_program_entry
   (-Dmain=jolt_program_entry) so this file's main owns the FreeRTOS bootstrap
   and the two never collide. */
#include "jolt_emb.h"
#include "FreeRTOS.h"
#include "task.h"

/* The jolt program's entry, compiled from prog.c with main renamed. It calls
   je_boot() (a no-op for the semihosting console) then runs the program. */
extern int jolt_program_entry(void);

/* je_alloc: back the runtime's allocation with the FreeRTOS heap, matching the
   weak default's out-of-memory behaviour. */
void *je_alloc(size_t n) {
  void *p = pvPortMalloc(n);
  if (!p) je_fail("out of memory");
  return p;
}

/* je_halt: suspend the calling task forever; the idle task keeps the scheduler
   alive. The trailing loop satisfies JE_NORETURN (unreachable once suspended). */
void je_halt(void) { vTaskSuspend(NULL); for (;;) { } }

static void je_puts(const char *s) { while (*s) je_out_putc((unsigned char)*s++); }

/* Print an unsigned decimal (hand-rolled; this target has no printf). */
static void je_putu(uint32_t v) {
  char tmp[12]; int m = 0;
  if (v == 0) { je_out_putc('0'); return; }
  while (v) { tmp[m++] = (char)('0' + (v % 10)); v /= 10; }
  while (m) je_out_putc((unsigned char)tmp[--m]);
}

/* The task that runs the jolt program. It proves the scheduler is up by
   printing a marker and the current tick before handing off to jolt. */
static void jolt_task(void *arg) {
  (void)arg;
  je_puts("jolt-on-freertos: task started, ticks=");
  je_putu((uint32_t)xTaskGetTickCount());
  je_out_putc('\n');
  jolt_program_entry();   /* runs je_boot + the jolt program; does not return */
  for (;;) { }
}

int main(void) {
  TaskHandle_t handle = NULL;
  je_puts("jolt-on-freertos: bootstrap, starting scheduler\n");
  if (xTaskCreate(jolt_task, "jolt", 4096, NULL, 1, &handle) != pdPASS) {
    je_puts("jolt-on-freertos: task creation failed (heap too small?)\n");
    for (;;) { }
  }
  vTaskStartScheduler();   /* does not return while a task runs */
  je_puts("jolt-on-freertos: scheduler returned unexpectedly\n");
  for (;;) { }
}
