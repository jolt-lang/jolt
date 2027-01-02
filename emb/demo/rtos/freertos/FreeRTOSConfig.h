/* FreeRTOSConfig.h — configuration for the jolt-emb FreeRTOS proof.
   Bare-metal Cortex-M4 under QEMU (netduinoplus2), using the ARM_CM3 portable
   layer (no FPU — matches jolt-emb's soft-float baremetal path) and the
   bkpt-semihosting console from emb/bsp/bsp_arm_cm.c. */
#ifndef FREERTOS_CONFIG_H
#define FREERTOS_CONFIG_H

/* 8 MHz clock, 1 ms tick. QEMU's SysTick does not care about the exact rate;
   these just give the port a sane SysTick reload (8000 counts per tick). */
#define configCPU_CLOCK_HZ                       8000000UL
#define configTICK_RATE_HZ                       1000
/* 32-bit tick count (Cortex-M is 32-bit); the kernel requires this or the
   legacy configUSE_16_BIT_TICKS. */
#define configTICK_TYPE_WIDTH_IN_BITS            TICK_TYPE_WIDTH_32_BITS

#define configMINIMAL_STACK_SIZE                 ((unsigned short)128)
#define configMAX_PRIORITIES                     5
/* heap_4's static heap: backs the jolt task's stack AND je_alloc. 48K of the
   128K RAM in cm4.ld; emb/bsp/bsp_syscalls.c adds a small bump heap (built with
   -DJE_HEAP_SIZE=8192) for any libc-internal malloc, and the rest is .data/.bss
   and the main/interrupt stack. */
#define configTOTAL_HEAP_SIZE                    ((size_t)(48 * 1024))

#define configUSE_PREEMPTION                     1
#define configUSE_TIME_SLICING                   1
#define configUSE_PORT_OPTIMISED_TASK_SELECTION  0
#define configUSE_TICKLESS_IDLE                  0
#define configUSE_IDLE_HOOK                      0
#define configUSE_TICK_HOOK                      0
#define configUSE_DAEMON_TASK_STARTUP_HOOK       0
#define configUSE_MALLOC_FAILED_HOOK             0

#define configUSE_MUTEXES                        1
#define configUSE_RECURSIVE_MUTEXES              0
#define configUSE_COUNTING_SEMAPHORES            1
#define configUSE_TIMERS                         0
#define configUSE_QUEUE_SETS                     0
#define configUSE_TASK_NOTIFICATIONS             1

/* je_halt suspends the calling task with vTaskSuspend; the kernel compiles that
   function out unless this is enabled (it defaults to 0). */
#define INCLUDE_vTaskSuspend                     1

#define configSUPPORT_STATIC_ALLOCATION          0
#define configSUPPORT_DYNAMIC_ALLOCATION         1
#define configAPPLICATION_ALLOCATED_HEAP         0
#define configQUEUE_REGISTRY_SIZE                0
#define configCHECK_FOR_STACK_OVERFLOW           0
#define configRECORD_STACK_HIGH_ADDRESS          0
#define configGENERATE_RUN_TIME_STATS            0
#define configUSE_TRACE_FACILITY                 0
#define configENABLE_BACKWARD_COMPATIBILITY      1

/* The ARM_CM3 port masks interrupts through BASEPRI with this value as a
   compile-time immediate. Bare metal has no other interrupts, so the exact
   masking is immaterial — it only has to be a constant the port can encode. */
#define configMAX_SYSCALL_INTERRUPT_PRIORITY     5
#define configKERNEL_INTERRUPT_PRIORITY          5

#endif /* FREERTOS_CONFIG_H */
