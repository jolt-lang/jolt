# jolt-emb on an RTOS: the FreeRTOS proof

This directory is the first step in running jolt programs *under* a real-time
operating system, rather than bare metal. The point of the proof is narrow and
concrete: a jolt program, compiled exactly like any other jolt-emb program, runs
as a FreeRTOS task on a bare-metal Cortex-M4 under QEMU.

## Why this is small

jolt-emb's runtime is freestanding C. It makes no operating-system calls; it
needs only five hooks, and most are weak defaults a board support package can
override:

| hook | role | how the FreeRTOS BSP answers it |
|------|------|---------------------------------|
| `je_boot` | target init | a no-op (the semihosting console needs no init) |
| `je_out_putc` | one char to the console | `emb/bsp/bsp_arm_cm.c` (bkpt semihosting) |
| `je_halt` | stop the program | `vTaskSuspend(NULL)` — the scheduler keeps idling |
| `je_alloc` | allocate | FreeRTOS `heap_4` (`pvPortMalloc`) |
| `je_in_getc` | read a char | the weak default (no input) |

So a port is a thin mapping of those hooks onto the RTOS, plus a bootstrap that
creates the task and starts the scheduler. Nothing in the jolt runtime or the
jolt language changes.

## Layout

- `freertos/FreeRTOSConfig.h` — kernel configuration (tick rate, heap size, the
  `INCLUDE_vTaskSuspend` that `je_halt` needs).
- `freertos/startup_freertos.c` — a vector table like `emb/bsp/startup_cm4.c`,
  but the SVCall, PendSV, and SysTick slots route to the FreeRTOS ARM_CM3 port's
  handlers, since the scheduler's context switch and tick depend on them.
- `freertos/jolt_freertos_bsp.c` — the RTOS BSP: it owns `main`, creates the
  jolt task, starts the scheduler, and maps `je_alloc`/`je_halt`.
- `freertos/freertos-demo.jolt` — the jolt program that runs as the task. It is
  an ordinary jolt program with no RTOS awareness, which is the point.
- `vendor/FreeRTOS-Kernel` — the kernel, fetched on demand, gitignored.

The jolt program's `main` is compiled as `jolt_program_entry` (with `-Dmain=...`)
so the FreeRTOS bootstrap in `jolt_freertos_bsp.c` owns `main` and the two never
collide.

## Run it

```
make emb-vendor-rtos                                   # fetch the kernel once
bin/jolt-emb build freertos emb/demo/rtos/freertos/freertos-demo.jolt
bin/jolt-emb run   freertos emb/demo/rtos/freertos/freertos-demo.jolt
```

Or the verify script, which asserts the full output under QEMU:

```
bash tools/emb-verify-freertos.sh
```

The firmware prints a bootstrap line, a scheduler tick marker (proving the
SysTick tick and the context switch are live), the jolt program's output, and a
completion marker. The jolt task then spins, so the run ends on a timeout; that
is the normal ending, not a failure.

## Provenance

The FreeRTOS kernel is the MIT-licensed FreeRTOS-Kernel from
github.com/FreeRTOS/FreeRTOS-Kernel, fetched shallow by `make emb-vendor-rtos`
and gitignored (`vendor/`), so a fresh clone and CI never carry it. The ARM_CM3
portable layer and heap_4 come from that kernel; the Cortex-M4 startup, linker
script, and semihosting console are jolt-emb's own (`emb/bsp`).

## Next

Zephyr and NuttX would follow the same shape: a fetched kernel, an RTOS BSP that
maps the five hooks, a bootstrap that runs the jolt program as a task, and a
verify script under QEMU. Zephyr additionally wants its own build system (west,
devicetree, Kconfig), which is the heavier lift this directory will take up
next.
