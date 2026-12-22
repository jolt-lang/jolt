/* startup_awsunxi.S — Allwinner (sunxi, e.g. H3) reset entry for bare-metal
   jolt-emb images, ARM mode (cortex-a7).

   The QEMU sunxi machines boot a -kernel ELF directly (no -bios none: those
   machines reject it and boot from their bootrom otherwise). The CPU enters at
   the ELF entry (je_awsunxi_reset) in SVC mode. This vector:
     1. installs the stack pointer (a1/sp) at the top of the .stack region,
        built by awsunxi.ld (je_awsunxi_stack_top);
     2. calls main (the jolt backend emits int main, which calls je_boot and
        then runs the program);
     3. spins forever when main returns.

   Unlike the Cortex-M startup (startup_cm4.c) there is no vector table here —
   the sunxi machine jumps straight to the entry point. Unlike the Xtensa
   targets there is no register-window / PS.WOE concern; ARM mode has none.
   The FPU is left at its reset state; the baseline (integer output) does not
   touch it. Enable CPACR here if a future example uses floating point. */
    .text
    .globl je_awsunxi_reset
    .align 2
je_awsunxi_reset:
    /* sp = je_awsunxi_stack_top (top of the .stack region) */
    ldr sp, =je_awsunxi_stack_top
    bl main
1:  b 1b
