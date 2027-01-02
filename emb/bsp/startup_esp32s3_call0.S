/* startup_esp32s3_call0.S — ESP32-S3 (Xtensa LX7) reset entry, call0 ABI.

   Same call0 discipline as the ESP32 (emb/bsp/startup_esp32_call0.S): the app,
   runtime, and picolibc are all built -mabi=call0, and the libgcc windowed
   helpers are replaced (emb/bsp/esp32_helpers.c), so no register-window ring
   exists and no window handlers are needed.

   Differences from the ESP32 reset vector:
   - No DPORT IRAM0 cache-enable. QEMU's esp32s3 machine maps IRAM
     (0x40370000) directly as RAM with no cache gating, so the ESP-IDF
     bootloader's DPORT cache setup is unnecessary here.
   - The stack pointer is the top of the S3 ram region. The link uses
     __ram=0x3FC80000, __ram_size=0x70000, so __stack = 0x3FCF0000.
   - Code is linked into IRAM (0x40370000), NOT 0x40080000: the esp32s3
     machine has no memory region at 0x40080000 (that was the ESP32's IRAM),
     so linking code there lands in unmapped space and the CPU faults.

   As on the ESP32, PS.WOE is cleared so any accidental windowed instruction
   traps instead of running against an unconfigured window ring; a read-back
   self-check hangs if the clear did not stick. */
    .section .text.startup,"ax",@progbits
    .global je_esp32_reset
    /* je_reset_sp: the stack pointer this reset vector installs into a1 — the
       single source of truth for SP. emb/bsp/esp32s3_checks.ld ASSERTs
       je_reset_sp == __stack (top of the ram region). */
    .globl je_reset_sp
    .set je_reset_sp, 0x3FCF0000
    .type je_esp32_reset,@function
    .align 4
je_esp32_reset:
    /* Clear PS.WOE (bit 18): this firmware is call0 everywhere, so windowed
       instructions must never execute. `rsr a2, PS` / `wsr a2, PS` are what the
       toolchain emits as rsr.ps/wsr.ps. Rebuild PS with bits 0..17 and 19..31
       kept, bit 18 dropped. */
    rsr a2, PS
    movi a3, 0xff
    slli a3, a3, 24
    movi a4, 0xfb
    slli a4, a4, 16
    or a3, a3, a4
    movi a4, 0xff
    slli a4, a4, 8
    or a3, a3, a4
    movi a4, 0xff
    or a3, a3, a4
    and a2, a2, a3
    wsr a2, PS
    /* Phase-0 gate: PS.WOE must be 0 from here on. If the write did not stick,
       hang here — the verify script fails on missing program output. */
    rsr a2, PS
    extui a3, a2, 18, 1
    bnez a3, je_woe_hang
    /* stack pointer = __stack = top of the ram region (0x3FC80000 + 0x70000 =
       0x3FCF0000), built from je_reset_sp byte by byte (movi takes only an
       8-bit immediate). */
    movi.n a2, (je_reset_sp & 0xff)
    movi.n a3, ((je_reset_sp >> 8) & 0xff)
    slli a3, a3, 8
    or a2, a2, a3
    movi.n a3, ((je_reset_sp >> 16) & 0xff)
    slli a3, a3, 16
    or a2, a2, a3
    movi.n a3, ((je_reset_sp >> 24) & 0xff)
    slli a3, a3, 24
    or a2, a2, a3
    mov a1, a2
    call0 main
1:  j 1b
je_woe_hang:            /* PS.WOE still set after the clear: hang */
    j je_woe_hang
    .size je_esp32_reset, .-je_esp32_reset
