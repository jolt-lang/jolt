/* startup_esp32_call0.S — ESP32 (Xtensa LX6) reset entry, call0 ABI.

   The Espressif xtensa-esp-elf picolibc/libgcc ship windowed (entry/retw), which
   faults under QEMU's esp32 model when PS.WOE / the window state is not set up
   for them. The fix is to use the call0 ABI everywhere: build the application,
   the runtime, and picolibc with -mabi=call0, and provide call0 replacements for
   the libgcc helpers (emb/bsp/esp32_helpers.c). In call0 there is no register
   window ring, so no window-overflow/underflow handlers are needed.

   This reset vector: enable the IRAM0 cache via DPORT (QEMU gates iram0.mem
   behind DPORT_PRO_CACHE_CTRL CACHE_ENA + DPORT_PRO_CACHE_CTRL1 MASK_IRAM0=0;
   the ESP-IDF bootloader normally does this), set the stack pointer (a1) to
   __stack (top of the ram region) with a plain mov (movsp traps on this model),
   then call main.

   QEMU zeroes RAM at boot, so .bss is already zero. */
    .section .text.startup,"ax",@progbits
    .global je_esp32_reset
    /* je_reset_sp: the stack pointer this reset vector installs into a1 — the
       single source of truth for SP. emb/bsp/esp32_checks.ld ASSERTs
       je_reset_sp == __stack (top of the ram region), so a ram-layout change
       that moves __stack fails the build unless this is updated in lockstep. */
    .globl je_reset_sp
    .set je_reset_sp, 0x40000000
    .type je_esp32_reset,@function
    .align 4
je_esp32_reset:
    /* DPORT IRAM0 enable: CACHE_CTRL(0x3ff00040)=0x08 (CACHE_ENA),
       CACHE_CTRL1(0x3ff00044)=0x00 (unmask IRAM0). */
    movi.n a2, 0x40
    movi.n a3, 0xf0
    slli a3, a3, 16
    or a2, a2, a3
    movi.n a3, 0x3f
    slli a3, a3, 24
    or a2, a2, a3
    movi.n a3, 0x08
    s32i a3, a2, 0
    movi.n a2, 0x44
    movi.n a3, 0xf0
    slli a3, a3, 16
    or a2, a2, a3
    movi.n a3, 0x3f
    slli a3, a3, 24
    or a2, a2, a3
    movi.n a3, 0x00
    s32i a3, a2, 0
    /* stack pointer = __stack = top of the ram region, built from je_reset_sp
       (the single source of truth, ASSERTed == __stack in emb/bsp/esp32.ld). For
       the current layout __ram 0x3ffae000 + __ram_size 0x52000 give __stack =
       0x40000000, the end of picolibc's .stack (0x3ffff000..0x40000000, 4 KB).
       The old value 0x400b0000 sat inside the code region (.text/.rodata are
       linked at 0x40080000..), so the stack grew down into instructions.
       call0: SP is just a1; build the 32-bit value byte by byte (movi takes only
       an 8-bit immediate, and movsp traps on this QEMU model). */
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
    .size je_esp32_reset, .-je_esp32_reset
