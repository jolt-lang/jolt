/* esp32_checks.ld — jolt-emb ESP32 link-time safety checks.

   Passed as a second -T after picolibc.ld (which lays out the ram region and
   defines __stack). These ASSERTs fail the link if the firmware's assumptions
   about the ram layout are violated, so a layout change that would silently
   misplace the stack is caught at build time instead of corrupting memory at
   runtime. Contains no SECTIONS/MEMORY of its own — only assertions. */

/* The reset vector's stack pointer must equal __stack, the top of the ram
   region (= ORIGIN(ram) + LENGTH(ram)). je_reset_sp is exported by
   startup_esp32_call0.S and is the single source of truth for the SP it
   installs. The original ESP32 bug set SP = 0x400b0000, which sat inside the
   code region (.text/.rodata linked at 0x40080000..), so the stack grew down
   into instructions. If you change __ram / __ram_size (or __stack_size) in
   bin/jolt-emb, update je_reset_sp to match — this assert will tell you. */
ASSERT(je_reset_sp == __stack,
  "jolt-emb esp32: reset SP (je_reset_sp) != __stack (top of ram); update je_reset_sp in startup_esp32_call0.S")

/* The stack region must sit above the end of .data/.bss so it cannot overlap
   static data. The heap grows up from _end toward __stack_bottom; keeping the
   stack bottom above _end guarantees the two regions are disjoint at rest. */
ASSERT(__stack_bottom >= _end,
  "jolt-emb esp32: .stack (__stack_bottom) overlaps .data/.bss (_end); ram region too small")
