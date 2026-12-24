/* rp2040.ld — minimal linker script for the RP2040 (Cortex-M0+) bare metal,
   the build-only baseline target. Code is placed for XIP from external QSPI
   flash at 0x10000000 (the boot ROM loads the vector table from flash and
   jumps there); RAM is the RP2040's SRAM. Structure mirrors cm4.ld. */
ENTRY(reset_handler)
MEMORY
{
  /* XIP window for the boot flash; typical boards carry 2-16 MB. Override
     per-board at bring-up if your image is larger. */
  FLASH (rx) : ORIGIN = 0x10000000, LENGTH = 2M
  /* 264K SRAM total; keep the top 8K clear for the boot2/scratch use so the
     usable window is a round 256K. */
  RAM  (rwx) : ORIGIN = 0x20000000, LENGTH = 256K
}
SECTIONS
{
  .text : {
    KEEP(*(.isr_vector))
    *(.text*)
    *(.rodata*)
    . = ALIGN(4);
    _etext = .;
  } >FLASH
  .data : {
    . = ALIGN(4);
    _sdata = .;
    *(.data*)
    . = ALIGN(4);
    _edata = .;
  } >RAM AT >FLASH
  .bss : {
    . = ALIGN(4);
    _sbss = .;
    *(.bss*)
    *(COMMON)
    . = ALIGN(4);
    _ebss = .;
  } >RAM
  _estack = ORIGIN(RAM) + LENGTH(RAM);
}
