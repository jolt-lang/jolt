/* awsunxi.ld — jolt-emb Allwinner (sunxi, H3) link script.

   The QEMU sunxi machines run a -kernel ELF out of the SoC's SDRAM window. The
   H3 maps SDRAM at 0x40000000; we place the image at 0x40008000 (verified to
   execute on -machine orangepi-pc). Everything — code, data, the static bump
   heap that bsp_syscalls.c keeps in .bss, and the stack — lives in this one RAM
   window, so no separate memory regions or init are required.

   je_awsunxi_stack_top (the top of the .stack region) is what
   startup_awsunxi.S installs into sp; the stack grows down from there. */
ENTRY(je_awsunxi_reset)

MEMORY
{
  RAM (wxr) : ORIGIN = 0x40008000, LENGTH = 0x200000
}

SECTIONS
{
  .text : {
    *(.text.startup)
    *(.text*)
    *(.rodata*)
  } >RAM

  .data : { *(.data*) } >RAM

  .bss : {
    *(.bss*)
    *(COMMON)
  } >RAM

  /* The stack: reserve a region, grow down from je_awsunxi_stack_top. */
  .stack (NOLOAD) : {
    . = ALIGN(16);
    . = . + 0x8000;
  } >RAM

  je_awsunxi_stack_top = .;
  _end = .;
}
