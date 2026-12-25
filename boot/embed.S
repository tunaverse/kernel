#if defined(__APPLE__)
#  define SYM(name) _##name
#  define DATA .section __DATA,__const
#else
#  define SYM(name) name
#  define DATA .section .rodata
#endif

/* Three blocks written out, not one macro: a macro would join its
   statements with ;, which starts a comment in arm64 Darwin assembly, so
   only Apple silicon's link would fail. */
  DATA
  .p2align 4
  .globl SYM(_binary_petite_boot_start)
  .globl SYM(_binary_petite_boot_end)
SYM(_binary_petite_boot_start):
  .incbin "petite.boot"
SYM(_binary_petite_boot_end):

  DATA
  .p2align 4
  .globl SYM(_binary_scheme_boot_start)
  .globl SYM(_binary_scheme_boot_end)
SYM(_binary_scheme_boot_start):
  .incbin "scheme.boot"
SYM(_binary_scheme_boot_end):

  DATA
  .p2align 4
  .globl SYM(_binary_program_boot_start)
  .globl SYM(_binary_program_boot_end)
SYM(_binary_program_boot_start):
  .incbin "program.boot"
SYM(_binary_program_boot_end):

#if defined(__ELF__)
  .section .note.GNU-stack,"",@progbits
#endif
