/* The few Xbox kernel imports the test programs use. The loader replaces each
   0x80000000 + ordinal with an address. */
#define IMPORT(ordinal) (0x80000000u + (ordinal))
#define KERNEL_IMPORTS __attribute__((section(".kthunk"), used)) volatile unsigned long
