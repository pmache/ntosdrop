/*
 * xbeload.exe: placeholder process image.
 *
 * An .xbe is linked for address 0x10000, the lowest user address in NT. This
 * image is linked there too and covers all of Xbox RAM, so NT maps it before
 * the stack, heap or any DLL can take that range. hiroshima.dll then overwrites
 * it with the .xbe, so HiroshimaMain must never return here.
 */
#include "layout.h"

__attribute__((dllimport)) void __stdcall HiroshimaMain(void);

char Reserved[XBE_LIMIT - XBE_BASE];

void __stdcall Start(void)
{
    HiroshimaMain();
}
