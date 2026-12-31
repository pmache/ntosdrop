#include "xbox.h"

KERNEL_IMPORTS Imports[] = { IMPORT(8), 0 };

void start(void)
{
    ((unsigned long (__cdecl *)(const char *, ...))Imports[0])("before\n");
    __asm__ volatile ("cli");
}
