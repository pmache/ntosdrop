#include "xbox.h"

KERNEL_IMPORTS Imports[] = { IMPORT(8), IMPORT(3), 0 };

void start(void)
{
    ((unsigned long (__cdecl *)(const char *, ...))Imports[0])("before\n");
    ((void (__stdcall *)(void))Imports[1])();   /* AvSetDisplayMode */
    ((unsigned long (__cdecl *)(const char *, ...))Imports[0])("not reached\n");
}
