#include "xbox.h"

KERNEL_IMPORTS Imports[] = {
    IMPORT(8), IMPORT(14), IMPORT(17), IMPORT(49), IMPORT(99),
    IMPORT(126), IMPORT(127), IMPORT(289), IMPORT(324), 0
};

#define DbgPrint            ((unsigned long (__cdecl *)(const char *, ...))Imports[0])
#define ExAllocatePool      ((void *(__stdcall *)(unsigned long))Imports[1])
#define ExFreePool          ((void (__stdcall *)(void *))Imports[2])
#define HalReturnToFirmware ((void (__stdcall *)(unsigned long))Imports[3])
#define KeDelayExecutionThread ((long (__stdcall *)(char, char, long long *))Imports[4])
#define KeQueryPerformanceCounter ((unsigned long long (__stdcall *)(void))Imports[5])
#define KeQueryPerformanceFrequency ((unsigned long long (__stdcall *)(void))Imports[6])
#define RtlInitAnsiString   ((void (__stdcall *)(void *, const char *))Imports[7])
#define XboxKrnlVersion     ((const unsigned short *)Imports[8])

static int Zeroed[4096];
static int Initialized = 1234;

void start(void)
{
    struct { unsigned short Length, MaximumLength; const char *Buffer; } string;
    long long delay = -500000;  /* 50 ms */
    unsigned long long before, ticks;
    char *block;
    int i, sum = 0;

    DbgPrint("Hello from an Xbox program at %p\n", start);
    DbgPrint("Kernel version %u.%u.%u.%u\n", XboxKrnlVersion[0], XboxKrnlVersion[1],
             XboxKrnlVersion[2], XboxKrnlVersion[3]);

    for (i = 0; i < 4096; i++)
        sum += ((volatile int *)Zeroed)[i];
    DbgPrint("Data: %d %d\n", *(volatile int *)&Initialized, sum);

    block = ExAllocatePool(16);
    block[0] = 'o'; block[1] = 'k'; block[2] = 0;
    DbgPrint("Pool: %s\n", block);
    ExFreePool(block);

    RtlInitAnsiString(&string, "Hiroshima");
    DbgPrint("String: %u %s\n", string.Length, string.Buffer);

    before = KeQueryPerformanceCounter();
    KeDelayExecutionThread(0, 0, &delay);
    ticks = KeQueryPerformanceCounter() - before;
    DbgPrint("Delay: %s\n", ticks * 25 >= KeQueryPerformanceFrequency() ? "ok" : "too short");

    HalReturnToFirmware(1);
    DbgPrint("not reached\n");
}
