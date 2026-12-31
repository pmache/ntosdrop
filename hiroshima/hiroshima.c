/*
 * hiroshima.dll: loads an .xbe into the range reserved by xbeload.exe and
 * stands in for xboxkrnl.exe. Uses only kernel32 and ntdll, so it does not
 * depend on a C runtime being installed.
 *
 * .xbe format: https://xboxdevwiki.net/XBE
 */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <winternl.h>
#include <stdarg.h>
#include "layout.h"
#include "xboxkrnl_names.h"

int __cdecl _vsnprintf(char *, size_t, const char *, va_list);
NTSTATUS NTAPI NtDelayExecution(BOOLEAN, PLARGE_INTEGER);

#define KERNEL_EXPORTS (sizeof(KernelNames) / sizeof(KernelNames[0]))

enum { EXIT_BAD_FILE = 2, EXIT_UNSUPPORTED = 3, EXIT_CRASHED = 4 };

typedef struct {
    DWORD Magic;                /* 0x000 "XBEH" */
    BYTE  Signature[256];
    DWORD BaseAddress;          /* 0x104 */
    DWORD SizeOfHeaders;
    DWORD SizeOfImage;
    DWORD SizeOfImageHeader;
    DWORD TimeDate;
    DWORD CertificateAddress;
    DWORD NumberOfSections;     /* 0x11c */
    DWORD SectionHeaders;
    DWORD InitFlags;
    DWORD EntryPoint;           /* 0x128, XOR-encoded */
    DWORD TlsAddress;
    DWORD PeFields[7];
    DWORD DebugNames[3];
    DWORD KernelThunks;         /* 0x158, XOR-encoded */
} XBE_HEADER;

typedef struct {
    DWORD Flags;
    DWORD VirtualAddress;
    DWORD VirtualSize;
    DWORD RawAddress;
    DWORD RawSize;
    DWORD NameAddress;
    DWORD NameReferenceCount;
    DWORD HeadReferenceCount;
    DWORD TailReferenceCount;
    BYTE  Digest[20];
} XBE_SECTION;

C_ASSERT(FIELD_OFFSET(XBE_HEADER, KernelThunks) == 0x158);
C_ASSERT(sizeof(XBE_SECTION) == 56);

#define SECTION_PRELOAD 0x2

static const struct { const char *Name; DWORD Entry, Thunks; } Keys[] = {
    { "debug",  0x94859D4B, 0xEFB1F152 },
    { "retail", 0xA8FC57AB, 0x5B6D40B6 },
};

/* ---- Output ------------------------------------------------------------- */

static void Write(DWORD stream, const char *format, va_list args)
{
    char text[1024];
    DWORD written;
    int length = _vsnprintf(text, sizeof(text), format, args);

    if (length < 0 || length > (int)sizeof(text))
        length = sizeof(text);
    WriteFile(GetStdHandle(stream), text, length, &written, NULL);
}

static void Log(const char *format, ...)
{
    va_list args;

    va_start(args, format);
    Write(STD_ERROR_HANDLE, format, args);
    va_end(args);
}

/* The process image is gone, so skip the normal DLL teardown. */
static void DECLSPEC_NORETURN Quit(DWORD code)
{
    for (;;)
        TerminateProcess(GetCurrentProcess(), code);
}

#define Fail(code, ...) do { Log("xbeload: " __VA_ARGS__); Quit(code); } while (0)

/* ---- Xbox kernel exports ------------------------------------------------ */

static ULONG __cdecl XbDbgPrint(const char *format, ...)
{
    va_list args;

    va_start(args, format);
    Write(STD_OUTPUT_HANDLE, format, args);
    va_end(args);
    return 0;
}

static PVOID NTAPI XbExAllocatePool(SIZE_T size)
{
    return HeapAlloc(GetProcessHeap(), 0, size);
}

static VOID NTAPI XbExFreePool(PVOID block)
{
    HeapFree(GetProcessHeap(), 0, block);
}

static VOID NTAPI XbHalReturnToFirmware(ULONG routine)
{
    Log("xbeload: program returned to firmware (%lu)\n", routine);
    Quit(0);
}

static NTSTATUS NTAPI XbKeDelayExecutionThread(CHAR mode, BOOLEAN alertable,
                                               PLARGE_INTEGER interval)
{
    (void)mode;
    return NtDelayExecution(alertable, interval);
}

static ULONGLONG NTAPI XbKeQueryPerformanceCounter(void)
{
    LARGE_INTEGER value;

    QueryPerformanceCounter(&value);
    return value.QuadPart;
}

static ULONGLONG NTAPI XbKeQueryPerformanceFrequency(void)
{
    LARGE_INTEGER value;

    QueryPerformanceFrequency(&value);
    return value.QuadPart;
}

/* Only the main thread exists so far, so its end is the program's end. */
static VOID NTAPI XbPsTerminateSystemThread(NTSTATUS status)
{
    Quit(status);
}

static struct { USHORT Major, Minor, Build, Qfe; } XbXboxKrnlVersion = { 1, 0, 5838, 1 };

static const struct { ULONG Ordinal; const void *Address; } Exports[] = {
    {   8, XbDbgPrint },
    {  14, XbExAllocatePool },
    {  17, XbExFreePool },
    {  49, XbHalReturnToFirmware },
    {  99, XbKeDelayExecutionThread },
    { 126, XbKeQueryPerformanceCounter },
    { 127, XbKeQueryPerformanceFrequency },
    { 258, XbPsTerminateSystemThread },
    { 289, RtlInitAnsiString },
    { 324, &XbXboxKrnlVersion },
};

static void __cdecl MissingExport(ULONG ordinal, ULONG caller)
{
    Fail(EXIT_UNSUPPORTED, "%s (kernel export %lu) is not implemented, called from %08lx\n",
         KernelNames[ordinal], ordinal, caller);
}

/* Builds "push ordinal; call MissingExport", so a missing import only matters
   once the program calls it. */
static const void *MakeMissingStub(ULONG ordinal)
{
    static BYTE *next;
    BYTE *stub;

    if (!next)
        next = VirtualAlloc(NULL, KERNEL_EXPORTS * 10, MEM_COMMIT | MEM_RESERVE,
                            PAGE_EXECUTE_READWRITE);
    if (!next)
        Fail(EXIT_UNSUPPORTED, "out of memory\n");

    stub = next;
    next += 10;
    stub[0] = 0x68;
    *(DWORD *)(stub + 1) = ordinal;
    stub[5] = 0xE8;
    *(DWORD *)(stub + 6) = (DWORD)MissingExport - (DWORD)(stub + 10);
    return stub;
}

static const void *ResolveExport(ULONG ordinal)
{
    static const void *stubs[KERNEL_EXPORTS];
    ULONG i;

    for (i = 0; i < ARRAYSIZE(Exports); i++)
        if (Exports[i].Ordinal == ordinal)
            return Exports[i].Address;

    if (!stubs[ordinal]) {
        Log("xbeload: warning: %s (kernel export %lu) is not implemented\n",
            KernelNames[ordinal], ordinal);
        stubs[ordinal] = MakeMissingStub(ordinal);
    }
    return stubs[ordinal];
}

/* ---- Loader ------------------------------------------------------------- */

static BOOL Inside(DWORD start, DWORD size, DWORD low, DWORD high)
{
    return start >= low && start <= high && size <= high - start;
}

static const WCHAR *ProgramPath(void)
{
    WCHAR *p = GetCommandLineW();
    WCHAR *start, end;

    /* Skip our own name. */
    end = *p == '"' ? *p++ : ' ';
    while (*p && *p != end)
        p++;
    if (*p)
        p++;
    while (*p == ' ' || *p == '\t')
        p++;

    end = *p == '"' ? *p++ : ' ';
    start = p;
    while (*p && *p != end)
        p++;
    *p = 0;
    return start;
}

static BYTE *ReadProgram(const WCHAR *path, DWORD *size)
{
    HANDLE file = CreateFileW(path, GENERIC_READ, FILE_SHARE_READ, NULL,
                              OPEN_EXISTING, 0, NULL);
    LARGE_INTEGER length;
    BYTE *data;

    if (file == INVALID_HANDLE_VALUE)
        Fail(EXIT_BAD_FILE, "cannot open the file (error %lu)\n", GetLastError());
    /* Sections that are not preloaded can make a file larger than RAM. */
    if (!GetFileSizeEx(file, &length) || length.QuadPart > 0x20000000)
        Fail(EXIT_BAD_FILE, "the file is too large\n");
    if (length.QuadPart < sizeof(XBE_HEADER))
        Fail(EXIT_BAD_FILE, "the file is too short to be an .xbe\n");

    data = VirtualAlloc(NULL, length.LowPart, MEM_COMMIT | MEM_RESERVE, PAGE_READWRITE);
    if (!data)
        Fail(EXIT_BAD_FILE, "out of memory\n");
    if (!ReadFile(file, data, length.LowPart, size, NULL) || *size != length.LowPart)
        Fail(EXIT_BAD_FILE, "cannot read the file (error %lu)\n", GetLastError());
    CloseHandle(file);
    return data;
}

/* Goes region by region: ReactOS changes only the first section of an image
   when one call covers several. */
static void MakeWritable(DWORD start, DWORD end)
{
    MEMORY_BASIC_INFORMATION info;
    DWORD old, size;

    for (; start < end; start += size) {
        if (!VirtualQuery((void *)start, &info, sizeof(info)))
            Fail(EXIT_UNSUPPORTED, "cannot query memory (error %lu)\n", GetLastError());
        size = min((DWORD)info.BaseAddress + info.RegionSize, end) - start;
        if (!VirtualProtect((void *)start, size, PAGE_EXECUTE_READWRITE, &old))
            Fail(EXIT_UNSUPPORTED, "cannot prepare memory at %08lx (error %lu)\n",
                 start, GetLastError());
    }
}

static LONG WINAPI ProgramCrashed(EXCEPTION_POINTERS *info)
{
    DWORD code = info->ExceptionRecord->ExceptionCode;

    Fail(EXIT_CRASHED, "program crashed: exception %08lx%s at %p\n", code,
         code == EXCEPTION_PRIV_INSTRUCTION ? " (privileged instruction)" : "",
         info->ExceptionRecord->ExceptionAddress);
}

__declspec(dllexport) void __stdcall HiroshimaMain(void)
{
    const WCHAR *path = ProgramPath();
    const XBE_HEADER *header;
    const XBE_SECTION *sections;
    BYTE *file;
    BYTE *peb;
    DWORD size, limit, entry, thunks, i;

    if (!*path)
        Fail(EXIT_BAD_FILE, "usage: xbeload program.xbe\n");
    file = ReadProgram(path, &size);

    /* Check everything before touching the process image. */
    header = (const XBE_HEADER *)file;
    if (header->Magic != 0x48454258)
        Fail(EXIT_BAD_FILE, "not an .xbe file\n");
    if (header->BaseAddress != XBE_BASE)
        Fail(EXIT_UNSUPPORTED, "unsupported base address %08lx\n", header->BaseAddress);
    if (header->SizeOfImage > XBE_LIMIT - XBE_BASE ||
        header->SizeOfHeaders < sizeof(XBE_HEADER) ||
        header->SizeOfHeaders > header->SizeOfImage || header->SizeOfHeaders > size)
        Fail(EXIT_BAD_FILE, "damaged header: wrong image size\n");
    limit = XBE_BASE + header->SizeOfImage;

    if (header->NumberOfSections > header->SizeOfHeaders / sizeof(XBE_SECTION) ||
        !Inside(header->SectionHeaders, header->NumberOfSections * sizeof(XBE_SECTION),
                XBE_BASE, XBE_BASE + header->SizeOfHeaders))
        Fail(EXIT_BAD_FILE, "damaged header: wrong section table\n");
    sections = (const XBE_SECTION *)(file + (header->SectionHeaders - XBE_BASE));
    for (i = 0; i < header->NumberOfSections; i++)
        if (!Inside(sections[i].VirtualAddress, sections[i].VirtualSize,
                    XBE_BASE + header->SizeOfHeaders, limit) ||
            !Inside(sections[i].RawAddress, sections[i].RawSize, 0, size))
            Fail(EXIT_BAD_FILE, "damaged section %lu\n", i);

    for (i = 0; i < ARRAYSIZE(Keys); i++) {
        entry = header->EntryPoint ^ Keys[i].Entry;
        thunks = header->KernelThunks ^ Keys[i].Thunks;
        if (Inside(entry, 1, XBE_BASE, limit) && Inside(thunks, 4, XBE_BASE, limit))
            break;
    }
    if (i == ARRAYSIZE(Keys))
        Fail(EXIT_BAD_FILE, "neither the debug nor the retail key fits\n");
    if (header->TlsAddress)
        Fail(EXIT_UNSUPPORTED, "programs with thread-local storage are not supported yet\n");
    Log("xbeload: %s program, entry point %08lx, %lu sections\n",
        Keys[i].Name, entry, header->NumberOfSections);

    /* NT reads the PE header of the process image later on, for example when
       it creates a thread. Point it at this DLL, whose header stays valid. */
    peb = *(BYTE **)((BYTE *)NtCurrentTeb() + 0x30);
    if (*(DWORD *)(peb + 8) != XBE_BASE)
        Fail(EXIT_UNSUPPORTED, "hiroshima.dll must be started by xbeload.exe\n");
    if (!GetModuleHandleExA(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS |
                            GET_MODULE_HANDLE_EX_FLAG_UNCHANGED_REFCOUNT,
                            (LPCSTR)HiroshimaMain, (HMODULE *)(peb + 8)))
        Fail(EXIT_UNSUPPORTED, "cannot find hiroshima.dll (error %lu)\n", GetLastError());

    /* Xbox memory is readable, writable and executable. */
    MakeWritable(XBE_BASE, limit);
    RtlZeroMemory((void *)XBE_BASE, header->SizeOfImage);
    RtlCopyMemory((void *)XBE_BASE, file, header->SizeOfHeaders);
    for (i = 0; i < header->NumberOfSections; i++)
        if (sections[i].Flags & SECTION_PRELOAD)
            RtlCopyMemory((void *)sections[i].VirtualAddress, file + sections[i].RawAddress,
                          min(sections[i].RawSize, sections[i].VirtualSize));
        else
            Log("xbeload: warning: section %lu is not preloaded, skipped\n", i);
    VirtualFree(file, 0, MEM_RELEASE);

    for (;; thunks += 4) {
        DWORD ordinal;

        if (!Inside(thunks, 4, XBE_BASE, limit))
            Fail(EXIT_BAD_FILE, "the kernel import table has no end\n");
        ordinal = *(DWORD *)thunks;
        if (!ordinal)
            break;
        ordinal ^= 0x80000000;
        if (!ordinal || ordinal >= KERNEL_EXPORTS)
            Fail(EXIT_BAD_FILE, "wrong kernel import %08lx\n", *(DWORD *)thunks);
        *(DWORD *)thunks = (DWORD)ResolveExport(ordinal);
    }

    SetUnhandledExceptionFilter(ProgramCrashed);
    FlushInstructionCache(GetCurrentProcess(), NULL, 0);
    ((void (NTAPI *)(void))entry)();
    Quit(0);
}

BOOL WINAPI DllMain(HINSTANCE instance, DWORD reason, LPVOID reserved)
{
    (void)instance; (void)reason; (void)reserved;
    return TRUE;
}
