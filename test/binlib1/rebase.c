/* Load the DLL away from its preferred base and call through a fixed-up pointer. */
#include <windows.h>
#include <stdint.h>

void start(void) {
    void *preferred = (void *)0x180000000ULL;
    if (!VirtualAlloc(preferred, 0x10000, MEM_RESERVE, PAGE_NOACCESS))
        ExitProcess(10);
    HMODULE library = LoadLibraryA("arith.dll");
    if (!library)
        ExitProcess(11);
    if ((void *)library == preferred)
        ExitProcess(12);
    int64_t (*answer)(void) = (int64_t (*)(void))(void *)GetProcAddress(library, "answer");
    if (!answer)
        ExitProcess(13);
    if (answer() != 42)
        ExitProcess(14);
    if (GetProcAddress(library, "answer_pointer") || !FreeLibrary(library))
        ExitProcess(15);
    ExitProcess(0);
}
