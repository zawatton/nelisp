#include <windows.h>
#include <excpt.h>
#include <stdint.h>

extern int64_t evaluate(int64_t);
extern uint64_t fault(void *);

static volatile LONG caught;

__attribute__((used))
static LONG filter(EXCEPTION_POINTERS *exception, void *frame) {
    (void)frame;
    if (exception->ExceptionRecord->ExceptionCode != EXCEPTION_ACCESS_VIOLATION)
        return EXCEPTION_CONTINUE_SEARCH;
    CONTEXT context = *exception->ContextRecord;
    DWORD64 image, establisher;
    PVOID handler_data;
    PRUNTIME_FUNCTION entry = RtlLookupFunctionEntry(context.Rip, &image, NULL);
    if (!entry || image == (DWORD64)(uintptr_t)GetModuleHandleA(NULL))
        ExitProcess(14);
    RtlVirtualUnwind(UNW_FLAG_NHANDLER, image, context.Rip, entry,
                     &context, &handler_data, &establisher, NULL);
    MEMORY_BASIC_INFORMATION memory;
    if (!VirtualQuery((void *)(uintptr_t)context.Rip, &memory, sizeof(memory)) ||
        memory.AllocationBase != GetModuleHandleA(NULL))
        ExitProcess(15);
    caught = 1;
    return EXCEPTION_EXECUTE_HANDLER;
}

void start(void) {
    if (evaluate(42) != 42 + (int64_t)GetCurrentProcessId())
        ExitProcess(2);
    __try1(filter)
    (void)fault(NULL);
    __except1
    ExitProcess(caught ? 0 : 1);
}
