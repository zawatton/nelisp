/* Measurement-only x86-64 client request payload. */
#include <valgrind/callgrind.h>

int g0_callgrind(int enable)
{
    if (enable) {
        CALLGRIND_START_INSTRUMENTATION;
    } else {
        CALLGRIND_STOP_INSTRUMENTATION;
    }
    return 0;
}
