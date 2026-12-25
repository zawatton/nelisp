#include "arith.h"

int64_t host_add(int64_t a) { return a + 2; }

static int run(void) {
    int value = 42;
    discard();
    if (binlib_sum(40, 2) != 42 || word_value() != 42 || call_host(40) != 42)
        return 1;
    if (signed8(INT8_MIN) != INT8_MIN || unsigned8(UINT8_MAX) != UINT8_MAX ||
        signed16(INT16_MIN) != INT16_MIN || unsigned16(UINT16_MAX) != UINT16_MAX ||
        signed32(INT32_MIN) != INT32_MIN || unsigned32(UINT32_MAX) != UINT32_MAX ||
        unsigned64(UINT64_MAX) != UINT64_MAX)
        return 2;
    if (identity_pointer(&value) != &value || scale(1.5, 4.0) != 6.0)
        return 3;
    return 0;
}

#ifdef _WIN32
#include <windows.h>
void start(void) { ExitProcess(run()); }
#else
int main(void) { return run(); }
#endif
