#include "vec.h"

static int64_t twice(int64_t value) { return 2 * value; }

int main(void) {
    unsigned char bytes[300];
    if (answer() != 41 || scale(-14) != -42 || answer() != 42)
        return 1;
    if (fill_bytes(bytes, sizeof bytes, 255) != sizeof bytes ||
        sum_bytes(bytes, sizeof bytes) != 255 * sizeof bytes || sum_bytes(bytes, 0) != 0)
        return 2;
    if (root(2.25) != 1.5 || half(-5.0) != -2.5)
        return 3;
    if (via_callback((void *)twice, 21) != 42)
        return 4;
    return 0;
}
