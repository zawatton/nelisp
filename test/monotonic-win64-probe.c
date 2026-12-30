/* Execute the emitted Win64 clock with deterministic Win64 API stubs. */
#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/mman.h>

static uint64_t count, frequency;
static unsigned frequency_calls;

static int __attribute__((ms_abi)) query_frequency(uint64_t *out)
{
    ++frequency_calls;
    *out = frequency;
    return 1;
}

static int __attribute__((ms_abi)) query_counter(uint64_t *out)
{
    *out = count;
    return 1;
}

static void relocate(unsigned char *field, unsigned char *target)
{
    int32_t displacement = (int32_t)(target - (field + 4));
    memcpy(field, &displacement, sizeof displacement);
}

static void thunk(unsigned char *at, uintptr_t function)
{
    /* movabs rax, function; jmp rax */
    at[0] = 0x48;
    at[1] = 0xb8;
    memcpy(at + 2, &function, sizeof function);
    at[10] = 0xff;
    at[11] = 0xe0;
}

int main(int argc, char **argv)
{
    assert(argc == 2);
    FILE *input = fopen(argv[1], "rb");
    assert(input);
    unsigned char *code = mmap(NULL, 8192, PROT_READ | PROT_WRITE,
                               MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    assert(code != MAP_FAILED);
    assert(fread(code, 1, 128, input) == 76);
    fclose(input);
    uint64_t *cache = (uint64_t *)(code + 4096);
    thunk(code + 144, (uintptr_t)query_frequency);
    thunk(code + 160, (uintptr_t)query_counter);
    relocate(code + 0x0b, code + 4096);
    relocate(code + 0x19, code + 144);
    relocate(code + 0x27, code + 160);
    assert(mprotect(code, 4096, PROT_READ | PROT_EXEC) == 0);
    uint64_t (__attribute__((ms_abi)) *clock_ns)(void) = (void *)code;
    const uint64_t frequencies[] = { 10000000, 3579545, 1000000000 };
    const uint64_t counts[] = { 0, 1, 3579545, 98765432123ULL, 1234567890123456ULL };
    for (unsigned f = 0; f < sizeof frequencies / sizeof frequencies[0]; ++f) {
        *cache = 0;
        frequency = frequencies[f];
        for (unsigned i = 0; i < sizeof counts / sizeof counts[0]; ++i) {
            count = counts[i];
            uint64_t expected = (uint64_t)((__uint128_t)count * 1000000000 / frequency);
            assert(clock_ns() == expected);
            assert(frequency_calls == f + 1);
        }
    }
    munmap(code, 8192);
    return 0;
}
