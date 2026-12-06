#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>

float f0_float_return(void) { return 1.5f; }
int f0_float_arg(float x) { return x == 1.5f; }
int f0_double4(int a, int b, int c, double x) { return a + b + c + (int)x; }
int f0_double5(int a, int b, int c, int d, double x) { return a + b + c + d + (int)x; }
int f0_double6(int a, int b, int c, int d, int e, double x) { return a + b + c + d + e + (int)x; }
int f0_seven(int a, int b, int c, int d, int e, int f, int g) { return a + b + c + d + e + f + g; }

struct pair { double x; int y; };
int f0_pair(struct pair p) { return (int)p.x + p.y; }
int f0_varargs(int count, ...)
{
    va_list args;
    va_start(args, count);
    int result = count == 1 && va_arg(args, double) == 1.5;
    va_end(args);
    return result;
}

int f0_increment(int x) { return x + 1; }
int f0_callback(int (*callback)(int), int x) { return callback(x); }
intptr_t f0_raw_callback(intptr_t (*callback)(intptr_t), intptr_t x) { return callback(x); }

/* One bounded input per process. These native callbacks never enter Lisp. */
static const unsigned char *fixture_input;
static size_t fixture_remaining;

void f0_fixture_input(const unsigned char *input, size_t size)
{
    fixture_input = input;
    fixture_remaining = size;
}

void f0_png_read(void *png, unsigned char *output, size_t size)
{
    (void)png;
    if (size > fixture_remaining)
        __builtin_trap();
    for (size_t i = 0; i < size; i++)
        output[i] = fixture_input[i];
    fixture_input += size;
    fixture_remaining -= size;
}

/* The volatile pointer forces a relative relocation even at higher optimization. */
static int f0_value = 41;
static int *volatile f0_relative_pointer = &f0_value;

__attribute__((constructor))
static void f0_initialize(void)
{
    ++*f0_relative_pointer;
}

int f0_relr_value(void) { return *f0_relative_pointer; }

int f0_gif_read(void *gif, unsigned char *output, int size)
{
    (void)gif;
    if (size < 0 || (size_t)size > fixture_remaining)
        return 0;
    f0_png_read(gif, output, (size_t)size);
    return size;
}
