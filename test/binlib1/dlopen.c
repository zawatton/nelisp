#define _GNU_SOURCE
#include <dlfcn.h>
#include <stdint.h>

extern unsigned fixture_events(void);
typedef int64_t (*evaluation)(int64_t);

int main(int argc, char **argv) {
    if (argc != 3 || fixture_events() != 0)
        return 1;
    void *first = dlopen(argv[1], RTLD_NOW | RTLD_LOCAL);
    void *second = dlopen(argv[2], RTLD_NOW | RTLD_LOCAL);
    if (!first || !second || fixture_events() != 11)
        return 2;
    evaluation one = (evaluation)dlsym(first, "evaluate");
    evaluation two = (evaluation)dlsym(second, "evaluate");
    Dl_info a, b;
    if (!one || !two || !dladdr((void *)one, &a) || !dladdr((void *)two, &b) ||
        a.dli_fbase == b.dli_fbase || one(0) != 42 || two(0) != 43)
        return 3;
    if (dlsym(first, "private-offset") || dlsym(first, "nelisp-library-init"))
        return 4;
    if (dlclose(second) || fixture_events() != 112 ||
        dlclose(first) || fixture_events() != 1122)
        return 5;
    return 0;
}
