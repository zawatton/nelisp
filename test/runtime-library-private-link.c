/* Prove that two separately linked products keep identically named data private. */
#include <assert.h>
#include <stdint.h>
#include "product_a.h"
#include "product_b.h"

_Static_assert(sizeof(nl_value) == 16, "handle ABI");
_Static_assert(NL_ABI_MAJOR == 1, "runtime ABI major");

#ifdef TEST_SHARED
#include <dlfcn.h>
typedef int64_t (*increment_fn)(void);
#else
extern int64_t product_a(void);
extern int64_t product_b(void);
#endif

int main(void)
{
#ifdef TEST_SHARED
    void *a = dlopen("./libproduct_a.so", RTLD_NOW | RTLD_LOCAL);
    void *b = dlopen("./libproduct_b.so", RTLD_NOW | RTLD_LOCAL);
    assert(a && b);
    increment_fn product_a = (increment_fn)dlsym(a, "product_a");
    increment_fn product_b = (increment_fn)dlsym(b, "product_b");
    assert(product_a && product_b);
    assert(!dlsym(a, "increment"));
    assert(!dlsym(b, "state"));
#endif
    assert(product_a() == 1);
    assert(product_b() == 1);
    assert(product_a() == 2);
    assert(product_a() == 3);
    assert(product_b() == 2);
#ifdef TEST_SHARED
    assert(dlclose(a) == 0);
    a = dlopen("./libproduct_a.so", RTLD_NOW | RTLD_LOCAL);
    assert(a);
    product_a = (increment_fn)dlsym(a, "product_a");
    assert(product_a && product_a() == 4);
    assert(product_b() == 3);
    assert(dlclose(a) == 0);
    assert(dlclose(b) == 0);
#endif
    return 0;
}
