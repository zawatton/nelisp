/* Check the generated versioned ABI table using test-only entry functions. */
#include <assert.h>
#include <stdio.h>
#include "sample.h"

int main(void)
{
    const nl_api *api = (const nl_api *)1;
    assert(sample_runtime(NL_ABI_MAJOR + 1, &api) == NL_ERROR_VERSION);
    assert(api == NULL);
    assert(sample_runtime(NL_ABI_MAJOR, NULL) == NL_ERROR_ARGUMENT);
    assert(sample_runtime(NL_ABI_MAJOR, &api) == NL_OK);
    if (!api || api->size != sizeof(*api))
        fprintf(stderr, "api %p size %zu wanted %zu\n", (void *)api,
                api ? api->size : 0, sizeof(*api));
    assert(api && api->size == sizeof(*api));
    assert(api->create && api->call && api->destroy);
    assert(api->make_integer && api->make_float && api->make_string);
    assert(api->get_integer && api->get_float && api->get_string);
    assert(api->release && api->last_error);

    nl_runtime *runtime = (nl_runtime *)1;
    /* Fixture responses prove the relocated table entries reach their code. */
    assert(api->create(NULL, &runtime) == NL_ERROR_IMAGE);
    assert(runtime == NULL);
    assert(api->destroy(runtime) == NL_ERROR_ARGUMENT);
    return 0;
}
