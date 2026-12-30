/* What a runtime opens is released with it, memory failure is a status, and
   values without a C type are handles. */
#define _GNU_SOURCE
#include "product_a.h"
#include "product_b.h"

#include <dirent.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/wait.h>
#include <unistd.h>

#define CHECK(expr, expected) do { \
    nl_status status = (expr); \
    if (status != (expected)) { \
        fprintf(stderr, "line %d: %s returned %d, expected %d\n", __LINE__, #expr, status, (expected)); \
        exit(1); \
    } \
} while (0)
#define REQUIRE(c) do { if (!(c)) { fprintf(stderr, "line %d: %s\n", __LINE__, #c); exit(1); } } while (0)

static int descriptors(void)
{
    DIR *dir = opendir("/proc/self/fd");
    REQUIRE(dir);
    int n = 0;
    struct dirent *entry;
    while ((entry = readdir(dir)))
        if (entry->d_name[0] != '.' && atoi(entry->d_name) != dirfd(dir))
            ++n;
    closedir(dir);
    return n;
}

/* Children of this thread, zombies included. */
static int children(void)
{
    char path[64];
    snprintf(path, sizeof path, "/proc/self/task/%d/children", (int)getpid());
    FILE *file = fopen(path, "r");
    REQUIRE(file);
    int n = 0, pid;
    while (fscanf(file, "%d", &pid) == 1)
        ++n;
    fclose(file);
    return n;
}

static long status_kib(const char *key)
{
    FILE *file = fopen("/proc/self/status", "r");
    REQUIRE(file);
    char line[256];
    long value = 0;
    size_t length = strlen(key);
    while (fgets(line, sizeof line, file))
        if (!strncmp(line, key, length))
            value = strtol(line + length + 1, NULL, 10);
    fclose(file);
    return value;
}

static void limit_address_space(long extra_kib)
{
    struct rlimit limit;
    REQUIRE(!getrlimit(RLIMIT_AS, &limit));
    limit.rlim_cur = extra_kib < 0 ? limit.rlim_max
        : (rlim_t)(status_kib("VmSize:") + extra_kib) * 1024;
    REQUIRE(!setrlimit(RLIMIT_AS, &limit));
}

static int64_t integer_call(const nl_api *api, nl_runtime *rt, const char *name,
                            const nl_value *args, size_t count)
{
    nl_value value;
    int64_t n;
    CHECK(api->call(rt, name, args, count, &value), NL_OK);
    CHECK(api->get_integer(rt, value, &n), NL_OK);
    CHECK(api->release(rt, value), NL_OK);
    return n;
}

int main(void)
{
    const nl_api *a, *b;
    CHECK(product_a_runtime(1, &a), NL_OK);
    CHECK(product_b_runtime(1, &b), NL_OK);
    nl_runtime *ra, *rb;
    nl_value args[2], value, list;

    /* The host's own descriptor and child, made before any runtime. */
    int hostfd = open("/dev/null", O_RDONLY);
    REQUIRE(hostfd >= 0);
    int gate[2];
    REQUIRE(!pipe2(gate, O_CLOEXEC));
    pid_t child = fork();
    REQUIRE(child >= 0);
    if (!child) {
        char c;
        close(gate[1]);
        _exit(read(gate[0], &c, 1) == 0 ? 0 : 1);
    }
    close(gate[0]);
    /* The first create may leave libc state behind; count after one cycle. */
    CHECK(a->create(NULL, &ra), NL_OK);
    CHECK(a->destroy(ra), NL_OK);
    int fds = descriptors(), kids = children();

    int opened = 0, started = 0;
    for (int i = 0; i < 20; ++i) {
        CHECK(a->create(NULL, &ra), NL_OK);
        REQUIRE(integer_call(a, ra, "lib3-open", NULL, 0) == 1);
        opened = descriptors() - fds;
        started = children() - kids;
        /* A number which Lisp closed and the host took again stays open. */
        int64_t number = integer_call(a, ra, "lib3-dup", NULL, 0);
        CHECK(a->make_integer(ra, number, &args[0]), NL_OK);
        REQUIRE(integer_call(a, ra, "lib3-close", args, 1) == 0);
        CHECK(a->release(ra, args[0]), NL_OK);
        REQUIRE(dup2(hostfd, (int)number) == number);
        CHECK(a->destroy(ra), NL_OK);
        REQUIRE(fcntl((int)number, F_GETFD) >= 0);
        close((int)number);
        if (descriptors() != fds || children() != kids) {
            fprintf(stderr, "cycle %d: descriptors %d/%d children %d/%d\n",
                    i, descriptors(), fds, children(), kids);
            return 1;
        }
    }
    printf("opened per cycle: %d descriptors, %d children\n", opened, started);
    REQUIRE(opened >= 6 && started == 1);
    REQUIRE(fcntl(hostfd, F_GETFD) >= 0 && waitpid(child, NULL, WNOHANG) == 0);
    puts("RUNTIME-RESOURCES-PASS");

    /* Object handles. */
    CHECK(a->create(NULL, &ra), NL_OK);
    CHECK(b->create(NULL, &rb), NL_OK);
    CHECK(a->call(ra, "lib3-list", NULL, 0, &list), NL_OK);
    for (int i = 0; i < 3; ++i)
        REQUIRE(integer_call(a, ra, "lib2-collect", NULL, 0) == 42);
    REQUIRE(integer_call(a, ra, "lib3-sum", &list, 1) == 6);
    int64_t n;
    CHECK(a->get_integer(ra, list, &n), NL_ERROR_ARGUMENT);
    CHECK(a->call(ra, "lib2-echo", &list, 1, &value), NL_OK);
    REQUIRE(integer_call(a, ra, "lib3-sum", &value, 1) == 6);
    CHECK(a->destroy(ra), NL_ERROR_BUSY);
    CHECK(b->call(rb, "lib3-sum", &list, 1, &args[0]), NL_ERROR_ARGUMENT);
    CHECK(b->release(rb, list), NL_ERROR_ARGUMENT);
    CHECK(a->release(ra, list), NL_OK);
    CHECK(a->release(ra, list), NL_ERROR_ARGUMENT);
    CHECK(a->call(ra, "lib3-sum", &list, 1, &args[0]), NL_ERROR_ARGUMENT);
    REQUIRE(integer_call(a, ra, "lib2-collect", NULL, 0) == 42);
    REQUIRE(integer_call(a, ra, "lib3-sum", &value, 1) == 6);
    CHECK(a->release(ra, value), NL_OK);
    CHECK(a->destroy(ra), NL_OK);
    puts("RUNTIME-OBJECTS-PASS");

    /* Memory runs out inside a call; the other runtime and the host go on. */
    CHECK(a->create(NULL, &ra), NL_OK);
    CHECK(a->call(ra, "lib3-list", NULL, 0, &list), NL_OK);
    limit_address_space(256 * 1024);
    CHECK(a->call(ra, "lib3-eat", NULL, 0, &value), NL_ERROR_MEMORY);
    char message[128];
    size_t size = sizeof message;
    CHECK(a->last_error(ra, message, &size, NULL), NL_OK);
    REQUIRE(size > 0);
    /* The runtime either signalled and goes on, or it is good for destroy only. */
    nl_status after = a->call(ra, "lib2-get", NULL, 0, &value);
    printf("call after memory failure: status %d\n", after);
    REQUIRE(after == NL_OK || after == NL_ERROR_MEMORY);
    if (after == NL_OK)
        CHECK(a->release(ra, value), NL_OK);
    CHECK(a->release(ra, list), NL_OK);
    CHECK(a->destroy(ra), NL_OK);
    limit_address_space(-1);
    REQUIRE(integer_call(b, rb, "lib2-get", NULL, 0) == 22);
    CHECK(a->create(NULL, &ra), NL_OK);
    REQUIRE(integer_call(a, ra, "lib2-get", NULL, 0) == 11);
    CHECK(a->destroy(ra), NL_OK);
    CHECK(b->destroy(rb), NL_OK);
    /* Memory runs out inside create. */
    for (long extra = 64; extra <= 64 * 1024; extra *= 4) {
        limit_address_space(extra);
        nl_status status = a->create(NULL, &ra);
        limit_address_space(-1);
        printf("create with %ld KiB free: status %d\n", extra, status);
        if (status == NL_OK)
            CHECK(a->destroy(ra), NL_OK);
        else
            REQUIRE(status == NL_ERROR_MEMORY);
    }
    CHECK(a->create(NULL, &ra), NL_OK);
    REQUIRE(integer_call(a, ra, "lib2-get", NULL, 0) == 11);
    CHECK(a->destroy(ra), NL_OK);
    REQUIRE(descriptors() == fds && children() == kids);
    close(gate[1]);
    int status;
    REQUIRE(waitpid(child, &status, 0) == child && WIFEXITED(status) && !WEXITSTATUS(status));
    close(hostfd);
    puts("RUNTIME-MEMORY-PASS");
    return 0;
}
