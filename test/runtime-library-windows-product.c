/* Acceptance for two complete Win64 runtime products (DLLs). */
#include <windows.h>
#include <tlhelp32.h>
#include <process.h>
#include <assert.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "product_a.h"
#include "product_b.h"

#define CHECK(expr, expected) do { \
    nl_status status = (expr); \
    if (status != (expected)) { \
        fprintf(stderr, "%s:%d %s returned %d, expected %d\n", __FILE__, __LINE__, \
                #expr, status, (expected)); \
        exit(3); \
    } \
} while (0)
#define REQUIRE(c) do { if (!(c)) { fprintf(stderr, "%s:%d failed: %s\n", __FILE__, __LINE__, #c); exit(3); } } while (0)

struct log_context {
    const nl_api *api;
    nl_runtime *runtime;
    size_t bytes;
    int digest_message;
};

static int contains(const char *bytes, size_t size, const char *needle)
{
    size_t n = strlen(needle);
    for (size_t i = 0; i + n <= size; ++i)
        if (!memcmp(bytes + i, needle, n))
            return 1;
    return 0;
}

static void log_message(void *user, int level, nl_text message)
{
    struct log_context *log = user;
    (void)level;
    log->bytes += message.size;
    if (contains(message.bytes, message.size, "digest"))
        log->digest_message = 1;
    if (log->runtime)
        CHECK(log->api->destroy(log->runtime), NL_ERROR_BUSY);
}

static unsigned __stdcall wrong_thread(void *arg)
{
    struct log_context *ctx = arg;
    nl_value result;
    CHECK(ctx->api->call(ctx->runtime, "lib2-get", NULL, 0, &result), NL_ERROR_THREAD);
    CHECK(ctx->api->destroy(ctx->runtime), NL_ERROR_THREAD);
    return 0;
}

static int64_t integer_call(const nl_api *api, nl_runtime *runtime,
                            const char *name, const nl_value *args, size_t argc)
{
    nl_value value;
    int64_t result;
    CHECK(api->call(runtime, name, args, argc, &value), NL_OK);
    CHECK(api->get_integer(runtime, value, &result), NL_OK);
    CHECK(api->release(runtime, value), NL_OK);
    return result;
}

static double milliseconds(void)
{
    LARGE_INTEGER f, t;
    QueryPerformanceFrequency(&f);
    QueryPerformanceCounter(&t);
    return (double)t.QuadPart * 1000 / (double)f.QuadPart;
}

/* Wine's memory counters and its view of /proc are not usable.  Name the
   phase and wait for a line, so that the caller can read the Unix process. */
static void memory(const char *label)
{
    printf("phase %s\n", label);
    fflush(stdout);
    int c;
    while ((c = getchar()) != EOF && c != '\n') { }
}

static void stack_bounds(ULONG_PTR out[3])
{
    NT_TIB *tib = (NT_TIB *)NtCurrentTeb();
    out[0] = (ULONG_PTR)tib->StackBase;
    out[1] = (ULONG_PTR)tib->StackLimit;
    out[2] = *(ULONG_PTR *)((char *)tib + 0x1478);
}

/* Handles of this process: Wine does not implement every counter, so ask
   for each possible value. */
static int handles(void)
{
    int n = 0;
    DWORD flags;
    for (uintptr_t h = 4; h < 0x10000; h += 4)
        if (GetHandleInformation((HANDLE)h, &flags))
            ++n;
    return n;
}

static int children(void)
{
    HANDLE snapshot = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
    REQUIRE(snapshot != INVALID_HANDLE_VALUE);
    PROCESSENTRY32 entry = {.dwSize = sizeof entry};
    int n = 0;
    for (BOOL more = Process32First(snapshot, &entry); more;
         more = Process32Next(snapshot, &entry))
        if (entry.th32ParentProcessID == GetCurrentProcessId())
            ++n;
    CloseHandle(snapshot);
    return n;
}

/* Twenty create/destroy cycles with a socket and a child left open. */
static int resources(const nl_api *a, const char *program)
{
    nl_runtime *ra;
    nl_value path, value;
    HANDLE own = CreateFileA(program, GENERIC_READ, FILE_SHARE_READ, NULL,
                             OPEN_EXISTING, 0, NULL);
    REQUIRE(own != INVALID_HANDLE_VALUE);
    /* Winsock and others keep handles from their first use. */
    for (int i = -2; i < 20; ++i) {
        static int base, kids;
        if (i == 0) { base = handles(); kids = children(); }
        CHECK(a->create(NULL, &ra), NL_OK);
        nl_text text = {program, strlen(program)};
        CHECK(a->make_string(ra, text, &path), NL_OK);
        CHECK(a->call(ra, "lib3-open-windows", &path, 1, &value), NL_OK);
        CHECK(a->release(ra, value), NL_OK);
        CHECK(a->release(ra, path), NL_OK);
        int open = handles() - base, started = children() - kids;
        CHECK(a->destroy(ra), NL_OK);
        if (i >= 0) {
            if (i == 0 || i == 19)
                printf("cycle %d: opened %d handles, %d children; left %d, %d\n",
                       i, open, started, handles() - base, children() - kids);
            REQUIRE(open >= 3 && started == 1);
            /* A killed child can stay in the list for a moment. */
            for (int wait = 0; wait < 200 && children() != kids; ++wait)
                Sleep(10);
            REQUIRE(handles() == base && children() == kids);
        }
    }
    DWORD flags;
    REQUIRE(GetHandleInformation(own, &flags));
    CloseHandle(own);
    puts("RUNTIME-RESOURCES-PASS");
    return 0;
}

static int objects(const nl_api *a, const nl_api *b)
{
    nl_runtime *ra, *rb;
    nl_value list, value;
    int64_t n;
    CHECK(a->create(NULL, &ra), NL_OK);
    CHECK(b->create(NULL, &rb), NL_OK);
    CHECK(a->call(ra, "lib3-list", NULL, 0, &list), NL_OK);
    REQUIRE(integer_call(a, ra, "lib2-collect", NULL, 0) == 42);
    REQUIRE(integer_call(a, ra, "lib3-sum", &list, 1) == 6);
    CHECK(a->get_integer(ra, list, &n), NL_ERROR_ARGUMENT);
    CHECK(b->call(rb, "lib3-sum", &list, 1, &value), NL_ERROR_ARGUMENT);
    CHECK(a->destroy(ra), NL_ERROR_BUSY);
    CHECK(a->release(ra, list), NL_OK);
    CHECK(a->release(ra, list), NL_ERROR_ARGUMENT);
    CHECK(a->destroy(ra), NL_OK);
    CHECK(b->destroy(rb), NL_OK);
    puts("RUNTIME-OBJECTS-PASS");
    return 0;
}

/* The caller limits the address space of the whole process. */
static int memory_failure(const nl_api *a)
{
    nl_runtime *ra;
    nl_value value;
    CHECK(a->create(NULL, &ra), NL_OK);
    nl_status status = a->call(ra, "lib3-eat", NULL, 0, &value);
    printf("memory failure: status %d\n", status);
    REQUIRE(status == NL_ERROR_MEMORY);
    CHECK(a->destroy(ra), NL_OK);
    CHECK(a->create(NULL, &ra), NL_OK);
    REQUIRE(integer_call(a, ra, "lib2-get", NULL, 0) == 11);
    CHECK(a->destroy(ra), NL_OK);
    puts("RUNTIME-MEMORY-PASS");
    return 0;
}

int main(int argc, char **argv)
{
    const nl_api *a, *b;
    if (argc == 2 && !strcmp(argv[1], "--sleep")) { Sleep(30000); return 0; }
    CHECK(product_a_runtime(9, &a), NL_ERROR_VERSION);
    CHECK(product_a_runtime(1, &a), NL_OK);
    CHECK(product_b_runtime(1, &b), NL_OK);
    REQUIRE(a != b);

    if (argc == 2 && !strcmp(argv[1], "--resources"))
        return resources(a, argv[0]);
    if (argc == 2 && !strcmp(argv[1], "--objects"))
        return objects(a, b);
    if (argc == 2 && !strcmp(argv[1], "--memory"))
        return memory_failure(a);

    if (argc == 2 && !strcmp(argv[1], "--bad-image")) {
        nl_runtime *runtime = NULL;
        CHECK(a->create(NULL, &runtime), NL_ERROR_IMAGE);
        REQUIRE(!runtime);
        struct log_context log = {.api = a};
        nl_options options = {sizeof options, log_message, &log, 0};
        CHECK(a->create(&options, &runtime), NL_ERROR_IMAGE);
        REQUIRE(!runtime && log.digest_message);
        puts("RUNTIME-BAD-IMAGE-PASS");
        return 0;
    }

    if (argc == 2 && !strcmp(argv[1], "--measure")) {
        nl_runtime *ra, *rb;
        memory("before");
        double t = milliseconds();
        CHECK(a->create(NULL, &ra), NL_OK);
        double first = milliseconds() - t;
        memory("first");
        t = milliseconds();
        CHECK(b->create(NULL, &rb), NL_OK);
        double second = milliseconds() - t;
        memory("second");
        CHECK(b->destroy(rb), NL_OK);
        CHECK(a->destroy(ra), NL_OK);
        memory("destroyed");
        printf("first_ms=%.3f second_ms=%.3f\n", first, second);
        return 0;
    }

    char cwd[MAX_PATH], later[MAX_PATH], sentinel[32];
    REQUIRE(GetCurrentDirectoryA(sizeof cwd, cwd));
    REQUIRE(SetEnvironmentVariableA("NL_RUNTIME_HOST_SENTINEL", "untouched"));
    HANDLE out_before = GetStdHandle(STD_OUTPUT_HANDLE);
    char command[MAX_PATH * 2];
    snprintf(command, sizeof command, "\"%s\" --sleep", argv[0]);
    STARTUPINFOA si = {.cb = sizeof si};
    PROCESS_INFORMATION child;
    REQUIRE(CreateProcessA(NULL, command, NULL, NULL, FALSE, 0, NULL, NULL, &si, &child));
    ULONG_PTR bounds[3], bounds_after[3];
    stack_bounds(bounds);

    nl_runtime *ra = NULL, *rb = NULL, *duplicate = NULL;
    struct log_context log = {.api = a};
    nl_options opts = {sizeof opts, log_message, &log, NL_OPTION_VERIFY_IMAGE};
    nl_options verify = {sizeof verify, NULL, NULL, NL_OPTION_VERIFY_IMAGE};
    nl_options invalid = {0};
    duplicate = (nl_runtime *)(uintptr_t)1;
    CHECK(a->create(&invalid, &duplicate), NL_ERROR_ARGUMENT);
    REQUIRE(!duplicate);
    CHECK(a->create(&opts, &ra), NL_OK);
    puts("created a");
    log.runtime = ra;
    CHECK(a->create(NULL, &duplicate), NL_ERROR_BUSY);
    REQUIRE(!duplicate);
    CHECK(b->create(&verify, &rb), NL_OK);
    puts("created b");
    REQUIRE(ra != rb);
    REQUIRE(integer_call(a, ra, "lib2-get", NULL, 0) == 11);
    REQUIRE(integer_call(b, rb, "lib2-get", NULL, 0) == 22);
    HANDLE thread = (HANDLE)_beginthreadex(NULL, 0, wrong_thread, &log, 0, NULL);
    REQUIRE(thread && WaitForSingleObject(thread, 30000) == WAIT_OBJECT_0);
    CloseHandle(thread);

    nl_value args[2], result;
    CHECK(a->make_integer(ra, 19, &args[0]), NL_OK);
    CHECK(a->make_integer(ra, 23, &args[1]), NL_OK);
    REQUIRE(integer_call(a, ra, "lib2-add", args, 2) == 42);
    REQUIRE(integer_call(a, ra, "lib2-set", args, 1) == 19);
    REQUIRE(integer_call(b, rb, "lib2-get", NULL, 0) == 22);
    CHECK(b->call(rb, "lib2-set", args, 1, &result), NL_ERROR_ARGUMENT);
    CHECK(a->release(ra, args[0]), NL_OK);
    CHECK(a->release(ra, args[1]), NL_OK);
    CHECK(a->release(ra, args[1]), NL_ERROR_ARGUMENT);

    CHECK(a->make_integer(ra, INT64_MAX, &args[0]), NL_OK);
    REQUIRE(integer_call(a, ra, "lib2-echo", args, 1) == INT64_MAX);
    CHECK(a->release(ra, args[0]), NL_OK);
    CHECK(a->make_float(ra, 1.25, &args[0]), NL_OK);
    CHECK(a->call(ra, "lib2-echo", args, 1, &result), NL_OK);
    double real;
    CHECK(a->get_float(ra, result, &real), NL_OK);
    REQUIRE(real == 1.25);
    CHECK(a->release(ra, result), NL_OK);
    CHECK(a->release(ra, args[0]), NL_OK);

    CHECK(a->call(ra, "lib2-fault", NULL, 0, &result), NL_ERROR_SIGNAL);
    char error[128]; size_t size = sizeof error;
    CHECK(a->last_error(ra, error, &size, NULL), NL_OK);
    REQUIRE(size && contains(error, size, "expected"));
    CHECK(a->call(ra, "lib2-throw", NULL, 0, &result), NL_ERROR_THROW);
    REQUIRE(integer_call(a, ra, "lib2-collect", NULL, 0) == 42);
    REQUIRE(integer_call(b, rb, "lib2-collect", NULL, 0) == 42);
    REQUIRE(integer_call(a, ra, "lib2-get", NULL, 0) == 19);
    REQUIRE(integer_call(b, rb, "lib2-get", NULL, 0) == 22);
    REQUIRE(integer_call(a, ra, "lib2-log", NULL, 0) == 9);
    REQUIRE(log.bytes > 0);

    const char text[] = "A\0\xE6\x97\xA5";
    nl_text input = {text, sizeof text - 1};
    CHECK(a->make_string(ra, input, &args[0]), NL_OK);
    CHECK(a->call(ra, "lib2-echo", args, 1, &result), NL_OK);
    size = 0;
    CHECK(a->get_string(ra, result, NULL, &size), NL_OK);
    REQUIRE(size == input.size);
    char buffer[32]; size = sizeof buffer;
    CHECK(a->get_string(ra, result, buffer, &size), NL_OK);
    REQUIRE(size == input.size && memcmp(buffer, text, size) == 0);
    CHECK(a->destroy(ra), NL_ERROR_BUSY);
    CHECK(a->release(ra, args[0]), NL_OK);
    CHECK(a->release(ra, result), NL_OK);
    input = (nl_text){"\xC0\xAF", 2};
    CHECK(a->make_string(ra, input, &result), NL_ERROR_ARGUMENT);

    CHECK(a->call(ra, "lib2-exit", NULL, 0, &result), NL_ERROR_EXIT);
    CHECK(a->destroy(ra), NL_OK);
    log.runtime = NULL;
    REQUIRE(integer_call(b, rb, "lib2-get", NULL, 0) == 22);
    CHECK(b->destroy(rb), NL_OK);
    nl_options legacy = {offsetof(nl_options, flags), NULL, NULL, 0};
    for (int i = 0; i < 5; ++i) {
        CHECK(a->create(&legacy, &ra), NL_OK);
        REQUIRE(integer_call(a, ra, "lib2-get", NULL, 0) == 11);
        CHECK(a->destroy(ra), NL_OK);
    }

    stack_bounds(bounds_after);
    REQUIRE(bounds_after[0] == bounds[0] && bounds_after[2] == bounds[2]);
    REQUIRE(GetCurrentDirectoryA(sizeof later, later) && !strcmp(cwd, later));
    REQUIRE(GetEnvironmentVariableA("NL_RUNTIME_HOST_SENTINEL", sentinel, sizeof sentinel)
            && !strcmp(sentinel, "untouched"));
    REQUIRE(GetStdHandle(STD_OUTPUT_HANDLE) == out_before);
    REQUIRE(WaitForSingleObject(child.hProcess, 0) == WAIT_TIMEOUT);
    TerminateProcess(child.hProcess, 0);
    puts("RUNTIME-PRODUCT-PASS");
    return 0;
}
