/* Acceptance for two complete Linux runtime products (shared or archived). */
#define _GNU_SOURCE
#include "product_a.h"
#include "product_b.h"

#include <assert.h>
#include <dlfcn.h>
#include <inttypes.h>
#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

#define CHECK(expr, expected) do { \
    nl_status status = (expr); \
    if (status != (expected)) { \
        fprintf(stderr, "%s returned %d, expected %d\n", #expr, status, (expected)); \
        abort(); \
    } \
} while (0)

struct log_context {
    const nl_api *api;
    nl_runtime *runtime;
    size_t bytes;
    int digest_message;
};

static void log_message(void *user, int level, nl_text message)
{
    struct log_context *log = user;
    (void)level;
    log->bytes += message.size;
    if (memmem(message.bytes, message.size, "digest", 6))
        log->digest_message = 1;
    if (log->runtime)
        CHECK(log->api->destroy(log->runtime), NL_ERROR_BUSY);
}

static void *wrong_thread(void *arg)
{
    struct log_context *ctx = arg;
    nl_value result;
    CHECK(ctx->api->call(ctx->runtime, "lib2-get", NULL, 0, &result), NL_ERROR_THREAD);
    CHECK(ctx->api->destroy(ctx->runtime), NL_ERROR_THREAD);
    return NULL;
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

static void signal_handler(int sig) { (void)sig; }

static double milliseconds(void)
{
    struct timespec t;
    assert(clock_gettime(CLOCK_MONOTONIC, &t) == 0);
    return (double)t.tv_sec * 1000 + (double)t.tv_nsec / 1000000;
}

static int mapped_at(uint64_t address, const char *file)
{
    FILE *maps = fopen("/proc/self/maps", "r");
    assert(maps);
    char line[4096];
    int found = 0;
    while (fgets(line, sizeof line, maps)) {
        uint64_t start, end;
        int path = 0;
        if (sscanf(line, "%" SCNx64 "-%" SCNx64 " %*s %*s %*s %*s %n",
                   &start, &end, &path) != 2 || address < start || address >= end)
            continue;
        line[path + strcspn(line + path, "\n")] = '\0';
        found = file ? path > 0 && !strcmp(line + path, file) : 1;
        break;
    }
    fclose(maps);
    return found;
}

static void check_image_mapping(const nl_api *a, const nl_api *b, const char *image)
{
    FILE *input = fopen(image, "rb");
    assert(input);
    uint64_t header[16];
    assert(fread(header, sizeof header, 1, input) == 1);
    fclose(input);
    uint64_t arena = header[9], intern = header[10];
    Dl_info info;
    assert(dladdr((const void *)product_a_runtime, &info));
    char *path = realpath(info.dli_fname, NULL);
    assert(path);
    char *cwd = getcwd(NULL, 0);
    assert(cwd && chdir("/") == 0);
    nl_runtime *ra, *rb;
    assert(!mapped_at(arena + 4096, NULL) && !mapped_at(intern, NULL));
    CHECK(a->create(NULL, &ra), NL_OK);
    assert(mapped_at(arena + 4096, path) && mapped_at(intern, path));
    CHECK(b->create(NULL, &rb), NL_OK);
    assert(mapped_at(arena + 4096, path) && mapped_at(intern, path));
    CHECK(a->destroy(ra), NL_OK);
    assert(!mapped_at(arena + 4096, NULL) && !mapped_at(intern, NULL));
    assert(integer_call(b, rb, "lib2-get", NULL, 0) == 22);
    CHECK(b->destroy(rb), NL_OK);
    char *later = getcwd(NULL, 0);
    assert(later && !strcmp(later, "/") && chdir(cwd) == 0);
    free(later);
    free(cwd);
    free(path);
    puts("RUNTIME-IMAGE-MAPPING-PASS");
}

static long private_kib(void)
{
    FILE *file = fopen("/proc/self/smaps_rollup", "r");
    assert(file);
    char line[256];
    long value, total = 0;
    while (fgets(line, sizeof line, file))
        if (sscanf(line, "Private_Clean: %ld kB", &value) == 1 ||
            sscanf(line, "Private_Dirty: %ld kB", &value) == 1)
            total += value;
    fclose(file);
    return total;
}

int main(int argc, char **argv)
{
    const nl_api *a, *b;
    CHECK(product_a_runtime(9, &a), NL_ERROR_VERSION);
    CHECK(product_a_runtime(1, &a), NL_OK);
    CHECK(product_b_runtime(1, &b), NL_OK);
    assert(a != b);

    if (argc == 3 && !strcmp(argv[1], "--mapping")) {
        check_image_mapping(a, b, argv[2]);
        return 0;
    }

    if (argc == 2 && !strcmp(argv[1], "--bad-image")) {
        nl_runtime *runtime = NULL;
        CHECK(a->create(NULL, &runtime), NL_ERROR_IMAGE);
        assert(!runtime);
        struct log_context log = {.api = a};
        nl_options options = {sizeof options, log_message, &log, 0};
        CHECK(a->create(&options, &runtime), NL_ERROR_IMAGE);
        assert(!runtime && log.digest_message);
        puts("RUNTIME-BAD-IMAGE-PASS");
        return 0;
    }

    if (argc == 2 && !strcmp(argv[1], "--measure")) {
        nl_runtime *ra, *rb;
        long before = private_kib();
        double t = milliseconds();
        CHECK(a->create(NULL, &ra), NL_OK);
        double first = milliseconds() - t;
        long after_a = private_kib();
        t = milliseconds();
        CHECK(b->create(NULL, &rb), NL_OK);
        double second = milliseconds() - t;
        long after_b = private_kib();
        CHECK(b->destroy(rb), NL_OK);
        CHECK(a->destroy(ra), NL_OK);
        printf("first_ms=%.3f second_ms=%.3f before_kib=%ld first_private_kib=%ld second_private_kib=%ld after_destroy_kib=%ld\n",
               first, second, before, after_a, after_b, private_kib());
        return 0;
    }

    char *cwd = getcwd(NULL, 0);
    assert(cwd && setenv("NL_RUNTIME_HOST_SENTINEL", "untouched", 1) == 0);
    const int signals[] = {SIGPIPE, SIGINT, SIGUSR1};
    struct sigaction handler = {0}, before[3], after;
    handler.sa_handler = signal_handler;
    for (size_t i = 0; i < sizeof signals / sizeof signals[0]; ++i) {
        assert(sigaction(signals[i], &handler, NULL) == 0);
        assert(sigaction(signals[i], NULL, &before[i]) == 0);
    }
    int pipefd[2];
    assert(pipe(pipefd) == 0);
    pid_t child = fork();
    assert(child >= 0);
    if (!child) {
        char c;
        close(pipefd[1]);
        _exit(read(pipefd[0], &c, 1) == 0 ? 0 : 1);
    }
    close(pipefd[0]);

    nl_runtime *ra = NULL, *rb = NULL, *duplicate = NULL;
    struct log_context log = {.api = a};
    nl_options opts = {sizeof opts, log_message, &log, NL_OPTION_VERIFY_IMAGE};
    nl_options verify = {sizeof verify, NULL, NULL, NL_OPTION_VERIFY_IMAGE};
    nl_options invalid = {0};
    duplicate = (nl_runtime *)(uintptr_t)1;
    CHECK(a->create(&invalid, &duplicate), NL_ERROR_ARGUMENT);
    assert(!duplicate);
    CHECK(a->create(&opts, &ra), NL_OK);
    log.runtime = ra;
    CHECK(a->create(NULL, &duplicate), NL_ERROR_BUSY);
    assert(!duplicate);
    CHECK(b->create(&verify, &rb), NL_OK);
    assert(ra != rb);
    assert(integer_call(a, ra, "lib2-get", NULL, 0) == 11);
    assert(integer_call(b, rb, "lib2-get", NULL, 0) == 22);
    pthread_t thread;
    assert(pthread_create(&thread, NULL, wrong_thread, &log) == 0);
    assert(pthread_join(thread, NULL) == 0);

    nl_value args[2], result;
    CHECK(a->make_integer(ra, 19, &args[0]), NL_OK);
    CHECK(a->make_integer(ra, 23, &args[1]), NL_OK);
    assert(integer_call(a, ra, "lib2-add", args, 2) == 42);
    assert(integer_call(a, ra, "lib2-set", args, 1) == 19);
    assert(integer_call(b, rb, "lib2-get", NULL, 0) == 22);
    CHECK(b->call(rb, "lib2-set", args, 1, &result), NL_ERROR_ARGUMENT);
    CHECK(a->release(ra, args[0]), NL_OK);
    CHECK(a->release(ra, args[1]), NL_OK);
    CHECK(a->release(ra, args[1]), NL_ERROR_ARGUMENT);

    CHECK(a->make_integer(ra, INT64_MAX, &args[0]), NL_OK);
    assert(integer_call(a, ra, "lib2-echo", args, 1) == INT64_MAX);
    CHECK(a->release(ra, args[0]), NL_OK);
    CHECK(a->make_float(ra, 1.25, &args[0]), NL_OK);
    CHECK(a->call(ra, "lib2-echo", args, 1, &result), NL_OK);
    double real;
    CHECK(a->get_float(ra, result, &real), NL_OK);
    assert(real == 1.25);
    CHECK(a->release(ra, result), NL_OK);
    CHECK(a->release(ra, args[0]), NL_OK);

    CHECK(a->call(ra, "lib2-fault", NULL, 0, &result), NL_ERROR_SIGNAL);
    char error[128]; size_t size = sizeof error;
    CHECK(a->last_error(ra, error, &size, NULL), NL_OK);
    assert(size && memmem(error, size, "expected", 8));
    CHECK(a->call(ra, "lib2-throw", NULL, 0, &result), NL_ERROR_THROW);
    assert(integer_call(a, ra, "lib2-collect", NULL, 0) == 42);
    assert(integer_call(b, rb, "lib2-collect", NULL, 0) == 42);
    assert(integer_call(a, ra, "lib2-get", NULL, 0) == 19);
    assert(integer_call(b, rb, "lib2-get", NULL, 0) == 22);
    assert(integer_call(a, ra, "lib2-log", NULL, 0) == 9);
    assert(log.bytes > 0);

    const char text[] = "A\0\xE6\x97\xA5";
    nl_text input = {text, sizeof text - 1};
    CHECK(a->make_string(ra, input, &args[0]), NL_OK);
    CHECK(a->call(ra, "lib2-echo", args, 1, &result), NL_OK);
    size = 0;
    CHECK(a->get_string(ra, result, NULL, &size), NL_OK);
    assert(size == input.size);
    char buffer[32]; size = sizeof buffer;
    CHECK(a->get_string(ra, result, buffer, &size), NL_OK);
    assert(size == input.size && memcmp(buffer, text, size) == 0);
    CHECK(a->destroy(ra), NL_ERROR_BUSY);
    CHECK(a->release(ra, args[0]), NL_OK);
    CHECK(a->release(ra, result), NL_OK);
    input = (nl_text){"\xC0\xAF", 2};
    CHECK(a->make_string(ra, input, &result), NL_ERROR_ARGUMENT);

    CHECK(a->call(ra, "lib2-exit", NULL, 0, &result), NL_ERROR_EXIT);
    CHECK(a->destroy(ra), NL_OK);
    log.runtime = NULL;
    assert(integer_call(b, rb, "lib2-get", NULL, 0) == 22);
    CHECK(b->destroy(rb), NL_OK);
    nl_options legacy = {offsetof(nl_options, flags), NULL, NULL, 0};
    CHECK(a->create(&legacy, &ra), NL_OK);
    assert(integer_call(a, ra, "lib2-get", NULL, 0) == 11);
    CHECK(a->destroy(ra), NL_OK);

    char *later = getcwd(NULL, 0);
    assert(later && !strcmp(cwd, later));
    free(cwd); free(later);
    assert(!strcmp(getenv("NL_RUNTIME_HOST_SENTINEL"), "untouched"));
    for (size_t i = 0; i < sizeof signals / sizeof signals[0]; ++i) {
        assert(sigaction(signals[i], NULL, &after) == 0);
        assert(before[i].sa_handler == after.sa_handler);
    }
    int status;
    assert(waitpid(child, &status, WNOHANG) == 0);
    close(pipefd[1]);
    assert(waitpid(child, &status, 0) == child && WIFEXITED(status) && WEXITSTATUS(status) == 0);
    puts("RUNTIME-PRODUCT-PASS");
    return 0;
}
