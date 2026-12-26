/* Differential driver for test/nelisp-arm64-kernels-test.el.
   The test appends a table of kernels and one stub for each function they
   call.  Every kernel runs on the same pseudo-random arguments and memory on
   both machines; a line holds the outcome, the result and a hash of memory and
   of the calls made.  Results that depend on the machine are marked by the
   outcome letter: F fault, B misaligned atomic, L too many calls, T too long,
   D x86 divide trap.  Addresses of the stack and of the program's own data
   differ between the machines, so all of them count as one value. */
#define _GNU_SOURCE
#include <setjmp.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/time.h>
#include <sys/wait.h>
#include <unistd.h>

#define BASE 0x200000000UL
#define SIZE 16384UL
#define WORDS (SIZE / 8)
#define MAX_CALLS 400

static uint64_t rng, log_hash;
static int calls;
static sigjmp_buf env;
static uint64_t template[WORDS];

static uint64_t next(void) {
  rng ^= rng << 13; rng ^= rng >> 7; rng ^= rng << 17;
  return rng;
}

/* The test links the program here, on both machines. */
#define IMAGE 0x40000000UL
#define IMAGE_END 0x48000000UL
static char *stack_top;

static uint64_t plain(uint64_t v) {
  if (v >= IMAGE && v < IMAGE_END) return 0xDA7A;
  if (v < (uint64_t)stack_top && v > (uint64_t)stack_top - (1UL << 23))
    return 0x57AC;
  return v;
}

static uint64_t mix(uint64_t h, uint64_t v) {
  v = plain(v);
  h ^= v; h *= 0x9E3779B97F4A7C15UL; return h ^ (h >> 29);
}

/* Integers, tagged words, characters and pointers into the region. */
static long value(void) {
  uint64_t r = next();
  switch (r % 11) {
  case 0: case 1: return (r >> 8) & 15;
  case 2: return (long)(r >> 8) % 300 - 40;
  case 3: return 3;                              /* the nil word */
  case 4: return (((r >> 8) & 255) << 2) | 2;    /* fixnum-like */
  case 5: return BASE + ((r >> 8) % (SIZE / 2) & ~7UL) + ((r >> 40) & 7);
  case 6: return (long)r;
  default: return BASE + ((r >> 8) % (SIZE / 2) & ~7UL);
  }
}

static double number(void) {
  static const double d[] = {0.0, -0.0, 1.0, -1.0, 0.5, 1e300, 1e-300, 1.0 / 3,
                             123456789.25, -2.5, 4503599627370497.0, 3.0};
  uint64_t r = next();
  if (r % 3) return d[(r >> 8) % (sizeof d / sizeof *d)];
  return (double)(int64_t)(r >> 20) / 1024.0;
}

static uint64_t bits(double d) {
  uint64_t u;
  if (d != d) return 0x7ff8000000000000UL;      /* NaN signs differ */
  memcpy(&u, &d, 8);
  return u;
}

static long stub(int id, int n, const long *a) {
  log_hash = mix(log_hash, id);
  for (int i = 0; i < n; i++) log_hash = mix(log_hash, a[i]);
  if (++calls > MAX_CALLS) siglongjmp(env, 'L');
  return value();
}

static void trap(int sig) {
  siglongjmp(env, sig == SIGFPE ? 'D' : sig == SIGALRM ? 'T'
                  : sig == SIGBUS ? 'B' : 'F');
}

/* The kernel's frame starts as zeros: some read a local before writing it. */
__attribute__((noinline)) static void clean_stack(void) {
  volatile char room[32768];
  memset((char *)room, 0, sizeof room);
  __asm__ volatile("" : : "r"(room) : "memory");
}

struct kernel { const char *name; void (*run)(uint64_t *); int stateful; };
static const struct kernel kernels[];
static const int kernel_count;

int main(int argc, char **argv) {
  int rounds = atoi(argv[1]);
  int ms = atoi(argv[2]);
  uint64_t *mem = mmap((void *)BASE, SIZE, PROT_READ | PROT_WRITE,
                       MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0);
  char here;
  stack_top = &here + 4096;
  static char alt[65536];
  stack_t ss = {.ss_sp = alt, .ss_size = sizeof alt};
  struct sigaction sa = {.sa_handler = trap, .sa_flags = SA_ONSTACK};
  if (mem != (uint64_t *)BASE) return 2;
  sigaltstack(&ss, 0);
  int sigs[] = {SIGSEGV, SIGBUS, SIGILL, SIGFPE, SIGTRAP, SIGALRM};
  for (int i = 0; i < 6; i++) sigaction(sigs[i], &sa, 0);
  for (int k = 0; k < kernel_count; k++)
    for (int round = 0; round < rounds; round++) {
      volatile uint64_t result = 0;
      /* A kernel with data of its own must not see an earlier round's. */
      if (kernels[k].stateful) {
        fflush(stdout);
        pid_t child = fork();
        if (child) { waitpid(child, 0, 0); continue; }
      }
      rng = 0x243F6A8885A308D3UL ^ ((uint64_t)(k + 1) << 32) ^ (round + 1);
      for (int i = 0; i < 8; i++) next();
      for (unsigned i = 0; i < WORDS; i++) template[i] = value();
      if (round & 1)                             /* bytes of text */
        for (unsigned i = 0; i < WORDS; i += 3)
          for (int j = 0; j < 8; j++) ((char *)&template[i])[j] = 'a' + next() % 26;
      memcpy(mem, template, SIZE);
      log_hash = 1; calls = 0;
      struct itimerval on = {.it_value = {ms / 1000, ms % 1000 * 1000}}, off = {0};
      int outcome = sigsetjmp(env, 1);
      if (!outcome) {
        uint64_t r;
        setitimer(ITIMER_REAL, &on, 0);
        clean_stack();
        kernels[k].run(&r);
        result = r; outcome = 'R';
      }
      setitimer(ITIMER_REAL, &off, 0);
      uint64_t h = log_hash;
      if (outcome == 'R')
        for (unsigned i = 0; i < WORDS; i++) h = mix(h, mem[i]);
      printf("%s %d %c %lx %lx\n", kernels[k].name, round, outcome,
             outcome == 'R' ? plain(result) : 0UL, outcome == 'R' ? h : 0UL);
      if (kernels[k].stateful) exit(0);
    }
  return 0;
}
