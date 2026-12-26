/* Test input: run the Win64 code of emacs-cc-emacs-module-w32.el on
   x86-64 Linux, calling it through GCC's ms_abi.  Argument: the page.  */
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/mman.h>

#define MS __attribute__ ((ms_abi))
#define ENTRY_MARK 0x1111111111111111ull
#define CONTROL_MARK 0x2222222222220000ull

typedef struct { long long sec; long long nsec; } ts;
static uint64_t seen[8], *control;
static int failures;
#define CHECK(c) do { if (!(c)) { failures++; printf ("FAIL line %d\n", __LINE__); } } while (0)

static MS long
entry (uint64_t *frame, void *env)
{
  volatile __attribute__ ((aligned (16))) double probe[2] = { 1.5, 2.5 };
  uint32_t number = (uint32_t) frame[7];
  memcpy (seen, frame, sizeof seen);
  CHECK (env == (void *) 0x7777);
  if (number == 29)
    {
      ts *result = (ts *) frame[2];
      result->sec = 12, result->nsec = 34;
      frame[8] = frame[2];
    }
  else
    frame[8] = 0xabcdef0123ull;
  double d = probe[0] + probe[1];
  memcpy (&frame[10], &d, 8);
  return 0;
}

static MS uint64_t
callee (uint64_t a, uint64_t b, uint64_t c, uint64_t d)
{
  return a + 10 * b + 100 * c + 1000 * d;
}

/* Call STUB with canaries in rsi and rdi, which Win64 preserves.  */
uint64_t canary (void *stub, void *env);
__asm__ (".globl canary\n"
         "canary: push %rbx\n push %r12\n push %r13\n"
         " mov %rdi,%rbx\n mov %rsi,%rcx\n"
         " movabs $0x1234,%rsi\n movabs $0x5678,%rdi\n"
         " sub $32,%rsp\n call *%rbx\n add $32,%rsp\n"
         " xor %eax,%eax\n cmp $0x1234,%rsi\n jne 1f\n"
         " cmp $0x5678,%rdi\n jne 1f\n mov $1,%eax\n"
         "1: pop %r13\n pop %r12\n pop %rbx\n ret\n");

static int
patch (unsigned char *page, uint64_t mark, uint64_t value)
{
  int n = 0;
  for (int i = 0; i + 8 <= 4096; i++)
    if (memcmp (page + i, &mark, 8) == 0)
      memcpy (page + i, &value, 8), n++;
  return n;
}

int
main (int argc, char **argv)
{
  unsigned char *page = mmap (0, 4096, 7, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  control = mmap (0, 4096, 3, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  FILE *f = argc > 1 ? fopen (argv[1], "rb") : 0;
  if (!f || fread (page, 1, 4096, f) != 4096)
    return 2;
  CHECK (patch (page, ENTRY_MARK, (uint64_t) entry) == 1);
  CHECK (patch (page, CONTROL_MARK + 8, (uint64_t) (control + 1)) == 1);
  CHECK (patch (page, CONTROL_MARK, (uint64_t) control) == 1);
  CHECK (patch (page, CONTROL_MARK + 64, (uint64_t) (control + 8)) == 1);
  control[1] = 0x7777;
#define STUB(i) ((void *) (page + 512 + 16 * (i)))

  uint64_t MS (*six) (uint64_t, uint64_t, uint64_t, uint64_t, uint64_t, uint64_t) = STUB (5);
  CHECK (six (1, 2, 3, 4, 5, 6) == 0xabcdef0123ull);
  for (int i = 0; i < 6; i++)
    CHECK (seen[i] == (uint64_t) i + 1);
  CHECK ((uint32_t) seen[7] == 5);
  CHECK (control[0] == 0);

  void MS (*floating) (void *, double) = STUB (16);
  floating ((void *) 9, 6.25);
  double d;
  memcpy (&d, &seen[6], 8);
  CHECK (seen[0] == 9 && d == 6.25);

  double MS (*to_double) (void *) = STUB (15);
  CHECK (to_double ((void *) 1) == 4.0);

  ts MS (*extract) (void *, void *) = STUB (29);
  ts t = extract ((void *) 21, (void *) 22);
  CHECK (t.sec == 12 && t.nsec == 34);
  CHECK (seen[0] == 21 && seen[1] == 22 && (uint32_t) seen[7] == 29);

  void MS (*make) (void *, ts) = STUB (30);
  make ((void *) 31, (ts) { 41, 42 });
  CHECK (seen[0] == 31 && ((ts *) seen[1])->sec == 41 && ((ts *) seen[1])->nsec == 42);

  CHECK (canary (STUB (7), (void *) 1) == 1);

  uint64_t MS (*thunk) (uint64_t *) = (void *) (page + 256);
  uint64_t record[6] = { (uint64_t) callee, 1, 2, 3, 4, 0 };
  CHECK (thunk (record) == 0 && record[5] == 4321);

  uint64_t private[2] = { 0, 2 };
  uint64_t env[2] = { 320, (uint64_t) private };
  int MS (*check) (uint64_t *) = (void *) (page + 320);
  CHECK (check (env) == 2);

  double MS (*from_bits) (uint64_t *) = (void *) (page + 304);
  void MS (*to_bits) (double) = (void *) (page + 336);
  to_bits (2.75);
  CHECK (from_bits (control + 8) == 2.75);

  printf (failures ? "w32 stubs: %d failures\n" : "w32 stubs: ok\n", failures);
  return failures != 0;
}
