/* dlopen, two libraries in one process, a library of another build,
   dlclose, and what stays mapped.  Arguments: the three library files. */
#include <dlfcn.h>
#include <sys/mman.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "emb.h"

static int failures;
#define CHECK(x) do { if (!(x)) { failures++; printf ("FAIL line %d: %s\n", __LINE__, #x); } } while (0)

struct lib
{
  void *handle;
  int (*init) (const emb_options *);
  int (*call) (const char *, const emb_value *, size_t, emb_value *);
  int (*shutdown) (void);
  const char *(*last_error) (void);
};

static struct lib load (const char *file, const char *prefix)
{
  struct lib l;
  char name[64];
  l.handle = dlopen (file, RTLD_NOW | RTLD_LOCAL);
  if (!l.handle)
    { printf ("FAIL: %s\n", dlerror ()); exit (1); }
#define SYMBOL(field) \
  snprintf (name, sizeof name, "%s_" #field, prefix); \
  l.field = (__typeof__ (l.field)) dlsym (l.handle, name); CHECK (l.field)
  SYMBOL (init); SYMBOL (call); SYMBOL (shutdown); SYMBOL (last_error);
  return l;
}

/* Mappings inside the fixed ranges of the runtime and its heap. */
static int mapped (void)
{
  char line[512];
  int n = 0;
  FILE *f = fopen ("/proc/self/maps", "r");
  while (f && fgets (line, sizeof line, f))
    {
      unsigned long long start = strtoull (line, 0, 16);
      if ((start >= 0x1e0000000000ULL && start < 0x1e0100000000ULL)
          || (start >= 0x200000000000ULL && start < 0x210000000000ULL))
        n++;
    }
  if (f)
    fclose (f);
  return n;
}

static long long add (struct lib *l, const char *name, int a, int b)
{
  emb_value args[2] = { emb_integer (a), emb_integer (b) }, r = emb_nil ();
  int status = l->call (name, args, 2, &r);
  if (status != EMB_OK)
    { printf ("call: %d %s\n", status, l->last_error ()); return -1; }
  return r.u.integer;
}

int main (int argc, char **argv)
{
  if (argc != 4)
    return 2;
  struct lib a = load (argv[1], "emb");
  struct lib b = load (argv[2], "emb2");
  struct lib other = load (argv[3], "emb");
  CHECK (mapped () == 0);
  CHECK (a.init (0) == EMB_OK);
  CHECK (mapped () > 0);
  CHECK (b.init (0) == EMB_OK);
  CHECK (add (&a, "emb-add", 1, 2) == 3);
  CHECK (add (&b, "emb2-twice-add", 1, 2) == 6);
  CHECK (other.init (0) == EMB_VERSION);
  CHECK (strstr (other.last_error (), "different version"));
  CHECK (a.shutdown () == EMB_OK);
  CHECK (add (&b, "emb2-twice-add", 2, 2) == 8);
  CHECK (b.shutdown () == EMB_OK);
  CHECK (mapped () == 0);
  /* A new runtime after the last shutdown, then dlclose and dlopen. */
  CHECK (a.init (0) == EMB_OK);
  CHECK (add (&a, "emb-next", 0, 0) == -1);
  CHECK (add (&a, "emb-add", 20, 22) == 42);
  CHECK (a.shutdown () == EMB_OK);
  dlclose (a.handle);
  dlclose (b.handle);
  dlclose (other.handle);
  for (int i = 0; i < 5; i++)
    {
      struct lib c = load (argv[1], "emb");
      CHECK (c.init (0) == EMB_OK);
      CHECK (add (&c, "emb-add", i, 1) == i + 1);
      CHECK (c.shutdown () == EMB_OK);
      CHECK (dlclose (c.handle) == 0);
      CHECK (mapped () == 0);
    }
  /* The preferred range of the heap is taken: the image is relocated. */
  /* The range of the runtime is taken: refused with a message. */
  {
    struct lib c = load (argv[1], "emb");
    void *taken = mmap ((void *) 0x1e0000400000ULL, 4096, PROT_READ,
                        MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0);
    CHECK (taken != MAP_FAILED);
    CHECK (c.init (0) == EMB_IMAGE);
    CHECK (strstr (c.last_error (), "already in use"));
    munmap (taken, 4096);
    taken = mmap ((void *) 0x200000000000ULL, 4096, PROT_READ,
                  MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0);
    CHECK (c.init (0) == EMB_OK);
    CHECK (add (&c, "emb-add", 2, 3) == 5);
    CHECK (c.shutdown () == EMB_OK);
  }
  printf ("load test: %d failures\n", failures);
  return failures != 0;
}
