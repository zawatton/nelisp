/* Test client of the library built from test/embed-lib.el.
   test/embed-lib.gnu holds what GNU Emacs prints for the same calls. */
#include <dlfcn.h>
#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "emb.h"

static int failures;
/* Properties of the C interface, which GNU Emacs has no part in. */
#define CHECK(x) do { if (!(x)) { failures++; printf ("FAIL line %d: %s: %s\n", \
          __LINE__, #x, emb_last_error ()); } } while (0)

static void show (const emb_value *v)
{
  switch (v->type)
    {
    case EMB_TYPE_NIL: printf ("nil"); break;
    case EMB_TYPE_T: printf ("t"); break;
    case EMB_TYPE_INTEGER: printf ("%lld", (long long) v->u.integer); break;
    case EMB_TYPE_FLOAT: printf ("%g", v->u.real); break;
    case EMB_TYPE_STRING: printf ("\"%.*s\"", (int) v->size, (char *) v->data); break;
    case EMB_TYPE_BYTES:
      printf ("bytes");
      for (size_t i = 0; i < v->size; i++)
        printf (" %d", ((unsigned char *) v->data)[i]);
      break;
    case EMB_TYPE_VECTOR:
      printf ("[");
      for (size_t i = 0; i < v->size; i++)
        { if (i) printf (" "); show ((emb_value *) v->data + i); }
      printf ("]");
      break;
    case EMB_TYPE_HANDLE: printf ("handle"); break;
    default: printf ("?%d", (int) v->type);
    }
}

/* Print "name => value" or "name !! status message". */
static int run (const char *label, const char *name, const emb_value *args, size_t n)
{
  emb_value r = emb_nil ();
  int status = emb_call (name, args, n, &r);
  if (status == EMB_OK)
    { printf ("%s => ", label); show (&r); printf ("\n"); emb_free (&r); }
  else
    printf ("%s !! %d %s\n", label, status, emb_last_error ());
  return status;
}

static int twice (void *user, const emb_value *a, size_t n, emb_value *result)
{
  (void) user; (void) n;
  *result = emb_integer (2 * a[0].u.integer);
  return 0;
}

/* A callback that calls back into the runtime. */
static int nested (void *user, const emb_value *a, size_t n, emb_value *result)
{
  emb_value args[2], sum = emb_nil ();
  (void) n;
  args[0] = a[0];
  args[1] = emb_integer (1000);
  CHECK (emb_shutdown () == EMB_STATE);
  if (emb_call ("emb-add", args, 2, &sum) != EMB_OK)
    return 1;
  *result = sum;
  *(int *) user += 1;
  return 0;
}

static int failing (void *user, const emb_value *a, size_t n, emb_value *result)
{
  (void) user; (void) a; (void) n; (void) result;
  return 7;
}

static void *worker (void *data)
{
  long *total = (long *) data;
  for (int i = 0; i < 200; i++)
    {
      emb_value args[2] = { emb_integer (i), emb_integer (1) }, r = emb_nil ();
      if (emb_call ("emb-add", args, 2, &r) != EMB_OK || r.u.integer != i + 1)
        return 0;
      *total += r.u.integer;
      args[0] = emb_integer (i);
      if (emb_call ("emb-churn", args, 1, &r) != EMB_OK || r.u.integer != i)
        return 0;
    }
  return data;
}

static long resident (void)
{
  long size = 0, rss = 0;
  FILE *f = fopen ("/proc/self/statm", "r");
  if (f && fscanf (f, "%ld %ld", &size, &rss) != 2)
    rss = 0;
  if (f)
    fclose (f);
  return rss * 4;
}

static volatile sig_atomic_t signalled;
static void on_signal (int n) { signalled = n; }

int main (void)
{
  emb_value args[4], r = emb_nil (), table = emb_nil ();
  signal (SIGPIPE, on_signal);
  signal (SIGINT, on_signal);
  CHECK (emb_call ("emb-next", 0, 0, &r) == EMB_STATE);
  int status = emb_init (0);
  if (status != EMB_OK)
    { printf ("init !! %d %s\n", status, emb_last_error ()); return 1; }
  CHECK (emb_init (0) == EMB_OK);

  args[0] = emb_integer (40); args[1] = emb_integer (2);
  run ("add", "emb-add", args, 2);
  args[0] = emb_float (7.0);
  run ("half", "emb-half", args, 1);
  args[0] = emb_string ("world");
  run ("greet", "emb-greet", args, 1);
  args[0] = emb_bytes ("\1\2\0\377", 4);
  run ("reverse", "emb-reverse-bytes", args, 1);
  {
    emb_value inner[2], items[3];
    inner[0] = emb_string ("ab"); inner[1] = emb_integer (-9223372036854775807LL);
    items[0] = emb_integer (9223372036854775807LL);
    items[1] = emb_string ("h\303\251"); items[2] = emb_vector (inner, 2);
    args[0] = emb_vector (items, 3);
    run ("sizes", "emb-sizes", args, 1);
  }
  args[0] = emb_nil ();
  run ("truth", "emb-truth", args, 1);
  run ("next", "emb-next", 0, 0);
  run ("next", "emb-next", 0, 0);
  if (emb_call ("emb-table", 0, 0, &table) == EMB_OK)
    {
      CHECK (table.type == EMB_TYPE_HANDLE);
      run ("bump", "emb-bump", &table, 1);
      run ("bump", "emb-bump", &table, 1);
      CHECK (emb_release (&table) == EMB_OK);
      CHECK (emb_call ("emb-bump", &table, 1, &r) != EMB_OK);
    }

  args[0] = emb_string ("here");
  run ("fail", "emb-fail", args, 1);
  run ("wrong", "emb-wrong", 0, 0);
  run ("missing", "emb-no-such-function", 0, 0);
  run ("uncaught", "emb-uncaught", 0, 0);
  run ("quit", "emb-quit", 0, 0);
  run ("after", "emb-next", 0, 0);

  int entered = 0;
  args[0] = emb_function (twice, 0); args[1] = emb_integer (20);
  run ("callback", "emb-apply", args, 2);
  args[0] = emb_function (nested, &entered);
  run ("nested", "emb-apply", args, 2);
  CHECK (entered == 1);
  args[0] = emb_function (failing, 0);
  run ("refused", "emb-guarded", args, 2);

  {
    pthread_t threads[2];
    long totals[2] = { 0, 0 };
    void *results[2];
    for (int i = 0; i < 2; i++)
      pthread_create (&threads[i], 0, worker, &totals[i]);
    for (int i = 0; i < 2; i++)
      pthread_join (threads[i], &results[i]);
    CHECK (results[0] && results[1]);
    printf ("threads => %ld %ld\n", totals[0], totals[1]);
  }

  {
    long first = 0, last = 0;
    int bad = 0;
    int calls = getenv ("EMB_CALLS") ? atoi (getenv ("EMB_CALLS")) : 100000;
    for (int i = 0; i < calls; i++)
      {
        args[0] = emb_string ("x");
        if (emb_call ("emb-greet", args, 1, &r) != EMB_OK)
          bad++;
        emb_free (&r);
        if (i == 20000) first = resident ();
      }
    last = resident ();
    printf ("calls => %d failed\n", bad);
    fprintf (stderr, "resident KB after 20000 calls %ld, at the end %ld\n", first, last);
  }

  raise (SIGPIPE);
  CHECK (signalled == SIGPIPE);
  raise (SIGINT);
  CHECK (signalled == SIGINT);
  CHECK (emb_shutdown () == EMB_OK);
  CHECK (emb_call ("emb-next", 0, 0, &r) == EMB_STATE);
  CHECK (emb_shutdown () == EMB_STATE);
  CHECK (emb_init (0) == EMB_OK);
  run ("next", "emb-next", 0, 0);
  CHECK (emb_shutdown () == EMB_OK);
  return failures != 0;
}
