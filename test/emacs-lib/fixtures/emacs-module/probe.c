/* Test input for test/emacs-module-probe.el: dynamic module functions that
   exercise the parts of emacs-module.h which GNU's mod-test.c leaves out.
   SPDX-License-Identifier: GPL-3.0-or-later  */

#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

#include "emacs-module.h"

int plugin_is_GPL_compatible;

#define FN(name) \
  emacs_value name (emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
#define INT(n) env->make_integer (env, n)
#define NIL env->intern (env, "nil")

static emacs_value
list (emacs_env *env, ptrdiff_t n, emacs_value *v)
{
  return env->funcall (env, env->intern (env, "list"), n, v);
}

FN (probe_list) { return list (env, nargs, args); }
FN (probe_less)
{
  return env->intern (env, env->extract_integer (env, args[0])
                           < env->extract_integer (env, args[1]) ? "t" : "nil");
}
FN (probe_make_function)
{
  return env->make_function (env, env->extract_integer (env, args[0]),
                             env->extract_integer (env, args[1]), probe_list,
                             NULL, NULL);
}
FN (probe_call) { return env->funcall (env, args[0], 0, NULL); }

/* Catch the exit, and do some more calls before and after clearing it.  */
FN (probe_call_check)
{
  emacs_value value = env->funcall (env, args[0], 0, NULL);
  emacs_value symbol, details;
  enum emacs_funcall_exit status = env->non_local_exit_check (env);
  if (env->non_local_exit_get (env, &symbol, &details) != status)
    abort ();
  if (status == emacs_funcall_exit_return)
    return value;
  if (env->extract_integer (env, args[0]) != 0
      || env->is_not_nil (env, args[0])
      || env->process_input (env) != emacs_process_input_quit)
    abort ();
  env->non_local_exit_signal (env, args[0], args[0]);
  env->non_local_exit_clear (env);
  if (env->non_local_exit_check (env) != emacs_funcall_exit_return)
    abort ();
  emacs_value v[] = { INT (status), symbol, details };
  return list (env, 3, v);
}

FN (probe_signal) { env->non_local_exit_signal (env, args[0], args[1]); return NULL; }
FN (probe_throw) { env->non_local_exit_throw (env, args[0], args[1]); return NULL; }
FN (probe_integer) { return INT (env->extract_integer (env, args[0])); }

FN (probe_big)
{
  int sign;
  ptrdiff_t count;
  if (!env->extract_big_integer (env, args[0], &sign, &count, NULL))
    return NULL;
  if (sign == 0)
    return env->make_big_integer (env, 0, 0, NULL);
  emacs_limb_t *limbs = malloc (count * sizeof *limbs);
  env->extract_big_integer (env, args[0], &sign, &count, limbs);
  emacs_value value = env->make_big_integer (env, sign, count, limbs);
  free (limbs);
  return value;
}
FN (probe_big_sizes)
{
  int sign = 9;
  ptrdiff_t count = 77;
  bool ok = env->extract_big_integer (env, args[0], &sign, &count, NULL);
  emacs_value v[] = { INT (ok), INT (sign), INT (count) };
  return list (env, 3, v);
}
FN (probe_big_small)
{
  int sign;
  ptrdiff_t count = 1;
  emacs_limb_t limb;
  env->extract_big_integer (env, args[0], &sign, &count, &limb);
  return NULL;
}

FN (probe_float) { return env->make_float (env, env->extract_float (env, args[0])); }

FN (probe_string)
{
  ptrdiff_t size;
  if (!env->copy_string_contents (env, args[0], NULL, &size))
    return NULL;
  char *buffer = malloc (size);
  env->copy_string_contents (env, args[0], buffer, &size);
  emacs_value value = env->make_string (env, buffer, size - 1);
  free (buffer);
  return value;
}
FN (probe_string_small)
{
  char buffer[3];
  ptrdiff_t size = sizeof buffer;
  env->copy_string_contents (env, args[0], buffer, &size);
  return NULL;
}
FN (probe_unibyte)
{
  char buffer[100];
  ptrdiff_t size = sizeof buffer;
  if (!env->copy_string_contents (env, args[0], buffer, &size))
    return NULL;
  return env->make_unibyte_string (env, buffer, size - 1);
}

FN (probe_vec_get)
{
  return env->vec_get (env, args[0], env->extract_integer (env, args[1]));
}
FN (probe_vec_set)
{
  env->vec_set (env, args[0], env->extract_integer (env, args[1]), args[2]);
  return NIL;
}
FN (probe_vec_size) { return INT (env->vec_size (env, args[0])); }

FN (probe_time)
{
  struct timespec time = env->extract_time (env, args[0]);
  if (env->non_local_exit_check (env))
    return NULL;
  emacs_value v[] = { INT (time.tv_sec), INT (time.tv_nsec),
                      env->make_time (env, time) };
  return list (env, 3, v);
}

FN (probe_type) { return env->type_of (env, args[0]); }
FN (probe_eq) { return INT (env->eq (env, args[0], args[1])); }
FN (probe_not_nil) { return INT (env->is_not_nil (env, args[0])); }
FN (probe_intern_utf8) { return env->intern (env, "caf\303\251"); }

static int finalized;
static void finalize (void *data) { finalized++; }

FN (probe_user_ptr)
{
  return env->make_user_ptr (env, finalize,
                             (void *) env->extract_integer (env, args[0]));
}
FN (probe_user_ptr_get)
{
  void *pointer = env->get_user_ptr (env, args[0]);
  if (env->non_local_exit_check (env))
    return NULL;
  if (env->get_user_finalizer (env, args[0]) != finalize)
    abort ();
  return INT ((intptr_t) pointer);
}
FN (probe_user_ptr_set)
{
  env->set_user_ptr (env, args[0], (void *) env->extract_integer (env, args[1]));
  return NIL;
}
FN (probe_finalized) { return INT (finalized); }
FN (probe_function_finalizer)
{
  env->set_function_finalizer (env, args[0], finalize);
  return NIL;
}

static emacs_value global;
FN (probe_global_set)
{
  if (global)
    env->free_global_ref (env, global);
  global = env->make_global_ref (env, args[0]);
  return NIL;
}
FN (probe_global_get) { return global; }

FN (probe_keep)
{
  emacs_value kept[3];
  for (int i = 0; i < 3; i++)
    kept[i] = env->make_float (env, i + 0.5);
  env->funcall (env, args[0], 0, NULL);
  emacs_value v[] = { kept[0], kept[1], kept[2], args[1] };
  return list (env, 4, v);
}

FN (probe_make_interactive)
{
  if (data != (void *) 7)
    abort ();
  env->make_interactive (env, args[0], args[1]);
  return NIL;
}
FN (probe_should_quit)
{
  return INT (env->should_quit (env));
}
FN (probe_channel) { return INT (env->open_channel (env, args[0])); }

static void
define (emacs_env *env, const char *name, int min, int max,
        emacs_function function, const char *doc, void *data)
{
  emacs_value v[] = { env->intern (env, name),
                      env->make_function (env, min, max, function, doc, data) };
  env->funcall (env, env->intern (env, "defalias"), 2, v);
}

int
emacs_module_init (struct emacs_runtime *runtime)
{
  if (runtime->size < sizeof *runtime)
    return 1;
  emacs_env *env = runtime->get_environment (runtime);
  if (env->size < sizeof *env)
    return 2;
  define (env, "probe-list", 0, emacs_variadic_function, probe_list,
          "Return the arguments.\n\n(fn &rest ARGUMENTS)", NULL);
  define (env, "probe-less", 2, 2, probe_less, NULL, NULL);
  define (env, "probe-make-function", 2, 2, probe_make_function, NULL, NULL);
  define (env, "probe-call", 1, 1, probe_call, NULL, NULL);
  define (env, "probe-call-check", 1, 1, probe_call_check, NULL, NULL);
  define (env, "probe-signal", 2, 2, probe_signal, NULL, NULL);
  define (env, "probe-throw", 2, 2, probe_throw, NULL, NULL);
  define (env, "probe-integer", 1, 1, probe_integer, NULL, NULL);
  define (env, "probe-big", 1, 1, probe_big, NULL, NULL);
  define (env, "probe-big-sizes", 1, 1, probe_big_sizes, NULL, NULL);
  define (env, "probe-big-small", 1, 1, probe_big_small, NULL, NULL);
  define (env, "probe-float", 1, 1, probe_float, NULL, NULL);
  define (env, "probe-string", 1, 1, probe_string, NULL, NULL);
  define (env, "probe-string-small", 1, 1, probe_string_small, NULL, NULL);
  define (env, "probe-unibyte", 1, 1, probe_unibyte, NULL, NULL);
  define (env, "probe-vec-get", 2, 2, probe_vec_get, NULL, NULL);
  define (env, "probe-vec-set", 3, 3, probe_vec_set, NULL, NULL);
  define (env, "probe-vec-size", 1, 1, probe_vec_size, NULL, NULL);
  define (env, "probe-time", 1, 1, probe_time, NULL, NULL);
  define (env, "probe-type", 1, 1, probe_type, NULL, NULL);
  define (env, "probe-eq", 2, 2, probe_eq, NULL, NULL);
  define (env, "probe-not-nil", 1, 1, probe_not_nil, NULL, NULL);
  define (env, "probe-intern-utf8", 0, 0, probe_intern_utf8, NULL, NULL);
  define (env, "probe-user-ptr", 1, 1, probe_user_ptr, NULL, NULL);
  define (env, "probe-user-ptr-get", 1, 1, probe_user_ptr_get, NULL, NULL);
  define (env, "probe-user-ptr-set", 2, 2, probe_user_ptr_set, NULL, NULL);
  define (env, "probe-finalized", 0, 0, probe_finalized, NULL, NULL);
  define (env, "probe-function-finalizer", 1, 1, probe_function_finalizer, NULL, NULL);
  define (env, "probe-global-set", 1, 1, probe_global_set, NULL, NULL);
  define (env, "probe-global-get", 0, 0, probe_global_get, NULL, NULL);
  define (env, "probe-keep", 2, 2, probe_keep, NULL, NULL);
  define (env, "probe-make-interactive", 2, 2, probe_make_interactive, NULL, (void *) 7);
  define (env, "probe-should-quit", 0, 0, probe_should_quit, NULL, NULL);
  define (env, "probe-channel", 1, 1, probe_channel, NULL, NULL);
  return 0;
}
