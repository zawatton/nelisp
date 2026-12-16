#!/usr/bin/env bash
# Black-box contract checks for the Linux self-gate counter. No runtime build.
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p .lane-tmp
work=$(mktemp -d "$PWD/.lane-tmp/pmc-test.XXXXXX")
trap 'rm -rf "$work"' EXIT
export TMPDIR=$work
ulimit -v 8388608
cpu=${SELFGATE_CPUS:-$(awk '/Cpus_allowed_list/ {split($2,a,/[-,]/);print a[1]}' /proc/self/status)}
source tools/ai/selfgate/pmc-ir.sh
selfgate_pmc_prepare
cat > "$work/child.c" <<'C'
#include <sys/wait.h>
#include <sys/ioctl.h>
#include <stdlib.h>
#include <unistd.h>
#include <signal.h>
#include <string.h>
int main(int argc, char **argv) {
  if (argc > 1 && !strcmp(argv[1], "no-fd"))
    return getenv("SELFGATE_PMC_FD") != 0;
  if (argc > 1 && !strcmp(argv[1], "signal")) { raise(SIGTERM); return 1; }
  if (argc > 1) {
    int mask = !strcmp(argv[1], "window") && getenv("SELFGATE_PMC_CONTROL") &&
      !strcmp(getenv("SELFGATE_PMC_CONTROL"), "1");
    int fd = getenv("SELFGATE_PMC_FD") ? atoi(getenv("SELFGATE_PMC_FD")) : -1;
    int interval = getenv("SELFGATE_PMC_WINDOW") != 0;
    if (interval && ioctl(fd, 0x2400, 0)) return 2;
    if (mask && ioctl(fd, 0x2401, 0)) return 2;
    volatile unsigned long x = 0;
    for (unsigned long i = 0; i < 2000000; i++) x += i;
    if (interval && !mask && ioctl(fd, 0x2401, 0)) return 2;
    if (!interval && mask && ioctl(fd, 0x2400, 0)) return 2;
    return x == 0;
  }
  int pid = fork(), status;
  if (!pid) { execl(argv[0], argv[0], "loop", (char *)0); _exit(127); }
  if (pid < 0 || waitpid(pid, &status, 0) < 0) return 2;
  return WIFEXITED(status) ? WEXITSTATUS(status) : 2;
}
C
taskset -c "${cpu%%[,-]*}" gcc -O2 -Wall -Wextra -Werror -o "$work/child" "$work/child.c"
run() { taskset -c "${cpu%%[,-]*}" setarch "$(uname -m)" -R "$work/pmcrun" "$@"; }
run "$work/child" > "$work/all.log" 2>&1
SELFGATE_PMC_PARENT_ONLY=1 run "$work/child" > "$work/parent.log" 2>&1
all=$(selfgate_pmc_refs "$work/all.log")
parent=$(selfgate_pmc_refs "$work/parent.log")
[ "$all" -gt "$((parent + 1000000))" ]
if ! run "$work/child" no-fd > "$work/no-fd.log" 2>&1; then
  echo "FAIL counter leaked its descriptor/environment into an ordinary row" >&2; exit 1;
fi
SELFGATE_PMC_WINDOW=1 SELFGATE_PMC_CONTROL=0 run "$work/child" window > "$work/interval.log" 2>&1
SELFGATE_PMC_WINDOW=1 SELFGATE_PMC_CONTROL=1 run "$work/child" window > "$work/zero.log" 2>&1
interval=$(selfgate_pmc_refs "$work/interval.log")
zero=$(selfgate_pmc_refs "$work/zero.log")
window=$((interval-zero))
printf 'interval count=%s control=%s\n' "$interval" "$zero"
[ "$interval" -gt 11900000 ] && [ "$interval" -lt 12100000 ]
[ "$zero" -gt 0 ] && [ "$zero" -lt 100000 ]
# Nonzero exits and signals must stay nonzero and cannot parse as measurements.
if run /bin/false > "$work/false.log" 2>&1; then exit 1; else rc=$?; fi
[ "$rc" = 1 ]
if selfgate_pmc_refs "$work/false.log"; then exit 1; fi
if run "$work/child" signal > "$work/signal.log" 2>&1; then exit 1; else rc=$?; fi
[ "$rc" = 143 ]
if selfgate_pmc_refs "$work/signal.log"; then exit 1; fi
# A malformed/duplicated reading is an error, rather than a silent green.
printf 'instr=123 rc=0\ninstr=124 rc=0\n' > "$work/duplicate.log"
if selfgate_pmc_refs "$work/duplicate.log"; then exit 1; fi
printf 'PASS inheritance (%s > %s), interval window (%s), exit, signal, duplicate reading\n' "$all" "$parent" "$window"
