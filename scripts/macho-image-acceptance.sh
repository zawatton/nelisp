#!/bin/sh
# Try the macOS arm64 reader on an Apple silicon Mac and write one log that
# says what failed.  Needs macOS 12 or later and nothing else: no Homebrew, no
# root, no Xcode, no Emacs.  Only the `nemacs -nw' stage needs python3 and a
# runtime dump or bootstrap bundle.
#
#   sh scripts/macho-image-acceptance.sh [-o LOG] [READER]
#
# READER defaults to target/nelisp-macos, built on any host with
#   make standalone-reader-macos
# and copied to the Mac together with the scripts and test directories.
#
# Stages: the machine, the file, the signature (verify, sign a copy, start),
# evaluation, files, processes, network, memory, comparison tests, and the
# sample images of nelisp-macho-image-acceptance.el if they were written.
# A stage that fails does not stop the others, unless the reader cannot start.
set -u

log=
if [ "${1:-}" = "-o" ]; then log=$2; shift 2; fi
root=$(cd "$(dirname "$0")/.." && pwd)
reader=${1:-$root/target/nelisp-macos}
[ -n "$log" ] || log=$PWD/nelisp-macos-acceptance.log
: > "$log" || { echo "cannot write $log" >&2; exit 2; }
# MACHO_ACCEPTANCE_RUNNER runs the reader under the Linux stand-in for dyld
# (test/fixtures/macho-run.c); on a Mac it is empty.
runner=${MACHO_ACCEPTANCE_RUNNER:-}
# Longer limits, for the stand-in, which is many times slower than a Mac.
scale=${MACHO_ACCEPTANCE_SCALE:-1}

say() { echo "$*" | tee -a "$log"; }

if [ -z "$runner" ] && [ "$(uname -s)/$(uname -m)" != "Darwin/arm64" ]; then
  say "SKIP: an arm64 Mac is needed (this is $(uname -s)/$(uname -m))"
  exit 0
fi

work=$(mktemp -d "${TMPDIR:-/tmp}/nelisp-acceptance.XXXXXX") || exit 2
trap 'rm -rf "$work"' EXIT
: > "$work/marker"
checked=0
failed=0

# Run a command with a limit of $1 seconds; perl is part of macOS.
limited() {
  perl -e 'alarm shift() * shift(); exec @ARGV or die "cannot run: $!\n"' \
    "$scale" "$@"
}

# A crash report of the reader written since the script started.
crash_reports() {
  for report in "$HOME"/Library/Logs/DiagnosticReports/nelisp*; do
    [ -f "$report" ] || continue
    [ "$report" -nt "$work/marker" ] || continue
    echo "--- crash report $report" >> "$log"
    head -c 40000 "$report" >> "$log"
    echo >> "$log"
    : > "$work/marker"
  done
}

# run NAME SECONDS WANTED-STATUS WANTED-OUTPUT COMMAND...
# WANTED-OUTPUT "-" accepts any output.  Everything goes to the log.
run() {
  name=$1 seconds=$2 want=$3 expected=$4
  shift 4
  {
    echo
    echo "=== $name"
    printf 'command:'
    printf ' %s' "$@"
    echo
  } >> "$log"
  got=0
  begin=$(date +%s)
  limited "$seconds" "$@" > "$work/out" 2> "$work/err" < /dev/null || got=$?
  checked=$((checked + 1))
  problem=
  if [ "$got" -ne "$want" ]; then
    problem="status $got, expected $want"
    [ "$got" -gt 128 ] && problem="$problem (signal $((got - 128)))"
    [ "$got" -eq 142 ] && problem="$problem (longer than $seconds seconds)"
  elif [ "$expected" != "-" ] && [ "$(cat "$work/out")" != "$expected" ]; then
    problem="other output, expected: $expected"
  fi
  {
    echo "status: $got, $(($(date +%s) - begin)) seconds"
    echo "--- stdout (last 100 lines)"
    tail -n 100 "$work/out"
    echo "--- stderr (last 100 lines)"
    tail -n 100 "$work/err"
  } >> "$log"
  if [ -z "$problem" ]; then
    say "PASS: $name"
    return 0
  fi
  say "FAIL: $name: $problem"
  failed=$((failed + 1))
  sleep 2                       # the crash report is written afterwards
  crash_reports
  return 1
}

# ev NAME WANTED-OUTPUT FORM: the reader evaluates FORM and prints its value.
ev() {
  run "$1" 120 0 "$2" $runner "$copy" --no-runtime-dump --eval "$3"
}

finish() {
  say "GATE-COUNT checked=$checked findings=$failed"
  say "The log is $log"
  [ "$failed" -eq 0 ]
  exit
}

# ---- The machine and the file.
say "nelisp macOS acceptance, $(date -u '+%Y-%m-%dT%H:%M:%SZ')"
{
  uname -a
  sw_vers 2>/dev/null
  sysctl -n machdep.cpu.brand_string hw.pagesize hw.memsize 2>/dev/null
  csrutil status 2>/dev/null
} >> "$log"

if [ ! -f "$reader" ]; then
  say "FAIL: there is no reader at $reader"
  exit 1
fi
{
  ls -l "$reader"
  shasum -a 256 "$reader"
  file "$reader"
  xattr -l "$reader"
  cat "$reader".version.json 2>/dev/null
} >> "$log" 2>&1

# ---- Signature and start.  The original is left as it was delivered.
copy=$work/nelisp
cp "$reader" "$copy" && chmod 755 "$copy" || { say "FAIL: cannot copy the reader"; finish; }
xattr -c "$copy" 2>/dev/null

if command -v codesign >/dev/null 2>&1; then
  run "signature written by NeLisp" 120 0 - codesign --verify --verbose=4 "$copy"
  run "start with that signature" 120 0 - $runner "$copy" --version
  { codesign -d --verbose=4 "$copy"; } >> "$log" 2>&1
  run "sign again with codesign" 120 0 - codesign --force --sign - "$copy"
  run "signature of codesign" 120 0 - codesign --verify --verbose=4 "$copy"
else
  say "note: no codesign; only the signature written by NeLisp is used"
fi

if ! run "start" 120 0 - $runner "$copy" --version; then
  say "The reader does not start; the later stages are skipped."
  finish
fi

# ---- Evaluation.
ev "add two numbers" "3" '(+ 1 2)'
ev "system type" 'darwin' 'system-type'
ev "integers, floats, lists" '(80779853376 0.3333333333333333 1099511627776 (2 3 4))' \
   '(list (* 123456 654321) (/ 1.0 3) (expt 2 40) (mapcar (function 1+) (quote (1 2 3))))'
ev "strings" '("xxx" "ABC" 5)' \
   '(list (make-string 3 ?x) (upcase "abc") (length "h\u00e9llo"))'
ev "errors and catch" '(wrong-type-argument caught)' \
   '(list (condition-case e (car 1) (error (car e))) (catch (quote c) (throw (quote c) (quote caught))))'

# ---- Memory: the collector must run with a large and changing set.
ev "allocation and garbage collection" '801' \
   '(let (v) (dotimes (i 200000) (push (make-string 100 ?a) v) (if (> (length v) 1000) (setq v nil))) (garbage-collect) (length v))'

# ---- Files and time.
data=$work/data
ev "write, stat, rename, delete" '(t 8 t nil)' \
   "(progn (write-region \"one\\ntwo\\n\" nil \"$data\") (list (file-exists-p \"$data\") (nth 7 (file-attributes \"$data\")) (progn (rename-file \"$data\" \"${data}2\") (file-exists-p \"${data}2\")) (progn (delete-file \"${data}2\") (file-exists-p \"${data}2\"))))"
ev "read back" '"abc\n"' \
   "(progn (write-region \"abc\\n\" nil \"$data\") (with-temp-buffer (insert-file-contents \"$data\") (buffer-string)))"
ev "directory" '("." ".." "a" "b")' \
   "(progn (make-directory \"$work/dir\") (write-region \"\" nil \"$work/dir/b\") (write-region \"\" nil \"$work/dir/a\") (directory-files \"$work/dir\"))"
ev "symbolic link" '"data"' \
   "(progn (write-region \"\" nil \"$data\") (make-symbolic-link \"data\" \"$work/link\") (file-symlink-p \"$work/link\"))"
ev "time" '("1970-01-01" t)' \
   '(list (format-time-string "%F" 0 t) (> (float-time) 1700000000.0))'
ev "environment and process id" '(t t)' \
   '(list (stringp (getenv "HOME")) (> (emacs-pid) 0))'

# ---- Processes and the network.
ev "call-process" '(3 "out\n")' \
   '(with-temp-buffer (list (call-process "/bin/sh" nil t nil "-c" "echo out; exit 3") (buffer-string)))'
ev "loopback server socket" 't' \
   '(let ((p (make-network-process :name "s" :server t :host "127.0.0.1" :service t))) (prog1 (integerp (process-contact p :service)) (delete-process p)))'

# ---- Comparison tests: the output is what GNU Emacs printed.
list=$root/scripts/macho-acceptance-tests.txt
if [ -f "$list" ]; then
  # Under a clean home, as GNU wrote the files.
  mkdir -p "$work/home" "$work/tmp" "$work/cwd"
  passed=0 total=0
  for row in $(grep -v '^#' "$list"); do
    total=$((total + 1))
    test=$root/test/$row.el
    form="(progn (load \"$test\" nil t t t) (terpri) (princ \"NEMLSPAR-END\\n\") (kill-emacs 0))"
    {
      echo
      echo "=== comparison test $row"
    } >> "$log"
    got=0
    (cd "$work/cwd" &&
       HOME=$work/home TMPDIR=$work/tmp LC_ALL=C.UTF-8 TZ=UTC NELISP_HOME=$root \
       limited 180 $runner "$copy" --no-runtime-dump --eval "$form" \
       > "$work/out" 2> "$work/err" < /dev/null) || got=$?
    sed '/^NEMLSPAR-END$/,$d' "$work/out" | sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' > "$work/actual"
    sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' "$root/test/$row.gnu" > "$work/wanted"
    if [ "$got" -eq 0 ] && cmp -s "$work/actual" "$work/wanted"; then
      passed=$((passed + 1))
      echo "match" >> "$log"
    else
      {
        echo "status: $got"
        echo "--- difference from GNU (first 40 lines)"
        diff "$work/wanted" "$work/actual" | head -n 40
        echo "--- stderr (last 40 lines)"
        tail -n 40 "$work/err"
      } >> "$log"
      say "FAIL: comparison test $row (status $got)"
      crash_reports
    fi
  done
  checked=$((checked + total))
  failed=$((failed + total - passed))
  say "comparison tests: $passed of $total match GNU"
fi

# ---- The terminal editor: open a file, type, save, quit in a pseudo terminal.
# It needs python3 and a runtime dump or the bootstrap bundle to bake one from
# (scripts/macos-nemacs-nw-acceptance.sh); MACHO_ACCEPTANCE_NW=required makes
# a missing input a failure.  The stand-in cannot run the launcher.
bundle=${NEMACS_NW_BUNDLE:-$root/build/nemacs-bootstrap.el}
if [ -z "$runner" ] &&
   { [ -n "${NEMACS_NW_DUMP:-}" ] || [ -r "$bundle" ] ||
     [ "${MACHO_ACCEPTANCE_NW:-}" = required ]; }; then
  run "nemacs -nw: open, type, save, quit" 3600 0 - \
    sh "$root/scripts/macos-nemacs-nw-acceptance.sh" -o "$work/nw.log" "$copy"
  [ -f "$work/nw.log" ] && cat "$work/nw.log" >> "$log"
else
  say "note: the nemacs -nw stage was not run (no runtime dump or bootstrap bundle)"
fi

# ---- The sample images of the Mach-O writer, if they were written.
dir=$root/dist/macho-image-acceptance
if [ -f "$dir/exit42" ]; then
  cp "$dir"/* "$work/" 2>/dev/null
  for file in exit42 imports uses-dylib libtwice.dylib; do
    run "image signature of $file" 60 0 - codesign --verify --verbose "$work/$file"
  done
  run "image exit42" 60 42 - "$work/exit42"
  run "image imports" 60 42 - "$work/imports"
  run "image uses-dylib" 60 42 - "$work/uses-dylib"
  # Only with the command line tools: the system linker accepts the dylib and
  # dyld relocates its pointer.
  if xcrun -f clang >/dev/null 2>&1; then
    cat > "$work/main.c" <<'EOC'
#include <dlfcn.h>
extern long twice(long);
extern long (*twice_pointer)(long);
int main(void) {
  void *self = dlopen("@executable_path/libtwice.dylib", RTLD_NOW);
  return self && dlsym(self, "twice") == (void *)twice
    && twice_pointer(-4) == 8 ? 0 : 1;
}
EOC
    run "clang links the dylib" 120 0 - xcrun clang -o "$work/c-uses-dylib" "$work/main.c" "$work/libtwice.dylib"
    run "C calls the dylib" 60 0 - "$work/c-uses-dylib"
  fi
fi

finish
