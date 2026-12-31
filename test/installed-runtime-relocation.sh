#!/bin/sh
# Check that an installed runtime cohort works with its build tree out of reach.
#
#   test/installed-runtime-relocation.sh BUILD_TREE SCRATCH_DIR [COHORT_DIR]
#
# Without COHORT_DIR a cohort is installed from BUILD_TREE into a new directory
# under SCRATCH_DIR with tools/install-cohort.sh.  The checks then run from a scratch HOME and
# working directory inside a private mount namespace (unshare -rm) in which an
# empty tmpfs covers BUILD_TREE; nothing on disk changes.
set -eu
[ $# -ge 2 ] || { echo "usage: $0 BUILD_TREE SCRATCH_DIR [COHORT_DIR]" >&2; exit 2; }
here=$(cd "$(dirname "$0")/.." && pwd -P)
build=$(cd "$1" && pwd -P)
mkdir -p "$2"
work=$(cd "$2" && pwd -P)
case $work/ in "$build"/*) echo "SCRATCH_DIR must not be inside BUILD_TREE" >&2; exit 2;; esac
# Each run gets a directory of its own; nothing is removed.
work=$(mktemp -d "$work/run.XXXXXX")
mkdir "$work/home" "$work/cwd" "$work/link"
if [ $# -ge 3 ]; then
    cohort=$(cd "$3" && pwd -P)
else
    "$here/tools/install-cohort.sh" "$build" "$work/prefix" >"$work/install.log" 2>&1 ||
        { tail -n 5 "$work/install.log" >&2; exit 1; }
    tail -n 1 "$work/install.log"
    cohort=$work/prefix
fi
ln -s "$cohort/nelisp" "$work/link/nelisp"

# The path goes into the probe, not the environment: the runtime copies the
# environment into variables, which would then name the build tree.
printf '(defvar relocation-probe-build "%s")\n' "$build" >"$work/probe.el"
cat >>"$work/probe.el" <<'EL'
(defvar relocation-probe-failures 0)
(defun relocation-probe-fail (text)
  (setq relocation-probe-failures (1+ relocation-probe-failures))
  (princ (concat "FAIL " text "\n")))
(defun relocation-probe-names-build (value depth)
  "Non-nil when VALUE holds a string naming the build tree."
  (cond ((stringp value) (string-search relocation-probe-build value))
        ((and (consp value) (< depth 12))
         (let ((tail value) (n 0) found)
           (while (and (consp tail) (not found) (< n 5000))
             (setq found (relocation-probe-names-build (car tail) (1+ depth))
                   tail (cdr tail)
                   n (1+ n)))
           (or found (and tail (not (consp tail))
                          (relocation-probe-names-build tail (1+ depth))))))))
(dolist (name '(zlib-decompress-region zlib-available-p call-process-region
                copysign set-file-times))
  (unless (fboundp name) (relocation-probe-fail (format "void function %s" name))))
(unless (boundp 'float-pi) (relocation-probe-fail "void variable float-pi"))
(condition-case err
    (unless (equal (decode-coding-string "\202\240" 'cp932) "\u3042")
      (relocation-probe-fail "cp932 decodes to the wrong text"))
  (error (relocation-probe-fail (format "cp932: %S" err))))
(mapatoms
 (lambda (name)
   (when (and (default-boundp name)
              (not (string-prefix-p "relocation-probe-" (symbol-name name)))
              (not (eq name 'process-environment))
              (relocation-probe-names-build (default-value name) 0))
     (relocation-probe-fail (format "variable %s names the build tree" name)))))
(dolist (name '(data-directory exec-directory))
  (let ((dir (and (boundp name) (symbol-value name))))
    (unless (and (stringp dir) (file-name-absolute-p dir) (file-directory-p dir))
      (relocation-probe-fail (format "%s is no directory: %S" name dir)))))
(dolist (dir (and (boundp 'charset-map-path) charset-map-path))
  (unless (and (file-name-absolute-p dir) (file-directory-p dir))
    (relocation-probe-fail (format "charset-map-path entry: %S" dir))))
(dolist (dir load-path)
  (when (and dir (not (file-name-absolute-p dir)))
    (relocation-probe-fail (format "relative load-path entry: %s" dir))))
(dolist (feature '(cl-lib json url))
  (condition-case err (require feature)
    (error (relocation-probe-fail (format "require %s: %S" feature err)))))
(princ (format "PROBE-DONE failures=%d\n" relocation-probe-failures))
(kill-emacs (if (= relocation-probe-failures 0) 0 1))
EL

cat >"$work/args.el" <<'EL'
(princ (format "ARGS %S\n" argv))
EL

# Start forms of the program itself, run inside the namespace through a link in
# another directory.  $1 is that link, $2 the directory of the scripts.
cat >"$work/starts.sh" <<'SH'
check() { # NAME PATTERN OUTPUT
    if printf '%s\n' "$3" | grep -q -- "$2"; then
        echo "START-OK $1"
    else
        echo "FAIL $1: $(printf '%s' "$3" | head -c 150 | tr '\n' ' ')"
    fi
}
form='(if (file-name-absolute-p data-directory) (decode-coding-string "\202\240" (quote cp932)) 0)'
check 'REPL from standard input' 'あ' "$(printf '(princ %s)\n' "$form" | "$1" 2>&1)"
check '--eval alone' 'あ' "$("$1" --eval "$form" 2>&1)"
check '-l FILE with arguments' '^ARGS .*"one" "two"' "$("$1" -l "$2/args.el" -- one two 2>&1)"
check 'exec-directory is absolute' '^"*/' "$("$1" --eval '(princ exec-directory)' 2>&1)"
SH

status=0
(
    cd "$work/cwd"
    env -i PATH=/usr/bin:/bin HOME="$work/home" LANG=C.UTF-8 \
        timeout 600 unshare -rm sh -c '
            mount -t tmpfs none "$1" || exit 97
            [ -z "$(ls -A "$1")" ] || exit 98
            echo "HIDDEN build tree is an empty tmpfs: $(findmnt -no FSTYPE "$1")"
            sh "$3/starts.sh" "$2" "$3"
            exec "$2" --batch -Q --load "$3/probe.el"
        ' sh "$build" "$work/link/nelisp" "$work"
) >"$work/probe.log" 2>&1 || status=$?
grep -E '^(HIDDEN|FAIL|PROBE-DONE)' "$work/probe.log" | head -n 25 | cut -c1-200
if [ "$status" -eq 0 ] && grep -q '^PROBE-DONE failures=0$' "$work/probe.log" &&
        grep -q '^HIDDEN ' "$work/probe.log" && ! grep -q '^FAIL' "$work/probe.log" &&
        [ "$(grep -c '^START-OK' "$work/probe.log")" = 4 ]; then
    echo PASS
else
    echo "FAIL (exit $status; log $work/probe.log)"
    exit 1
fi
