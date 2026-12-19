#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
bin=${NELISP_BIN:-$root/target/nelisp}
dir=$(mktemp -d "${TMPDIR:-/tmp}/nelisp-repl-code-smoke.XXXXXX")
trap 'rm -rf "$dir"' EXIT
cat >"$dir/source.el" <<'EOF'
(defun repl-code-smoke-fn (x) (+ x 1))
EOF
cat >"$dir/source-b.el" <<'EOF'
(defun repl-code-smoke-fn (x) (+ x 10))
EOF
# Reloaded definitions must share special variables with the session, exactly
# like the same file loaded with `load'.
cat >"$dir/vars.el" <<'EOF'
(defun repl-vars-fold () (let ((case-fold-search nil)) (string-match "A" "a")))
(defun repl-vars-const () repl-vars-limit)
(defun repl-vars-let () (let ((repl-vars-dyn 2)) (repl-vars-get)))
(defun repl-vars-set () (set 'repl-vars-dyn (+ 1 (symbol-value 'repl-vars-dyn))))
(defun repl-vars-setq () (setq repl-vars-dyn 50))
EOF
sed '1i ;;; -*- lexical-binding: t; -*-' "$dir/vars.el" >"$dir/vars-lex.el"
echo "(defun repl-vars-closure (x) (lambda () x))" >>"$dir/vars-lex.el"
cat >"$dir/invalid.el" <<'EOF'
(defun repl-code-smoke-fn (x) (+ x 2))
#z
EOF
cat >"$dir/input.el" <<EOF
;; The REPL reads one form per line and goes on after an error, so every
;; check is a single line and records its failure.
(defvar smoke-failed nil)
(defun smoke-fail (&rest args) (setq smoke-failed t) (nelisp--write-stdout-bytes (concat "SMOKE_FAIL " (apply (function format) args) "\\n")))
(load "$root/lisp/nelisp-repl-code.el")
(load "$root/lisp/nelisp-repl-code.el")
(setq code-r1 (nelisp-artifact-reload-source-file "$dir/source.el" "smoke-v1"))
(unless (eq (plist-get code-r1 :status) 'ok) (smoke-fail "reload A failed: %S" code-r1))
(setq code-i1 (nelisp-repl-code-info 'repl-code-smoke-fn))
(unless (and (eq (plist-get code-i1 :status) :current) (= (plist-get code-i1 :reload-generation) 1) (= (repl-code-smoke-fn 1) 2)) (smoke-fail "info A failed: %S" code-i1))
(setq code-r2 (nelisp-artifact-reload-source-file "$dir/source-b.el" "smoke-v2"))
(setq code-i2 (nelisp-repl-code-info 'repl-code-smoke-fn))
(unless (and (eq (plist-get code-r2 :status) 'ok) (eq (plist-get code-i2 :status) :current) (> (plist-get code-i2 :reload-generation) (plist-get code-i1 :reload-generation)) (not (equal (plist-get code-i1 :source-sha256) (plist-get code-i2 :source-sha256))) (equal (plist-get (plist-get code-i2 :source-span) :start) (plist-get (plist-get code-i1 :source-span) :start)) (= (repl-code-smoke-fn 1) 11)) (smoke-fail "info B failed: %S" code-i2))
(setq code-before-invalid code-i2)
(setq code-rbad (nelisp-artifact-reload-source-file "$dir/invalid.el" "smoke-invalid"))
(setq code-ibad (nelisp-repl-code-info 'repl-code-smoke-fn))
(unless (and (eq (plist-get code-rbad :status) 'error) (equal (plist-get code-before-invalid :source-sha256) (plist-get code-ibad :source-sha256)) (= (plist-get code-before-invalid :reload-generation) (plist-get code-ibad :reload-generation))) (smoke-fail "invalid changed info: %S" code-rbad))
(fset 'repl-code-smoke-fn (lambda (x) (+ x 9)))
(unless (eq (plist-get (nelisp-repl-code-info 'repl-code-smoke-fn) :status) :stale) (smoke-fail "fset was not stale"))
(defconst repl-vars-limit 12)
(defvar repl-vars-dyn 1)
(defun repl-vars-get () repl-vars-dyn)
(defun repl-vars-all () (setq repl-vars-dyn 1) (list (repl-vars-fold) (repl-vars-const) (repl-vars-let) (repl-vars-set) repl-vars-dyn (repl-vars-setq) repl-vars-dyn))
(load "$dir/vars.el" nil t t)
(setq vars-want (repl-vars-all))
(unless (equal vars-want '(nil 12 2 2 2 50 50)) (smoke-fail "plain load: %S" vars-want))
(dolist (f '("vars.el" "vars-lex.el")) (mapc #'fmakunbound '(repl-vars-fold repl-vars-const repl-vars-let repl-vars-set repl-vars-setq)) (unless (eq (plist-get (nelisp-artifact-reload-source-file (concat "$dir/" f)) :status) 'ok) (smoke-fail "reload failed: %s" f)) (unless (equal (repl-vars-all) vars-want) (smoke-fail "reloaded %s: %S" f (repl-vars-all))))
(unless (equal (funcall (repl-vars-closure 5)) 5) (smoke-fail "lexical cookie ignored"))
(unless smoke-failed (nelisp--write-stdout-bytes "REPL_CODE_INFO_SMOKE_PASS\\n"))
(exit)
EOF
set +e
NELISP_BIN="$bin" "$root/tools/ai/nelisp-ai.sh" repl --no-prompt <"$dir/input.el" >"$dir/out" 2>"$dir/err"
status=$?
set -e
[ "$status" -eq 0 ]
if grep -aE 'uncaught error|backtrace \(' "$dir/err" "$dir/out" >&2; then exit 1; fi
grep -Fxq REPL_CODE_INFO_SMOKE_PASS "$dir/out" || {
    grep -a SMOKE_FAIL "$dir/out" >&2 || tail -5 "$dir/out" "$dir/err" >&2
    exit 1
}
