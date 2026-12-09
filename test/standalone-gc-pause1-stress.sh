#!/usr/bin/env bash
set -euo pipefail

binary=$(realpath "${1:-target/nelisp}")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/home"
export HOME="$work/home"
export GC_PAUSE1_DUMP="$work/stress.dump"

"$binary" --eval '
(progn
  (setq gc-pause1-dump-cons (cons (quote cold) nil)
        gc-pause1-dump-vector (vector nil)
        gc-pause1-dump-hash (make-hash-table :test (quote eq) :weakness (quote key))
        gc-pause1-dump-symbol nil)
  (unless (> (nelisp--arena-dump-image-stream (getenv "GC_PAUSE1_DUMP")) 0)
    (error "Could not write the GC stress dump"))
  (kill-emacs 0))'

cat > "$work/stress.el" <<'ELISP'
;;; -*- lexical-binding: t; -*-
(defvar gc-pause1-dump-cons)
(defvar gc-pause1-dump-vector)
(defvar gc-pause1-dump-hash)
(defvar gc-pause1-dump-symbol)
(defvar gc-pause1-stress (equal (getenv "GC_PAUSE1_STRESS") "1"))
(defvar gc-pause1-count 0)

;; Every allocation in the workload goes through this form. Collect as
;; soon as the result has a Lisp root, before the next operation uses it.
(defmacro gc-pause1-allocate (form)
  `(let ((object ,form))
     (when gc-pause1-stress
       (garbage-collect)
       (setq gc-pause1-count (1+ gc-pause1-count)))
     object))

(let* ((text (gc-pause1-allocate (make-string 5 ?x)))
       (key (gc-pause1-allocate (cons 'key nil)))
       (value (gc-pause1-allocate (vector key text)))
       (table (gc-pause1-allocate (make-hash-table :test 'eq :weakness 'key))))
  (gc-pause1-allocate (puthash key value table))
  (setcar gc-pause1-dump-cons table)
  (setcdr gc-pause1-dump-cons gc-pause1-dump-cons)
  (setq gc-pause1-dump-symbol key))

(garbage-collect)
(let* ((table (car gc-pause1-dump-cons))
       (value (gethash gc-pause1-dump-symbol table)))
  (unless (and (eq (cdr gc-pause1-dump-cons) gc-pause1-dump-cons)
               (= (hash-table-count table) 1)
               (eq gc-pause1-dump-symbol (aref value 0))
               (equal (aref value 1) "xxxxx")
               (= gc-pause1-count (if gc-pause1-stress 5 0)))
    (error "Lost a live value through a mutated dump object"))
  (prin1 (list (aref value 0) (aref value 1) (hash-table-count table)))
  (terpri))

;; Each fresh string is reachable only through its restored owner. Disable
;; conservative stack retention and churn strings before checking the values.
(nelisp--debug-switch 28)
(setcar gc-pause1-dump-cons (make-string 3 ?c))
(aset gc-pause1-dump-vector 0 (make-string 4 ?v))
(puthash 'gc-pause1-dump-key (make-string 5 ?h) gc-pause1-dump-hash)
(setq gc-pause1-dump-symbol (make-string 6 ?s))
(garbage-collect)
(garbage-collect)
(dotimes (_ 4096) (make-string 6 ?x))
(unless (and (equal (car gc-pause1-dump-cons) "ccc")
             (equal (aref gc-pause1-dump-vector 0) "vvvv")
             (equal (gethash 'gc-pause1-dump-key gc-pause1-dump-hash) "hhhhh")
             (equal gc-pause1-dump-symbol "ssssss"))
  (error "A restored owner lost its runtime value"))
(princ "GC-PAUSE1-STRESS-COMPLETE\n")
(kill-emacs 0)
ELISP

for stress in 0 1; do
  GC_PAUSE1_STRESS=$stress "$binary" --cold-load-from "$GC_PAUSE1_DUMP" \
    --load "$work/stress.el" > "$work/$stress.out"
  grep -qx 'GC-PAUSE1-STRESS-COMPLETE' "$work/$stress.out"
done
diff -u "$work/0.out" "$work/1.out"
echo "GC allocation stress PASS (5 forced collections, matching output)"
