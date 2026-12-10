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

;; Keep a few marked cells among many full blocks of temporary conses.
;; Reuse the free list between collections as well as checking the roots.
(let ((witnesses (make-vector 16 nil))
      (gc-cons-threshold most-positive-fixnum))
  (dotimes (i 256)
    (let (temporary)
      (dotimes (j 2500)
        (push j temporary))
      (unless (= (length temporary) 2500)
        (error "Lost a temporary cons")))
    (when (= (% i 16) 0)
      (aset witnesses (/ i 16) (cons i (vector i)))))
  (let ((blocks (nth 12 (nelisp--arena-stats))))
    (dotimes (_ 2)
      (garbage-collect)
      (unless (< (nth 12 (nelisp--arena-stats)) blocks)
        (error "No dead cons blocks returned"))
      (dotimes (i (length witnesses))
        (let ((pair (aref witnesses i))
              (expected (* 16 i)))
          (unless (and (= (car pair) expected)
                       (= (aref (cdr pair) 0) expected))
            (error "Lost a marked cell during block reclamation"))))
      (let (reused)
        (dotimes (i 4096)
          (push i reused))
        (unless (and (= (length reused) 4096) (= (car reused) 4095))
          (error "Lost a cell while reusing swept blocks"))))))

;; Span multiple growth chunks. Keep unboxed interior addresses as well as
;; Lisp objects between large dead allocations.
(let ((witnesses (make-vector 7 nil))
      (gc-cons-threshold most-positive-fixnum))
  (dotimes (i (length witnesses))
    (alloc-bytes (* 64 1024 1024) 8)
    (let ((interior (+ (alloc-bytes 96 8) 24)))
      (ptr-write-u64 interior 0 (+ 9000 i))
      (aset witnesses i (cons interior (make-vector 32 i)))))
  (let ((before (nelisp--arena-stats)))
    (unless (>= (nth 9 before) 3)
      (error "Sparse-sweep stress did not grow the arena"))
    (dotimes (_ 2)
      (garbage-collect)
      (unless (< (nth 4 (nelisp--arena-stats)) (- (nth 3 before) (* 128 1024 1024)))
        (error "Large dead arena allocations were retained"))
      (dotimes (i (length witnesses))
        (let ((witness (aref witnesses i)))
          (unless (and (= (ptr-read-u64 (car witness) 0) (+ 9000 i))
                       (equal (cdr witness) (make-vector 32 i)))
            (error "Arena sweep lost a survivor between free runs")))))))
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
