;;; par-alloc-gc-words.el --- Constructor and intern transport budgets -*- lexical-binding: t; -*-

(require 'cl-lib)
(defun par-alloc-gc--intern (n name)
  (let (value)
    (while (> n 0)
      (setq value (intern name) n (1- n)))
    value))

(defun par-alloc-gc--string (n length char)
  (let (value)
    (while (> n 0)
      (setq value (make-string length char) n (1- n)))
    value))

(defun par-alloc-gc--vector (n text)
  (let (value)
    (while (> n 0)
      (setq value (read text) n (1- n)))
    value))

(defun par-alloc-gc--count (fn n args)
  (if (fboundp 'nelisp--debug-switch)
      (let* ((collections gcs-done)
             (before (nelisp--debug-switch 78))
             (value (apply fn n args))
             (after (nelisp--debug-switch 78)))
        (unless (= collections gcs-done)
          (error "Allocation budget was reset during measurement"))
        (cons (- after before) value))
    (let* ((before (memory-use-counts))
           (value (apply fn n args))
           (after (memory-use-counts)))
      (cons (cl-mapcar #'- after before) value))))

(let ((gc-cons-threshold 1073741824)
      (gc-cons-percentage 1.0)
      (n 64))
  ;; NeLisp charges physical bytes to its poll budget. The 10-byte string
  ;; costs a 32-byte header and a 24-byte aligned sdata record. The baked
  ;; call still conses two 16-byte argument cells. The vector reader's
  ;; budget includes its parser and excludes a 40-byte transport view.
  ;; GNU counts Lisp objects (or elements for vectors), with no view boxes.
  (dolist (row '((par-alloc-gc--intern ("car") car 0)
                 (par-alloc-gc--string (10 97) "aaaaaaaaaa" 88)
                 (par-alloc-gc--vector ("[1 2]") [1 2] 624)))
    (let* ((fn (byte-compile (car row)))
           (args (nth 1 row))
           (expected (nth 2 row))
           (debt (nth 3 row))
           (existing (apply fn 1 args))
           (zero (par-alloc-gc--count fn 0 args))
           (sample (par-alloc-gc--count fn n args)))
      (prin1
       (list (car row)
             (equal (cdr sample) expected)
             (if (eq (car row) 'par-alloc-gc--intern)
                 (eq (cdr sample) existing)
               (not (eq (cdr sample) existing)))
             (if (fboundp 'nelisp--debug-switch)
                 (<= (- (car sample) (car zero)) (* n debt))
               (let ((counts (cl-mapcar #'- (car sample) (car zero))))
                 (cond
                  ((eq (car row) 'par-alloc-gc--intern)
                   (equal counts '(0 0 0 0 0 0 0)))
                  ((eq (car row) 'par-alloc-gc--string)
                   (equal counts (list 0 0 0 0 (* n 10) 0 n)))
                  (t (= (nth 2 counts) (* n 2))))))))
      (terpri))))
