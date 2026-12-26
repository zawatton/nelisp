;;; rt-prof.el --- self time per Lisp function for one form -*- lexical-binding: t; -*-
;; Loaded into the runtime by rt-prof.sh.  Every function written in Lisp gets a timing wrapper for the measured run and is
;; put back afterwards.  The wrapper calls only primitives, so it can't call itself.  A function that somebody holds as a
;; value (a hook, a dispatch table) is not wrapped there: its time counts for the caller.

(defvar rt-prof--child 0.0 "Time taken by the wrapped functions that the current one called.")

(defun rt-prof--wrap (old cell)
  "Return OLD timed into CELL, a vector of calls, self seconds and total seconds."
  (lambda (&rest args)
    (let ((outer rt-prof--child)
          (start (float-time)))
      (setq rt-prof--child 0.0)
      (unwind-protect (apply old args)
        (let ((total (- (float-time) start)))
          (aset cell 0 (1+ (aref cell 0)))
          (aset cell 1 (+ (aref cell 1) (- total rt-prof--child)))
          (aset cell 2 (+ (aref cell 2) total))
          (setq rt-prof--child (+ outer total)))))))

(defun rt-prof (thunk count top)
  "Call THUNK COUNT times and print the TOP functions by self time, per call of THUNK."
  (funcall thunk)                       ; whatever happens only once
  (let ((names nil) (saved nil) (cells nil) (wall 0.0))
    (mapatoms (lambda (s)
                (when (and (fboundp s)
                           (memq (type-of (symbol-function s)) '(byte-code-function interpreted-function))
                           ;; The runtime's own compiler and `car-safe' are called while
                           ;; a wrapper runs: their time counts for the caller.
                           (not (string-match-p "\\`\\(rt-prof\\|nelisp--fx\\|nelisp-bytecode-jit\\|car-safe\\'\\)"
                                                (symbol-name s))))
                  (push s names))))
    (unwind-protect
        (progn
          (dolist (s names)
            (let ((old (symbol-function s))
                  (cell (vector 0 0.0 0.0)))
              (push (cons s old) saved)
              (push (cons s cell) cells)
              (fset s (rt-prof--wrap old cell))))
          (funcall thunk)               ; new wrappers, first calls
          (dolist (entry cells)
            (aset (cdr entry) 0 0)
            (aset (cdr entry) 1 0.0)
            (aset (cdr entry) 2 0.0))
          (let ((start (float-time))
                (i 0))
            (while (< i count)
              (funcall thunk)
              (setq i (1+ i)))
            (setq wall (- (float-time) start))))
      (dolist (entry saved)
        (fset (car entry) (cdr entry))))
    (setq cells (delq nil (mapcar (lambda (entry) (and (> (aref (cdr entry) 0) 0) entry)) cells)))
    (setq cells (sort cells (lambda (a b) (> (aref (cdr a) 1) (aref (cdr b) 1)))))
    (let ((self 0.0))
      (dolist (entry cells)
        (setq self (+ self (aref (cdr entry) 1))))
      (princ (format "%d runs, %.3f ms each with the wrappers; %d Lisp functions, %.3f ms in their own code\n"
                     count (/ (* 1000 wall) count) (length cells) (/ (* 1000 self) count))))
    (princ (format "%9s %9s %8s  %s\n" "self ms" "total ms" "calls" "function"))
    (while (and cells (> top 0))
      (let ((cell (cdr (car cells))))
        (princ (format "%9.3f %9.3f %8.1f  %s\n" (/ (* 1000 (aref cell 1)) count) (/ (* 1000 (aref cell 2)) count)
                       (/ (float (aref cell 0)) count) (car (car cells)))))
      (setq cells (cdr cells)
            top (1- top)))
    nil))

;;; rt-prof.el ends here
