;;; mode-entry-profile.el --- Time warm major-mode entry -*- lexical-binding: t; -*-

;; GNU: emacs-31.1 -Q --batch -l bench/mode-entry-profile.el -f mle-probe
;; NeLisp: load this file and call (mle-probe) after dump reinitialization.
;; MLE_N sets the sample size. The first three runs use the original
;; functions. The final run wraps named calls and reports their inclusive
;; times and times with measured child calls subtracted.

(defvar mle-probe-child nil)
(defvar mle-probe-totals nil)
(defvar mle-probe-originals nil)

(defun mle-probe-wrap (name group)
  (let ((original (symbol-function name)))
    (push (cons name original) mle-probe-originals)
    (fset name
          (lambda (&rest args)
            (let* ((group (if (and (eq group 'mode-hooks) delay-mode-hooks)
                              'delayed-hooks group))
                   (parent mle-probe-child)
                   (mle-probe-child (vector 0.0))
                   (start (float-time))
                   (value (apply original args))
                   (elapsed (- (float-time) start))
                   (row (gethash group mle-probe-totals)))
              (aset row 0 (1+ (aref row 0)))
              (when parent (aset parent 0 (+ (aref parent 0) elapsed)))
              (aset row 1 (+ (aref row 1) elapsed))
              (aset row 2 (+ (aref row 2) (- elapsed (aref mle-probe-child 0))))
              value)))))

(defun mle-probe-run (count)
  (let ((gc-cons-threshold most-positive-fixnum)
        (step (byte-compile
               '(lambda () (with-temp-buffer (emacs-lisp-mode) (buffer-size))))))
    (dotimes (_ 8) (funcall step))
    (let ((start (float-time)))
      (dotimes (_ count) (funcall step))
      (/ (* 1000000.0 (- (float-time) start)) count))))

(defun mle-probe-hooks ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (hooks)
      (dolist (entry (buffer-local-variables))
        (when (and (consp entry)
                   (string-match-p (rx (or "-hook" "-hooks" "-functions") eos)
                                   (symbol-name (car entry))))
          (let ((value (cdr entry)))
            (push (cons (car entry)
                        (if (listp value)
                            (mapcar (lambda (f) (if (symbolp f) f :closure)) value)
                          (if (symbolp value) value :closure)))
                  hooks))))
      (prin1 (sort hooks (lambda (a b)
                           (string< (symbol-name (car a)) (symbol-name (car b))))))
      (terpri))
    (prin1 (list :before before-change-functions :after after-change-functions
                 :mode-hooks after-change-major-mode-hook
                 :route (byte-code-function-p (symbol-function 'emacs-lisp-mode))))
    (terpri)))

(defun mle-probe ()
  (let ((count (string-to-number (or (getenv "MLE_N") "100")))
        (mle-probe-totals (make-hash-table :test 'eq))
        (mle-probe-originals nil))
    (mle-probe-hooks)
    (dotimes (_ 3) (princ (format "unwrapped %.1f us\n" (mle-probe-run count))))
    (unwind-protect
        (progn
          (dolist (group '((mode emacs-lisp-mode)
                           (buffer generate-new-buffer kill-buffer)
                           (kill-locals kill-all-local-variables)
                           (mode-hooks run-mode-hooks)
                           (delayed-hooks)
                           (hook-installation add-hook)
                           (lisp-mode-variables lisp-mode-variables)
                           (local-keymap use-local-map)
                           (syntax-table set-syntax-table syntax-table standard-syntax-table)
                           (abbrev-table abbrev-table-p abbrev-table-put)
                           (font-lock font-lock-mode turn-on-font-lock jit-lock-mode)
                           (syntax-propertize syntax-propertize syntax-propertize-flush-cache)
                           (make-local make-local-variable)
                           (redisplay emacs-redisplay--precompile-after-major-mode-change)
                           (fx emacs-redisplay--precompile-hot-path-functions)
                           (prime emacs-redisplay--ml-prime-newline-index)))
            (puthash (car group) (vector 0 0.0 0.0) mle-probe-totals)
            (dolist (name (cdr group))
              (when (fboundp name) (mle-probe-wrap name (car group)))))
          (with-temp-buffer (emacs-lisp-mode))
          (maphash (lambda (_ data) (aset data 0 0) (aset data 1 0.0) (aset data 2 0.0))
                   mle-probe-totals)
          (let ((step (byte-compile
                       '(lambda () (with-temp-buffer (emacs-lisp-mode) (buffer-size)))))
                (gc-cons-threshold most-positive-fixnum))
            (dotimes (_ count) (funcall step)))
          (maphash (lambda (group row)
                     (princ (format "%s %.2f calls %.1f inclusive %.1f self us\n"
                                    group (/ (aref row 0) (float count))
                                    (/ (* 1000000.0 (aref row 1)) count)
                                    (/ (* 1000000.0 (aref row 2)) count))))
                   mle-probe-totals))
      (dolist (entry mle-probe-originals)
        (fset (car entry) (cdr entry))))))
