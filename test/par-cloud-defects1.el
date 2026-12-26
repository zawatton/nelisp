;;; par-cloud-defects1.el --- small GNU differences, batch 1 -*- lexical-binding: t; -*-

(defmacro par-cd1 (&rest body)
  `(progn (prin1 (condition-case e (progn ,@body) (error e))) (terpri)))

;; 1. delete-consecutive-dups, rassq-delete-all, default-file-modes.
(par-cd1 (delete-consecutive-dups (list 1 1 2 2 2 1 3 3)))
(par-cd1 (delete-consecutive-dups (list "a" "a" "b" "a") t))
(par-cd1 (rassq-delete-all 'x (list (cons 1 'x) 5 (cons 2 'y) (cons 3 'x))))
(par-cd1 (let ((old (default-file-modes)))
           (unwind-protect
               (list (integerp old)
                     (progn (set-default-file-modes #o640) (default-file-modes))
                     (with-file-modes #o600 (default-file-modes))
                     (default-file-modes))
             (set-default-file-modes old))))
(par-cd1 (set-default-file-modes 'bad))
(par-cd1 (let ((file (make-temp-file "par-cd1" nil ".el"
                                     ";; -*- lexical-binding: t -*-\n(defun par-cd1-compiled () 42)\n")))
           (unwind-protect
               (list (byte-compile-file file)
                     (load (concat file "c") nil t t)
                     (par-cd1-compiled))
             (delete-file file)
             (delete-file (concat file "c")))))

;; 2. func-arity of an autoload.
(autoload 'par-cd1-missing "par-cd1-no-such-file")
(par-cd1 (func-arity (symbol-function 'par-cd1-missing)))
(par-cd1 (func-arity 'par-cd1-missing))
(let ((file (make-temp-file "par-cd1-auto" nil ".el"
                            "(defun par-cd1-auto (a &optional b) (list a b))\n")))
  (unwind-protect
      (progn
        (autoload 'par-cd1-auto file)
        (par-cd1 (car-safe (symbol-function 'par-cd1-auto)))
        (par-cd1 (func-arity 'par-cd1-auto))
        (par-cd1 (func-arity 'par-cd1-auto)))
    (delete-file file)))
(par-cd1 (func-arity 'par-cd1-never-defined))

;; 3. Variables that GNU defines in C or preloaded Lisp.
(par-cd1 while-no-input-ignore-events)
(par-cd1 dynamic-library-suffixes)
(par-cd1 font-weight-table)
(par-cd1 font-slant-table)
(par-cd1 font-width-table)
(par-cd1 (setq font-weight-table nil))
(par-cd1 emacs-copyright)
(par-cd1 null-device)
(par-cd1 (list (keymapp local-function-key-map)
               (eq (keymap-parent local-function-key-map) function-key-map)))
(par-cd1 (mapcar #'special-variable-p
                 '(local-function-key-map while-no-input-ignore-events
                   dynamic-library-suffixes font-weight-table emacs-copyright
                   null-device)))
;; GNU without native compilation leaves this one void.
(par-cd1 (or (not (boundp 'comp-subr-arities-h))
             (hash-table-p comp-subr-arities-h)))

;; 4. kill-local-variable and set-default-toplevel-value notify watchers.
(defvar par-cd1-log nil)
(defun par-cd1-watch (symbol value operation where)
  (push (list symbol value operation (and where (buffer-name where)))
        par-cd1-log))
(defmacro par-cd1-w (&rest body)
  `(progn (setq par-cd1-log nil)
          (par-cd1 (list (progn ,@body) (reverse par-cd1-log)))))
(defvar par-cd1-var 0)
(defvar par-cd1-plain 0)
(defvaralias 'par-cd1-alias 'par-cd1-var)
(make-variable-buffer-local 'par-cd1-auto-local)
(add-variable-watcher 'par-cd1-var #'par-cd1-watch)
(add-variable-watcher 'par-cd1-plain #'par-cd1-watch)
(add-variable-watcher 'par-cd1-auto-local #'par-cd1-watch)
(add-variable-watcher 'fill-column #'par-cd1-watch)
(par-cd1-w (set-default-toplevel-value 'par-cd1-var 1))
(par-cd1-w (with-temp-buffer (kill-local-variable 'par-cd1-var)))
(par-cd1-w (with-temp-buffer
             (make-local-variable 'par-cd1-var)
             (setq par-cd1-var 5)
             (kill-local-variable 'par-cd1-var)))
(par-cd1-w (with-temp-buffer (kill-local-variable 'par-cd1-var)))
(par-cd1-w (with-temp-buffer
             (make-local-variable 'par-cd1-alias)
             (kill-local-variable 'par-cd1-alias)))
(par-cd1-w (kill-local-variable 'par-cd1-plain))
(par-cd1-w (with-temp-buffer (kill-local-variable 'par-cd1-auto-local)))
(par-cd1-w (with-temp-buffer (kill-local-variable 'fill-column)))

;; 5. A nil parent reaches the syntax scanners.
(defun par-cd1-word-end ()
  (goto-char (point-min))
  (forward-word 1)
  (point))
(with-temp-buffer
  (let ((table (make-syntax-table))
        (middle (make-syntax-table)))
    (modify-syntax-entry ?_ "w" middle)
    (set-syntax-table table)
    (insert "ab_cd ef")
    (set-char-table-parent table middle)
    (par-cd1 (par-cd1-word-end))
    (set-char-table-parent middle nil)
    (par-cd1 (list (par-cd1-word-end) (char-syntax ?a)))
    (modify-syntax-entry ?b " " table)
    (par-cd1 (par-cd1-word-end))
    (set-char-table-parent table nil)
    (par-cd1 (par-cd1-word-end))))
(with-temp-buffer
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?c "w" table)
    (set-syntax-table table)
    (insert "ab cd ef")
    (par-cd1 (par-cd1-word-end))
    (set-char-table-parent table nil)
    (par-cd1 (par-cd1-word-end))
    (set-char-table-parent table (standard-syntax-table))
    (par-cd1 (par-cd1-word-end))))

;; 7. NaN payloads.
(dolist (literal '("+.5e+NaN" "-.5e+NaN" ".5e+NaN" "-.0e+NaN" "1.5e+NaN"
                   "0.5e+NaN" "5.e+NaN" "5e+NaN" "12.75e+NaN" "+.e+NaN"
                   ".e+NaN" "1.0e+NaN" "-7e+NaN" "  +.5e+NaN"
                   "2251799813685246.0e+NaN" "4503599627370495.0e+NaN"
                   "4503599627370496.0e+NaN" "99999999999999999999.0e+NaN"
                   ".5e+INF" "+.5e1" "-.25"))
  (par-cd1 (list literal (string-to-number literal) (read literal))))
(par-cd1 (list +.5e+NaN .5e+NaN -.5e+NaN 7.25e+NaN '(+.5e+NaN . -.5e+NaN)))

;; 8. The batch *scratch* buffer.
(with-current-buffer "*scratch*"
  (par-cd1 (list major-mode mode-name lexical-binding
                 (eq (current-local-map) lisp-interaction-mode-map)
                 (eq (syntax-table) emacs-lisp-mode-syntax-table)
                 (buffer-modified-p))))
(par-cd1 (buffer-local-value 'major-mode (get-buffer "*scratch*")))
