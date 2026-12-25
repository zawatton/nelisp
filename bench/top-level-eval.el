;;; top-level-eval.el --- Eval-only GNU library corpus -*- lexical-binding: t; -*-

;; Set TOP_LEVEL_EVAL_ELC_ROOT to the lisp directory of GNU Emacs 31.1.
;; GNU: emacs -Q --batch -l bench/top-level-eval.el -f top-level-eval-run
;; NeLisp: load this file after dump reinit, then call top-level-eval-run.
;; Use a fresh process for each sample. Both runtimes read the same .elc
;; files. Preloaded libraries are evaluated too, and their status is printed.
;; Explicit require/load time for dependencies is subtracted. Autoloads
;; reached through the evaluator can remain in the enclosing form's cost.

(defconst top-level-eval--corpus
  '("emacs-lisp/eieio-core" "emacs-lisp/cl-seq" "emacs-lisp/eieio"
    "edmacro" "kmacro" "transient" "emacs-lisp/ert" "emacs-lisp/benchmark"
    "emacs-lisp/avl-tree" "emacs-lisp/generator" "emacs-lisp/let-alist"
    "emacs-lisp/seq" "emacs-lisp/map" "emacs-lisp/ewoc" "emacs-lisp/pp"
    "emacs-lisp/derived" "emacs-lisp/regexp-opt" "emacs-lisp/ring"
    "emacs-lisp/tabulated-list" "emacs-lisp/checkdoc" "emacs-lisp/cl-indent"
    "emacs-lisp/find-func" "emacs-lisp/pcase" "thingatpt"
    "ansi-color" "button" "format-spec" "ibuffer" "imenu" "emacs-lisp/re-builder"
    "skeleton" "tar-mode" "time" "autorevert" "whitespace"
    "calendar/calendar" "calendar/cal-iso" "calendar/time-date"
    "textmodes/fill" "outline" "textmodes/page" "textmodes/paragraphs"
    "textmodes/text-mode" "textmodes/ispell" "textmodes/flyspell"
    "progmodes/compile" "progmodes/sh-script" "progmodes/python"
    "progmodes/project" "vc/diff-mode"))

(defvar top-level-eval--dependency-seconds nil)
(defvar top-level-eval--inside-dependency nil)

(defun top-level-eval--elapsed (start)
  (float-time (time-subtract (current-time) start)))

(defun top-level-eval--dependency (original &rest args)
  (if (or (null top-level-eval--dependency-seconds)
          top-level-eval--inside-dependency)
      (apply original args)
    (let ((top-level-eval--inside-dependency t)
          (start (current-time)))
      (unwind-protect (apply original args)
        (setq top-level-eval--dependency-seconds
              (+ top-level-eval--dependency-seconds
                 (top-level-eval--elapsed start)))))))

(defun top-level-eval--require (original feature &rest args)
  (if (featurep feature)
      (apply original feature args)
    (apply #'top-level-eval--dependency original feature args)))

(defun top-level-eval--read (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file (nreverse forms))))))

(defun top-level-eval--head (form)
  (let ((head (car-safe form)))
    (if (eq head 'byte-code)
        (let ((constants (append (nth 2 form) nil)))
          (cond ((memq 'custom-declare-variable constants)
                 'byte-code/custom-declare-variable)
                ((memq 'function-put constants) 'byte-code/function-put)
                ((memq 'defalias constants) 'byte-code/defalias)
                (t 'byte-code/other)))
      (or head 'atom))))

(defun top-level-eval--initializer (form)
  (let ((head (car-safe form)))
    (when (memq head '(defvar defconst))
      (let ((value (nth 2 form)))
        (cond ((null (cddr form)) 'declaration)
              ((and (eq head 'defvar) (symbolp (nth 1 form))
                    (default-boundp (nth 1 form))) 'already-bound)
              ((consp value) (car value))
              ((and (symbolp value) value (not (eq value t))
                    (not (keywordp value))) 'symbol-reference)
              (t 'literal))))))

(defun top-level-eval--add (table key elapsed nested)
  (let ((row (or (gethash key table) '(0 0.0 0.0))))
    (puthash key (list (1+ (nth 0 row)) (+ elapsed (nth 1 row))
                      (+ nested (nth 2 row))) table)))

(defun top-level-eval--print (kind table)
  (let (rows)
    (maphash (lambda (key row) (push (cons key row) rows)) table)
    (dolist (row (sort rows (lambda (a b) (> (nth 2 a) (nth 2 b)))))
      (prin1 (cons kind row))
      (terpri))))

(defun top-level-eval-run ()
  "Print (KIND KEY COUNT EVAL-SECONDS DEPENDENCY-SECONDS) rows."
  (let* ((root (or (getenv "TOP_LEVEL_EVAL_ELC_ROOT")
                   (error "Set TOP_LEVEL_EVAL_ELC_ROOT")))
         (load-path (append (cons root (mapcar
                                      (lambda (lib) (file-name-directory
                                                     (expand-file-name lib root)))
                                      top-level-eval--corpus))
                            load-path))
         (gc-cons-threshold most-positive-fixnum)
         (heads (make-hash-table))
         (initializers (make-hash-table :test 'equal))
         (preloaded (copy-sequence features))
         (details (getenv "TOP_LEVEL_EVAL_DETAILS"))
         corpus initializer-forms)
    (dolist (lib top-level-eval--corpus)
      (let* ((file (expand-file-name (concat lib ".elc") root))
             (load-file-name file))
        (push (list lib file (top-level-eval--read file)) corpus)))
    (setq corpus (nreverse corpus))
    (advice-add 'load :around #'top-level-eval--dependency)
    (advice-add 'require :around #'top-level-eval--require)
    (unwind-protect
        (dolist (entry corpus)
          (let* ((lib (nth 0 entry))
                 (load-file-name (nth 1 entry))
                 (load-in-progress t)
                 (current-load-list (list load-file-name))
                 (lexical-environment (list t))
                 (index 0))
            (dolist (form (nth 2 entry))
              (let* ((head (top-level-eval--head form))
                     (initializer (top-level-eval--initializer form))
                     (top-level-eval--dependency-seconds 0.0)
                     (start (current-time)))
                (eval form lexical-environment)
                (let* ((nested top-level-eval--dependency-seconds)
                       (elapsed (max 0.0 (- (top-level-eval--elapsed start) nested))))
                  (top-level-eval--add heads head elapsed nested)
                  (top-level-eval--add heads 'total elapsed nested)
                  (when initializer
                    (top-level-eval--add initializers (cons head initializer) elapsed nested))
                  (when (and details initializer)
                    (push (list 'initializer-form lib index head (nth 1 form)
                                initializer elapsed)
                          initializer-forms))))
              (setq index (1+ index)))
            (prin1 (list 'library lib index
                         (and (memq (intern (file-name-nondirectory lib)) preloaded) t)))
            (terpri)))
      (advice-remove 'require #'top-level-eval--require)
      (advice-remove 'load #'top-level-eval--dependency))
    (top-level-eval--print 'head heads)
    (top-level-eval--print 'initializer initializers)
    (dolist (row (nreverse initializer-forms))
      (prin1 row)
      (terpri))))

;;; top-level-eval.el ends here
