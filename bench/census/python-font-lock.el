;;; python-font-lock.el --- One-shot matcher census -*- lexical-binding: t; -*-

;; Run in a fresh batch process. See python-font-lock.md for the two drivers.
;; Wrap the compiled keyword list only after font-lock has set its defaults.
(find-file (expand-file-name "tools/ai/selfgate/cpython/argparse.py"))
(defvar py-counts nil)
(defvar py-last nil)
(defun py-bump (key)
  (let ((cell (assq key py-counts)))
    (if cell (setcdr cell (1+ (cdr cell)))
      (push (cons key 1) py-counts))))
(defun py-mark (key)
  (when (fboundp 'pcf-ir-request)
    (pcf-ir-request 2)
    (princ (format "MARK %S\n" key))))
(defun py-wrap (matcher index)
  (lambda (limit)
    (unless (eq py-last index)
      (setq py-last index)
      (py-mark index))
    (py-bump index)
    (if (stringp matcher) (re-search-forward matcher limit t)
      (funcall matcher limit))))
(defun py-before (&rest _)
  (let ((i 0))
    (dolist (kw (cddr font-lock-keywords))
      (setq i (1+ i))
      (setcar kw (py-wrap (car kw) i)))))
(defun py-counter (key)
  (lambda (&rest _) (py-bump key)))
(advice-add 'font-lock-fontify-keywords-region :before #'py-before)
(dolist (key '(syntax-ppss parse-partial-sexp python-syntax-context
               match-data set-match-data put-text-property add-face-text-property
               add-text-properties font-lock-apply-highlight jit-lock-function
               jit-lock-fontify-now font-lock-fontify-region
               font-lock-fontify-syntactically-region syntax-propertize
               re-search-forward))
  (when (fboundp key) (advice-add key :before (py-counter key))))
(when (fboundp 'pcf-ir-request) (pcf-ir-request 0))
(font-lock-ensure 1 (save-excursion (goto-char 1) (forward-line 200) (point)))
(when (fboundp 'pcf-ir-request) (pcf-ir-request 1))
(princ (format "%S %S\n" major-mode (reverse py-counts)))
