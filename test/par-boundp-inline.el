;;; par-boundp-inline.el --- fboundp/boundp decided inline by native code -*- lexical-binding: t; -*-
;; Native code answers the common cases of `fboundp' and `boundp' without a
;; call.  Every case below must give GNU's answer, whether it takes the
;; inline path or the generic call, including after the two names themselves
;; are redefined or advised.

(defmacro par-bp-c (&rest body) `(condition-case e (progn ,@body) (error e)))

(defun par-bp-fn () nil)
(defmacro par-bp-macro () nil)
(fset 'par-bp-chain-1 'par-bp-fn)
(fset 'par-bp-chain-2 'par-bp-chain-1)
(fset 'par-bp-dangling 'par-bp-never-defined)
(fset 'par-bp-to-t t)
(autoload 'par-bp-auto "par-bp-no-such-file")
(defun par-bp-gone () nil)
(fmakunbound 'par-bp-gone)
(fset 'par-bp-nil nil)

(defvar par-bp-var 1)
(defvar par-bp-nil-var nil)
(defvar par-bp-void)
(defvar par-bp-gone-var 1)
(makunbound 'par-bp-gone-var)
(defvaralias 'par-bp-alias 'par-bp-var)
(defvaralias 'par-bp-alias-void 'par-bp-void)
(defvar-local par-bp-auto-void 1)
(makunbound 'par-bp-auto-void)
(defvar par-bp-local-only)
(makunbound 'par-bp-local-only)

(defvar par-bp-uninterned (make-symbol "par-bp-u"))
(defvar par-bp-uninterned-bound (make-symbol "par-bp-ub"))
(set par-bp-uninterned-bound 1)
(fset par-bp-uninterned-bound #'ignore)

(defvar par-bp-f (byte-compile (lambda (s) (fboundp s))))
(defvar par-bp-b (byte-compile (lambda (s) (boundp s))))

(defun par-bp-row (s)
  (list (par-bp-c (funcall par-bp-f s)) (par-bp-c (funcall par-bp-b s))
        (par-bp-c (fboundp s)) (par-bp-c (boundp s))))

(defun par-bp-symbols ()
  (list 'par-bp-fn 'par-bp-macro 'par-bp-chain-2 'par-bp-dangling 'par-bp-to-t
        'par-bp-auto 'par-bp-gone 'par-bp-nil 'par-bp-never-defined 'if 'car
        'par-bp-var 'par-bp-nil-var 'par-bp-void 'par-bp-gone-var 'par-bp-alias
        'par-bp-alias-void 'par-bp-auto-void 'par-bp-local-only
        nil t :par-bp-kw par-bp-uninterned par-bp-uninterned-bound))

(defun par-bp-table (label)
  (prin1 (list label (mapcar #'par-bp-row (par-bp-symbols))))
  (terpri))

(par-bp-table 'top)
(prin1 (mapcar #'par-bp-row (list 1 "x" 1.5 '(a) [a] (current-buffer))))
(terpri)

;; Dynamic bindings, including one left unbound inside the `let'.
(prin1 (list (let ((par-bp-void 2)) (par-bp-row 'par-bp-void))
             (let ((par-bp-var 2)) (makunbound 'par-bp-var) (par-bp-row 'par-bp-var))
             (par-bp-row 'par-bp-var)
             (let ((par-bp-void 2)) (par-bp-row 'par-bp-alias-void))
             (par-bp-row 'par-bp-void)))
(terpri)

;; Buffer-local values only, read here and from another buffer.
(let ((a (generate-new-buffer " a")) (b (generate-new-buffer " b")))
  (with-current-buffer a
    (set (make-local-variable 'par-bp-local-only) 1)
    (setq par-bp-auto-void 1))
  (prin1 (list (with-current-buffer a
                 (list (par-bp-row 'par-bp-local-only) (par-bp-row 'par-bp-auto-void)))
               (with-current-buffer b
                 (list (par-bp-row 'par-bp-local-only) (par-bp-row 'par-bp-auto-void)))
               (with-current-buffer a
                 (let ((par-bp-local-only 2))
                   (with-current-buffer b (par-bp-row 'par-bp-local-only))))))
  (terpri)
  (kill-buffer a)
  (kill-buffer b))

;; Rows of the runtime that ask `boundp' themselves.
(prin1 (list (par-bp-c (buffer-local-value 'par-bp-var (current-buffer)))
             (par-bp-c (buffer-local-value 'par-bp-void (current-buffer)))
             (par-bp-c (buffer-local-value 'par-bp-alias (current-buffer)))
             (par-bp-c (buffer-local-value :par-bp-kw (current-buffer)))
             (par-bp-c (buffer-local-value 1 (current-buffer)))
             (progn (add-hook 'par-bp-hook-void #'ignore) par-bp-hook-void)))
(terpri)

;; Later definitions are seen by the same compiled call sites.
(fset 'par-bp-never-defined #'ignore)
(defvar par-bp-void 3)
(set 'par-bp-void 3)
(par-bp-table 'defined)
(fmakunbound 'par-bp-never-defined)
(makunbound 'par-bp-void)
(par-bp-table 'removed)

;; The two names redefined, advised and restored.
(dolist (name '(fboundp boundp))
  (let ((original (symbol-function name))
        (seen nil))
    (unwind-protect
        (progn
          (fset name (lambda (s) (list 'redefined s)))
          (prin1 (list (funcall par-bp-f 'par-bp-fn) (funcall par-bp-b 'par-bp-var))))
      (fset name original))
    (terpri)
    (let ((advice (lambda (f s) (push s seen) (list 'advised (funcall f s)))))
      (advice-add name :around advice)
      (unwind-protect
          (prin1 (list (funcall par-bp-f 'par-bp-fn) (funcall par-bp-b 'par-bp-var)))
        (advice-remove name advice)))
    (terpri)
    (prin1 (list name (and (memq (if (eq name 'fboundp) 'par-bp-fn 'par-bp-var) seen) t)
                 (par-bp-row 'par-bp-fn) (par-bp-row 'par-bp-var)))
    (terpri)))
;;; par-boundp-inline.el ends here
