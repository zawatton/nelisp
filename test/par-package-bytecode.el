;;; par-package-bytecode.el --- package primitive representation -*- lexical-binding: t; -*-

;; The standalone callable wrapper must reach the evaluator's special form.
(unless (catch 'package-bytecode-check
          (funcall #'throw 'package-bytecode-check t))
  (error "The callable throw wrapper did not exit its catch"))

;; A first public edit fires first-change-hook once, then only after the
;; buffer is made unmodified again. Inhibited edits do not fire it.
(let ((count 0))
  (with-temp-buffer
    (let ((first-change-hook (list (lambda () (setq count (1+ count))))))
      (set-buffer-modified-p nil)
      (insert "a")
      (unless (= count 1)
        (error "first-change-hook first edit count: %d" count))
      (insert "b")
      (unless (= count 1)
        (error "first-change-hook repeated on modified buffer: %d" count))
      (set-buffer-modified-p nil)
      (insert "c")
      (unless (= count 2)
        (error "first-change-hook after reset count: %d" count))
      (set-buffer-modified-p nil)
      (let ((inhibit-modification-hooks t))
        (insert "d"))
      (unless (= count 2)
        (error "first-change-hook ran during inhibited edit: %d" count)))))

(defun par-package-bytecode--body (name)
  "Return NAME's callable body underneath any GNU advice."
  (let ((body (indirect-function name)))
    (while (and (fboundp 'advice--p) (ignore-errors (advice--p body)))
      (setq body (indirect-function (advice--cdr body))))
    body))

(defun par-package-bytecode--fx-p (body)
  "Whether BODY has an installed FX/native record in the standalone VM."
  (when (and (fboundp 'nelisp--closure-cons) (boundp 'nelisp--fx-table))
    (let* ((closure (nelisp--closure-cons body))
           (record (and (eq (car-safe closure) 'closure)
                        (gethash (nthcdr 3 closure) nelisp--fx-table))))
      (and (vectorp record)
           (nemacs-runtime-dump--fx-shape-p record closure)))))

;; GNU owns these functions in C. NeLisp's package definitions are compiled
;; unless their bootstrap position or an admitted FX provider requires source.
(let ((inventory
       (expand-file-name "../tools/nelisp-c-primitive-inventory.txt"
                         (file-name-directory load-file-name)))
      (standalone (fboundp 'nelisp--lh-segment))
      (checked 0)
      failures)
  (with-temp-buffer
    (insert-file-contents inventory)
    (goto-char (point-min))
    (while (re-search-forward "^\\([^#\t\n][^\t\n]*\\)\t" nil t)
      (let* ((name (intern (match-string 1)))
             (owner (and standalone (symbol-file name 'defun))))
        (when (if standalone
                  (and owner (string-match-p "/packages/[^/]+/src/" owner))
                (and (fboundp name) (subrp (symbol-function name))
                     (not (subr-native-elisp-p (symbol-function name)))))
          (setq checked (1+ checked))
          (when (and standalone (fboundp name)
                     ;; The regexp cache wraps modify-syntax-entry in an
                     ;; interpreted closure around its compiled definition.
                     ;; Process preload builds these adapters at runtime.
                     (not (memq name '(modify-syntax-entry process-send-string
                                       set-process-plist set-process-query-on-exit-flag
                                       ;; The network arm of these two.
                                       process-name process-type)))
                     (interpreted-function-p (par-package-bytecode--body name))
                     (not (par-package-bytecode--fx-p (par-package-bytecode--body name)))
                     (not (member (file-name-nondirectory owner)
                                  (bound-and-true-p nelisp-bootstrap-package-source-files)))
                     (not (memq name
                                (bound-and-true-p nelisp-bootstrap-package-source-functions))))
            (push (cons name (file-name-nondirectory owner)) failures))))))
  (unless (> checked 100)
    (error "Package bytecode census checked only %d primitive names" checked))
  (when failures
    (error "Unexpected source package primitives: %S" (nreverse failures)))
  (when standalone
    ;; This package publishes its final forward-word implementation with
    ;; fset, which does not add a symbol-file entry.
    (unless (or (byte-code-function-p (par-package-bytecode--body 'forward-word))
                (par-package-bytecode--fx-p (par-package-bytecode--body 'forward-word)))
      (error "The package forward-word body has no compiled provider"))
    ;; These cells come from wrappers copied into FXIR-owned public names,
    ;; including one alias installed after the bundle has been loaded.
    (dolist (name '(call-process get-text-property text-properties-at))
      (when (byte-code-function-p (par-package-bytecode--body name))
        (error "A package alias replaced the FXIR source for %S" name))))
  (prin1 '(package-bytecode pass))
  (terpri))
