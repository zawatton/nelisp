;;; nelisp-bootstrap-bytecomp-metadata.el --- GNU compiler properties -*- lexical-binding: t; -*-

(require 'byte-opt)

;; GNU 31.1 properties missing from the standalone image after byte-opt.
;; Read the values from GNU so compiler macros and declarations have one
;; source. Existing runtime properties, including NeLisp extensions, win.
(defconst nelisp-bootstrap--bytecomp-property-gaps
  '((byte-optimizer hash-table-contains-p looking-at-p primitive-function-p
                    string-match-p subr-primitive-p)
    (compiler-macro add-to-list all drop-while evenp lsh member-if minusp oddp plusp)
    (doc-string-elt defclass define-ccl-program define-derived-mode define-generic-mode
                    define-ibuffer-filter define-ibuffer-op define-ibuffer-sorter
                    define-treesit-generic-mode defvar-local ert-deftest
                    ert-font-lock-deftest ert-font-lock-deftest-file)
    (important-return-value alist-get assoc-default assoc-delete-all assq-delete-all
                            copy-overlay function-get hash-table-contains-p
                            replace-regexp-in-string split-string syntax-after)
    (interactive-only bookmark-write epa-decrypt-armor-in-region epa-encrypt-region
                      epa-mail-decrypt epa-mail-import-keys epa-mail-sign epa-mail-verify
                      epa-sign-region epa-verify-cleartext-in-region epa-verify-region)
    (lisp-indent-function combine-change-calls define-auto-insert defvar-local dlet
                          dolist ignore-error ignore-errors letrec prog2 save-window-excursion
                          transient-append-suffix transient-inline-group transient-insert-suffix
                          transient-remove-suffix transient-replace-suffix
                          which-key-add-keymap-based-replacements
                          which-key-add-major-mode-key-based-replacements with-demoted-errors
                          with-local-quit with-memoization with-temp-file with-temp-message
                          without-remote-files)
    (pure evenp last oddp package-get-version string-replace syntax-class)
    (side-effect-free buffer-local-boundp butlast compiled-function-p copy-tree derived-mode-p
                      ensure-list evenp event-basic-type event-modifiers flatten-tree
                      hash-table-contains-p interactive-p last looking-at-p lsh
                      make-composed-keymap match-string minusp number-sequence oddp plusp
                      primitive-function-p process-get remove remq special-form-p
                      string-match-p string-replace subr-primitive-p syntax-class)))

(defun nelisp-bootstrap--literal-compiler-function (fn)
  "Copy GNU compiler bytecode FN with its own documentation made literal."
  (if (byte-code-function-p fn)
      (let ((slots (append fn nil)))
        (when (and (> (length slots) 4) (consp (nth 4 slots)))
          (setf (nth 4 slots) (documentation fn t)))
        (apply #'make-byte-code slots))
    fn))

(defun nelisp-bootstrap--bytecomp-metadata-forms ()
  "Generate declarations to install after the runtime providers are loaded."
  (let ((forms
         (list '(defun nelisp--bytecomp-inline-native (form)
             (let* ((name (car form))
                    (entry (get name 'nelisp--bytecomp-inline-provider))
                    (byte-compile-function-environment
                     (if (and (eq (symbol-function name) (car entry))
                              (not (assq name byte-compile-function-environment)))
                         (cons (cons name (cdr entry)) byte-compile-function-environment)
                       byte-compile-function-environment)))
               (byte-compile-inline-expand form))))))
    (dolist (row nelisp-bootstrap--bytecomp-property-gaps)
      (dolist (name (cdr row))
        (let* ((property (car row))
               (value (get name property)))
          (when value
            (push
             `(when (and (fboundp ',name) (not (get ',name ',property)))
                ,@(cond
                   ((eq value 'byte-compile-inline-expand)
                    (let ((body (nelisp-bootstrap--literal-compiler-function
                                 (indirect-function name))))
                      (if (byte-code-function-p body)
                          `((put ',name 'nelisp--bytecomp-inline-provider
                                 (cons (symbol-function ',name) ',body))
                            (put ',name ',property 'nelisp--bytecomp-inline-native))
                        `((put ',name ',property ',value)))))
                   ((and (eq property 'compiler-macro) (symbolp value) (fboundp value))
                    `((unless (fboundp ',value)
                         (defalias ',value ',(nelisp-bootstrap--literal-compiler-function
                                            (symbol-function value))))
                      (put ',name ',property ',value)))
                   (t `((put ',name ',property ',value)))))
             forms)))))
    (nreverse forms)))

(provide 'nelisp-bootstrap-bytecomp-metadata)
