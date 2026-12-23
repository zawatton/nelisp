;;; par-opstate1-cell.el --- Read symbol cells through the public API -*- lexical-binding: t; -*-

(require 'bytecomp)
(require 'nadvice)
(set-default 'lexical-binding t)

(defvar opstate1-cell-value 'default)
(defvaralias 'opstate1-cell-alias 'opstate1-cell-value)
(defvaralias 'opstate1-cell-chain 'opstate1-cell-alias)

(defun opstate1-cell-result (thunk)
  (condition-case err (funcall thunk) (error err)))

(defun opstate1-cell-note (name value)
  (prin1 (list name value))
  (terpri))

(defun opstate1-cell-read (name buffer)
  (list (opstate1-cell-result (lambda () (buffer-local-value name buffer)))
        (local-variable-p name buffer)
        (opstate1-cell-result (lambda () (default-value name)))
        (default-boundp name)))

(let ((local (generate-new-buffer " *opstate1-cell-local*"))
      (other (generate-new-buffer " *opstate1-cell-other*")))
  (unwind-protect
      (with-current-buffer other
        (opstate1-cell-note 'plain (opstate1-cell-read 'opstate1-cell-chain local))
        (with-current-buffer local (setq-local opstate1-cell-value nil))
        (opstate1-cell-note 'local-nil (opstate1-cell-read 'opstate1-cell-chain local))
        (let ((opstate1-cell-value 'dynamic-default))
          (opstate1-cell-note 'dynamic-default
                              (list (opstate1-cell-read 'opstate1-cell-chain local)
                                    (opstate1-cell-read 'opstate1-cell-chain other))))
        (with-current-buffer local
          (let ((opstate1-cell-value 'dynamic-local))
            (opstate1-cell-note 'dynamic-local
                                (list (opstate1-cell-read 'opstate1-cell-chain local)
                                      (opstate1-cell-read 'opstate1-cell-chain other)
                                      (local-variable-p 'opstate1-cell-chain))))
          (makunbound 'opstate1-cell-value))
        (opstate1-cell-note 'local-void (opstate1-cell-read 'opstate1-cell-chain local))
        (makunbound 'opstate1-cell-value)
        (opstate1-cell-note 'default-void (opstate1-cell-read 'opstate1-cell-chain other))
        (set-default 'opstate1-cell-value nil)
        (kill-buffer local)
        (opstate1-cell-note 'dead-buffer (opstate1-cell-read 'opstate1-cell-chain local))
        (let ((name (make-symbol "opstate1-cell-value"))
              (value (propertize "value" 'opstate1-tag 7)))
          (set name value)
          (opstate1-cell-note 'uninterned
                              (list (eq value (buffer-local-value name other))
                                    (eq value (default-value name))
                                    (local-variable-p name other)
                                    (eq (current-buffer) other)))))
    (kill-buffer local)
    (kill-buffer other)))

(dolist (name '(nil t :opstate1 enable-multibyte-characters))
  (opstate1-cell-note name (opstate1-cell-read name (current-buffer))))

(dolist (form '((buffer-local-value nil nil)
                (buffer-local-value 40 nil)
                (buffer-local-value 'opstate1-cell-value "no-such-buffer")
                (local-variable-p 'opstate1-cell-value 40)
                (local-variable-p 40 "no-such-buffer")
                (default-value 40)
                (default-boundp 40)
                (buffer-local-value)
                (local-variable-p)
                (default-value)
                (default-boundp)))
  (opstate1-cell-note form (opstate1-cell-result (lambda () (eval form t)))))

(dolist (form '((buffer-local-value 'opstate1-cell-value (current-buffer))
                (local-variable-p 'opstate1-cell-value)
                (default-value 'opstate1-cell-value)
                (default-boundp 'opstate1-cell-value)))
  (let* ((name (car form))
         (call (byte-compile (list 'lambda nil form)))
         (original (symbol-function name))
         (advice (lambda (&rest _) 'advised)))
    (unwind-protect
        (progn
          (advice-add name :override advice)
          (opstate1-cell-note (list name 'advice) (list (funcall call) (eval form t)))
          (advice-remove name advice)
          (fset name (lambda (&rest _) 'redefined))
          (opstate1-cell-note (list name 'redefinition) (list (funcall call) (eval form t))))
      (fset name original))))
