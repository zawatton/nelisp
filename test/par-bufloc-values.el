;;; par-bufloc-values.el --- Buffer-local accessor parity -*- lexical-binding: t; -*-
(defvar bufloc-default 'default)
(defvaralias 'bufloc-alias 'bufloc-default)
(let ((buffer (generate-new-buffer " *bufloc-values*" t)))
  (unwind-protect
      (progn
        (prin1 (list 'fallback (buffer-local-value 'bufloc-alias buffer)))
        (terpri)
        (with-current-buffer buffer (setq-local bufloc-default nil))
        (prin1 (list 'local-nil (buffer-local-value 'bufloc-alias buffer)
                     (default-value 'bufloc-alias)))
        (terpri)
        (let ((bufloc-default 'dynamic))
          (prin1 (list 'dynamic (buffer-local-value 'bufloc-alias buffer)
                       (default-value 'bufloc-alias)))
          (terpri))
        (with-current-buffer buffer (makunbound 'bufloc-default))
        (prin1 (list 'local-void
                     (condition-case err
                         (buffer-local-value 'bufloc-alias buffer)
                       (void-variable (car err)))
                     (default-value 'bufloc-alias)))
        (terpri))
    (kill-buffer buffer)))
(prin1 (list 'constants (default-value nil) (default-value t)
             (default-value :bufloc)))
(terpri)
