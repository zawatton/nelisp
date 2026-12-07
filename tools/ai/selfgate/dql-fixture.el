;;; dql-fixture.el --- Package initialization with short hook lists -*- lexical-binding: nil; -*-

(defvar selfgate-dql-hooks nil)
(require 'cus-edit)

(defvar selfgate-dql-count 0)

;; Register one callback per group and remove obsolete registrations.
;; Empty hooks and singleton removals are common during package loading.
(dotimes (group 128)
  (let* ((callback (intern (format "selfgate-dql-hook-%d" group)))
         (retired (list callback))
         (available (list 'identity 'ignore))
         (disabled (list callback callback callback)))
    (defalias callback #'ignore)
    (setq selfgate-dql-hooks
          (list (delq callback nil)
                (delq callback retired)
                (delq callback available)
                (delq callback disabled)
                (remq callback (list callback 'identity 'ignore))))
    (unless (equal selfgate-dql-hooks '(nil nil (identity ignore) nil (identity ignore)))
      (error "Unexpected hooks in group %s" group))
    (setq selfgate-dql-count (1+ selfgate-dql-count))))

(provide 'dql-fixture)
