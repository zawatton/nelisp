;;; -*- lexical-binding: t; -*-
(require 'dabbrev)
(require 'hippie-exp)
(defun cxspeed5-expansion-capture (kind contents)
  (with-temp-buffer
    (let ((dabbrev-check-other-buffers nil)
          (dabbrev-backward-only t)
          (hippie-expand-try-functions-list '(try-expand-dabbrev))
          (he-num -1)
          (he-tried-table nil)
          (local-abbrev-table (and (eq kind 'abbrev) cxspeed5-abbrev-table))
          (inhibit-message t)
          (ring-bell-function #'ignore))
      (when (eq kind 'abbrev) (abbrev-mode 1))
      (insert contents)
      (goto-char (point-max))
      (condition-case err
          (progn
            (pcase kind
              ('dabbrev (dabbrev-expand nil))
              ('hippie (hippie-expand nil))
              ('abbrev (expand-abbrev)))
            (list (buffer-size)
                  (buffer-substring-no-properties
                   (max (point-min) (- (point-max) 16)) (point-max))))
        (error (list 'error err))))))
(let ((large (concat (mapconcat (lambda (_) "candidate")
                                (number-sequence 1 10000) "\n")
                     "\ncan")))
  (dolist (kind '(dabbrev hippie))
    (prin1 (list kind 'short
                 (cxspeed5-expansion-capture kind "candidate\ncan")))
    (terpri)
    (prin1 (list kind 'multibyte
                 (cxspeed5-expansion-capture kind "λambda\nλ")))
    (terpri)
    (prin1 (list kind 'large
                 (cxspeed5-expansion-capture kind large)))
    (terpri)))
(define-abbrev-table 'cxspeed5-abbrev-table '(("cnd" "candidate")))
(prin1 (list 'abbrev (cxspeed5-expansion-capture 'abbrev "cnd")))
(terpri)
