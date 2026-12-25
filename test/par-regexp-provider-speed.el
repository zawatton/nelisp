;;; par-regexp-provider-speed.el --- Compiled regexp consumers -*- lexical-binding: t; -*-

(require 'regexp-opt)

(let ((words '("ab" "abc" "x.d" "éx" "éy" "abc" "ab_"))
      (case-fold-search nil))
  (string-match "\\(sentinel\\)" " sentinel")
  (let ((regexp (regexp-opt words 'symbols)))
    (prin1 (list 'regexp-opt regexp
                 (string-match-p regexp "abc ")
                 (string-match-p regexp "xabcy")
                 (match-data t))))
  (terpri))

(let ((origin (current-buffer)) target result
      (kills 0))
  (let ((kill-buffer-hook (list (lambda () (setq kills (1+ kills))))))
    (setq result
          (with-temp-buffer
            (setq target (current-buffer))
            (insert "  (defun sample)")
            (goto-char (point-min))
            (list (looking-at "[ \t]*(def\\(un\\|macro\\)")
                  (match-beginning 0) (match-end 1)))))
  (prin1 (list 'temporary-buffer result kills
               (buffer-live-p target) (eq origin (current-buffer))))
  (terpri))

;; GNU supplies compiled completion and buffer primitives. On NeLisp these
;; names acquire native backing by compiling their existing Lisp providers.
(prin1 (list 'compiled-providers
             (or (not (boundp 'nelisp-nc--converted))
                 (and (memq 'try-completion nelisp-nc--converted)
                      (memq 'emacs-buffer-builtins--kill-one nelisp-nc--converted)
                      t))))
(terpri)
