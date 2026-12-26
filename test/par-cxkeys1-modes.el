;;; par-cxkeys1-modes.el --- Major mode setup compatibility snapshot -*- lexical-binding: t; -*-

(dolist (feature '(cc-mode python org))
  (condition-case err (require feature) (error (princ (format "require %s error=%S\n" feature err)))))

(defun par-cxkeys1-mode-snapshot (mode)
  (if (not (fboundp mode))
      (princ (format "mode %s unavailable\n" mode))
    (with-temp-buffer
      (let* ((hook (intern (concat (symbol-name mode) "-hook")))
             (ran nil)
             (marker (lambda () (setq ran t))))
        (add-hook hook marker)
        (condition-case err
            (progn
              (funcall mode)
              (princ (format "mode %s fn-type=%s major=%s hook-ran=%s locals=%S\n"
                             mode (type-of (symbol-function mode)) major-mode (if ran t nil)
                             (mapcar (lambda (var) (cons var (symbol-value var)))
                                     '(indent-tabs-mode tab-width fill-column
                                       comment-start comment-end comment-use-syntax
                                       truncate-lines sentence-end-double-space))))
              (princ (format "  syntax=%S abbrev=%S font-lock=%S\n"
                             (mapcar (lambda (ch) (cons ch (char-syntax ch)))
                                     '(?a ?0 ?_ ?\( ?\) ?/ ?\n))
                             (and local-abbrev-table (abbrev-table-name local-abbrev-table))
                             (and (boundp 'font-lock-defaults) font-lock-defaults)))
              (when (keymapp (current-local-map))
                (princ (format "  local-map-count=%d\n"
                               (let ((n 0)) (map-keymap (lambda (_k _v) (setq n (1+ n))) (current-local-map)) n))))
              (erase-buffer)
              (insert "alpha(beta, gamma)\n   delta\n")
              (condition-case indent-err
                  (progn (indent-region (point-min) (point-max))
                         (princ (format "  indent=%S\n" (buffer-string))))
                (error (princ (format "  indent-error=%S\n" indent-err)))))
          (error (princ (format "mode %s error=%S\n" mode err))))))))

(dolist (mode '(fundamental-mode text-mode prog-mode emacs-lisp-mode
                lisp-interaction-mode c-mode python-mode org-mode))
  (par-cxkeys1-mode-snapshot mode))

(define-derived-mode par-cxkeys1-derived-mode nil "CXProbe")
(with-temp-buffer
  (par-cxkeys1-derived-mode)
  (princ (format "derived abbrev=%s\n"
                 (and local-abbrev-table
                      (abbrev-table-name local-abbrev-table)))))

