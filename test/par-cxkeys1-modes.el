;;; par-cxkeys1-modes.el --- Major mode setup compatibility snapshot -*- lexical-binding: t; -*-

(dolist (feature '(cc-mode python org calc add-log compile bytecomp diff-mode dired
                  ielm emacs-lisp-mode eshell shell term so-long tab-line
                  json-mode rect vc vc-dir vc-git vc-hg log-view log-edit
                  calendar replace outline tabulated-list grep buff-menu xref treesit
                  vc-bzr vc-cvs vc-rcs vc-sccs vc-svn auth-source bibtex dig
                  doc-view epa eww grep image-mode mail-mode message mml
                  smime url-cookie vtable))
  (condition-case err (require feature) (error (princ (format "require %s error=%s\n" feature (car err))))))

(princ (format "variable-local-property deactivate-mark=%s\n"
               (if (local-variable-if-set-p 'deactivate-mark) t nil)))
(defun par-cxkeys1--stable-local-value (variable value)
  (cond
   ((eq variable 'default-directory) '<directory>)
   ((or (null value) (eq value t) (symbolp value) (numberp value)) value)
   ((stringp value)
    (if (string-match-p "\\`/" value) "<path>"
      (if (string-match-p "\\`\\*[^*]+\\*.*\\'" value) "<buffer-name>"
        (replace-regexp-in-string
         "\n" "\\n"
         (replace-regexp-in-string "\r" "\\r"
                                   (replace-regexp-in-string "\t" "\\t" value t t)
                                   t t)
         t t))))
   ((bufferp value) '<buffer>)
   ((markerp value) '<marker>)
   ((keymapp value) '<keymap>)
   ((functionp value) '<function>)
   ((hash-table-p value) '<hash-table>)
   ((consp value)
    (if (proper-list-p value)
        (mapcar (lambda (item) (par-cxkeys1--stable-local-value variable item)) value)
      (cons (par-cxkeys1--stable-local-value variable (car value))
            (par-cxkeys1--stable-local-value variable (cdr value)))))
   ((vectorp value)
    (cons 'vector (mapcar (lambda (item) (par-cxkeys1--stable-local-value variable item))
                          (append value nil))))
   (t (format "<%s>" (type-of value)))))

(defun par-cxkeys1--local-variable-snapshot ()
  (sort (mapcar (lambda (entry) (if (consp entry) (car entry) entry))
                (buffer-local-variables))
        (lambda (a b) (string< (symbol-name a) (symbol-name b)))))

(defun par-cxkeys1-mode-snapshot (mode)
  (if (or (not (fboundp mode))
      (and (eq mode 'treesit-explore-mode)
           (not (and (fboundp 'treesit-parser-list)
                     (subr-primitive-p 'treesit-parser-list)))))
      (princ (format "mode %s unavailable\n" mode))
    (with-temp-buffer
      (let* ((hook (intern (concat (symbol-name mode) "-hook")))
             (ran nil)
             (marker (lambda () (setq ran t))))
        (add-hook hook marker)
        (when (eq mode 'org-mode) (require 'imenu nil t))
        (condition-case err
            (progn
              (funcall mode)
              (princ (format "mode %s major=%s hook-ran=%s locals=%S\n"
                             mode major-mode (if ran t nil)
                             (mapcar (lambda (var) (cons var (symbol-value var)))
                                     '(indent-tabs-mode tab-width fill-column
                                       comment-start comment-end comment-use-syntax
                                       truncate-lines sentence-end-double-space))))
              (princ (format "  local-variables=%S\n" (par-cxkeys1--local-variable-snapshot)))
              (princ (format "  syntax=%S abbrev=%S font-lock=%S\n"
                             (mapcar (lambda (ch) (cons ch (char-syntax ch)))
                                     '(?a ?0 ?_ ?\( ?\) ?/ ?\n))
                             (and local-abbrev-table (abbrev-table-name local-abbrev-table))
                             (and (boundp 'font-lock-defaults) font-lock-defaults)))
              (when (keymapp (current-local-map))
                (princ (format "  local-map-count=%d\n"
                               (let ((n 0)) (map-keymap (lambda (_k _v) (setq n (1+ n))) (current-local-map)) n))))
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert "alpha(beta, gamma)\n   delta\n")
                (condition-case indent-err
                    (progn (indent-region (point-min) (point-max))
                           (princ (format "  indent=%S\n" (buffer-string))))
                  (error (princ (format "  indent-error=%S\n" indent-err))))))
          (error (princ (format "mode %s error=%S\n" mode err))))))))

(dolist (mode '(fundamental-mode text-mode prog-mode emacs-lisp-mode
                lisp-interaction-mode c-mode python-mode org-mode
                calc-mode change-log-mode compilation-mode diff-mode dired-mode
                help-mode ielm emacs-lisp-compilation-mode eshell-mode
                shell-mode term-mode so-long-mode json-mode tab-line-mode
                compilation-minor-mode diff-minor-mode rectangle-mark-mode
                log-edit-mode log-view-mode vc-dir-mode vc-git-log-view-mode
                vc-hg-log-view-mode calendar-mode occur-mode occur-edit-mode
                outline-mode comint-mode messages-buffer-mode process-menu-mode
                shell-command-mode tabulated-list-mode xref--xref-buffer-mode
                vc-log-mode Buffer-menu-mode awk-mode java-mode sh-mode
                pike-mode c++-mode objc-mode idl-mode visual-line-mode
                buffer-menu-mode bash-ts-mode calc-trail-mode clean-mode
                completion-list-mode context-menu-mode edit-abbrevs-mode
                elisp-byte-code-mode eshell-arg-mode eshell-command-mode
                eshell-proc-mode find-function-mode inferior-emacs-lisp-mode
                inferior-python-mode lisp-data-mode minibuffer-mode
                mouse-shift-adjust-mode org-cdlatex-mode org-src-mode orgtbl-mode
                outline-minor-mode paragraph-indent-text-mode python-base-mode
                read-extended-command-mode sh-base-mode tab-bar-mode
                tab-switcher-mode treesit-explore-mode vc-git-log-edit-mode
                vc-git-region-history-mode vc-hg-log-edit-mode
                xref-edit-mode xref-mouse-mode compilation-shell-minor-mode
                completion-in-region-mode isearch-mode lisp-mode
                minibuffer-inactive-mode mode-line-column-line-number-mode
                python-ts-mode tab-bar-history-mode treesit--explorer-tree-mode
                vc-bzr-log-view-mode vc-cvs-log-view-mode vc-dir-git-mode
                vc-hg-region-history-mode vc-rcs-log-view-mode
                vc-sccs-log-view-mode vc-svn-log-view-mode
                xref--transient-buffer-mode authinfo-mode bibtex-mode dig-mode
                doc-view--text-view-mode doc-view-minor-mode doc-view-mode
                doc-view-presentation-mode epa-info-mode epa-key-list-mode
                epa-key-mode eshell-cmpl-mode eshell-hist-mode eshell-pred-mode
                eshell-prompt-mode eshell-var-mode eww-bookmark-mode
                eww-buffers-mode eww-history-mode eww-mode grep-edit-mode grep-mode
                image-minor-mode image-mode mail-mode
                message-mode mml-mode smime-mode url-cookie-mode vtable-header-mode))
  (par-cxkeys1-mode-snapshot mode))

(define-derived-mode par-cxkeys1-derived-mode nil "CXProbe")
(with-temp-buffer
  (par-cxkeys1-derived-mode)
  (princ (format "derived abbrev=%s\n"
                 (and local-abbrev-table
                      (abbrev-table-name local-abbrev-table)))))

