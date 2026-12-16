;;; par-obarray-command-set.el --- Commands in the shared startup obarray -*- lexical-binding: t; -*-

;; The .names file is the sorted printable ASCII intersection of the
;; r109 NOINIT and GNU 31.1 -Q batch symbol inventories. Keep the known
;; unrelated r109 command-role differences visible here.
(let* ((known-differences
        '("backward-delete-char" "bookmark-locate" "bovine-grammar-mode"
          "browse-web" "command-apropos" "customize-variable"
          "customize-variable-other-window" "edebug-defun" "ediff" "ediff-merge"
          "ehelp-command" "epatch" "fetch-bytecode" "global-ede-mode" "gnus"
          "highlight-lines-matching-regexp" "highlight-phrase" "highlight-regexp"
          "highlight-symbol-at-point" "javascript-mode" "make-directory-autoloads"
          "manual-entry" "mkdir" "package-list-packages" "remove-hook" "run-lisp"
          "semantic-mode" "shell-script-mode" "speedbar-frame" "srecode-template-mode"
          "trace-function" "unhighlight-regexp" "update-directory-autoloads"
          "wisent-grammar-mode" "xml-mode"
          "byte-recompile-file" "calc-mode" "comint-mode" "dired-do-flagged-delete"
          "dired-find-alternate-file" "dired-omit-mode" "dired-unmark" "fringe-mode"
          "horizontal-scroll-bar-mode" "scroll-bar-mode" "scroll-bar-toolkit-scroll"
          "shell-command-mode" "text-property-search-forward" "tool-bar-mode"
          "touch-screen-pinch" "touch-screen-preview-select" "touch-screen-scroll"
          "widget-backward" "widget-button-click" "widget-button-press" "widget-forward"))
       (file (expand-file-name "par-obarray-command-set.names"
                               (file-name-directory load-file-name)))
       (names (with-temp-buffer
                (insert-file-contents-literally file)
                (split-string (buffer-string) "\n" t)))
       commands)
  (dolist (name names)
    (unless (member name known-differences)
      (let ((symbol (intern-soft name)))
        (when (and symbol (commandp symbol))
          (push name commands)))))
  (let ((inventory (list (length commands)
                         (secure-hash 'sha256 (mapconcat #'identity (nreverse commands) "\n")))))
    ;; GNU 31.1 startup inventories vary with the build configuration.
    ;; Accept the two measured inventories by exact fingerprint so a missing
    ;; or additional command cannot pass just by preserving the count.
    (prin1 (list 'shared-commands
                 (if (member inventory
                             '((2953 "e20e761dbdae6afa7be2fbb2ab91fe220bf6b3f592c21a849705af027a73cee6")
                               (2955 "50d8df5f43885e2dac5ae016ef58eb05e294eb4cfc4054768f5ba780c28d3a4a")))
                     t
                   inventory))))
  (terpri))

(let (leaks)
  (dolist (name '("emacs-buffer-builtins--delete-char-wrapper"
                  "emacs-command-loop-abort-recursive-edit"
                  "emacs-command-loop-digit-argument"
                  "emacs-command-loop-execute-extended-command"
                  "emacs-command-loop-exit-recursive-edit"
                  "emacs-command-loop-keyboard-quit"
                  "emacs-command-loop-negative-argument"
                  "emacs-command-loop-recursive-edit"
                  "emacs-command-loop-top-level"
                  "emacs-command-loop-universal-argument"
                  "emacs-buffer-builtins--delete-region-wrapper"
                  "emacs-buffer-builtins--erase-buffer-wrapper"
                  "emacs-buffer-builtins--insert-char-wrapper"
                  "emacs-buffer-builtins--native-goto-char-fn"
                  "emacs-command-loop-kill-emacs"
                  "emacs-edit--forward-word-lisp"
                  "emacs-edit--forward-word-perbuf"
                  "emacs-edit-native-kill-line"
                  "emacs-frame-builtins--iconify-frame"
                  "emacs-minibuffer-abort-recursive-edit"
                  "emacs-parity-skk--customize-option"
                  "emacs-parity-skk--customize-option-other-window"
                  "emacs-parity-skk--customize-unsaved"
                  "emacs-process-delete-process"
                  "emacs-process-signal-process"
                  "files--native-goto-char-fn"
                  "nelisp--bytecode-goto-char"
                  "nelisp--bytecode-indent-to"
                  "nelisp--bytecode-widen"
                  "nelisp--forward-word-reference"
                  "nelisp-buffer-local-kill"
                  "nelisp-buffer-local-make"
                  "nemacs-gnu-startup--server-start"
                  "nemacs-main--run-buffer-kill"
                  "nemacs-main--run-buffer-menu"
                  "nemacs-main--run-directory-browser"
                  "nemacs-main--run-file-save"
                  "nemacs-main--run-file-visit"
                  "nemacs-main--run-info-directory"
                  "nemacs-main--run-info-file"
                  "nemacs-main--run-info-next"
                  "nemacs-main--run-info-prev"
                  "nemacs-main--run-info-up"
                  "nemacs-main--run-key-help"
                  "nemacs-main--run-mx-entry"
                  "nemacs-main--run-replace"
                  "nemacs-main--run-shell"
                  "nemacs-main--run-switch-buffer"
                  "nlre--search-forward-entry"))
    (let ((symbol (intern-soft name)))
      (when (and symbol (or (commandp symbol) (interactive-form symbol)))
        (push name leaks))))
  (prin1 (list 'interactive-implementation-bindings (nreverse leaks)))
  (terpri))

(prin1 (mapcar
        (lambda (symbol)
          (list symbol (commandp symbol) (interactive-form symbol)
                (commandp (indirect-function symbol))))
        '(forward-word search-forward)))
(terpri)

(prin1 (cons 'public-bindings
             (mapcar (lambda (symbol) (commandp (symbol-function symbol)))
                     '(abort-recursive-edit delete-char delete-region insert-char kill-emacs))))
(terpri)

(prin1 (cons 'public-command-loop-bindings
             (mapcar #'commandp '(abort-recursive-edit digit-argument
                                 execute-extended-command exit-recursive-edit
                                 keyboard-quit negative-argument recursive-edit
                                 top-level universal-argument))))
(terpri)

(let (missing)
  (when (featurep 'nemacs-main)
    ;; The TUI calls these private adapters directly.  They must remain
    ;; callable without becoming extra M-x commands absent from GNU.
    (dolist (name '(nemacs-main-describe-key-interactive
                    nemacs-main-dired-interactive
                    nemacs-main-execute-extended-command
                    nemacs-main-find-file-interactive
                    nemacs-main-info-file-interactive
                    nemacs-main-info-interactive
                    nemacs-main-info-next-interactive
                    nemacs-main-info-prev-interactive
                    nemacs-main-info-up-interactive
                    nemacs-main-kill-buffer-interactive
                    nemacs-main-list-buffers-interactive
                    nemacs-main-query-replace-interactive
                    nemacs-main-save-buffer-interactive
                    nemacs-main-shell-command-interactive
                    nemacs-main-switch-to-buffer-interactive))
      (unless (and (fboundp name)
                   (functionp (symbol-function name))
                   (nemacs-main--direct-tui-command-p name))
        (push name missing))))
  (prin1 (list 'missing-tui-commands (nreverse missing)))
  (terpri))

;; Exercise the startup adapter in a dump run without repeating GNU startup.
(when (fboundp 'nemacs-gnu-startup-run)
  (let ((top-level (symbol-function 'normal-top-level)))
    (unwind-protect
        (progn
          (fset 'normal-top-level #'ignore)
          (nemacs-gnu-startup-run t '("--batch" "-Q")))
      (fset 'normal-top-level top-level))))
(prin1 (list 'quote-setup-command (commandp 'startup--setup-quote-display)))
(terpri)

(when (fboundp 'emacs-edit-install-native-command-shims)
  (emacs-edit-install-native-command-shims))
(prin1 (list 'kill-line-command (commandp 'kill-line) (interactive-form 'kill-line)
             (commandp (indirect-function 'kill-line))))
(terpri)
