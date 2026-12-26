;;; robust-fuzz-names.el --- list GNU's C functions -*- lexical-binding: t; -*-

;; emacs -Q --batch -l test/robust-fuzz-names.el /opt/emacs-src/src
;; Prints "NAME MIN MAX" for every DEFUN that GNU has in this build and that
;; is safe to call with junk.  MAX is `-' for any number.

(defconst rf-excluded
  (concat
   "\\`\\(?:"
   ;; Leave the process, or block waiting for input or another thread.
   "kill-emacs\\|recursive-edit\\|exit-recursive-edit\\|abort-recursive-edit"
   "\\|top-level\\|exit-minibuffer\\|abort-minibuffers\\|suspend-emacs"
   "\\|delete-terminal\\|suspend-tty\\|resume-tty\\|dump-emacs-portable.*\\|sleep-for\\|sit-for"
   "\\|accept-process-output\\|execute-kbd-macro\\|call-interactively"
   "\\|command-execute\\|funcall-interactively\\|thread-join\\|condition-wait"
   "\\|read-from-minibuffer\\|read-string\\|read-no-blanks-input\\|read-command"
   "\\|read-variable\\|read-buffer\\|read-coding-system\\|read-function"
   "\\|read-non-nil-coding-system\\|read-char\\|read-char-exclusive"
   "\\|read-event\\|read-key-sequence\\|read-key-sequence-vector"
   "\\|completing-read\\|yes-or-no-p\\|y-or-n-p\\|read-minibuffer"
   "\\|make-network-process"
   ;; Send signals: -1 as a process id is every process there is.
   "\\|signal-process\\|internal-default-signal-process"
   "\\|internal-default-interrupt-process\\|interrupt-process\\|kill-process"
   "\\|quit-process\\|stop-process\\|continue-process"
   ;; Delete files.
   "\\|delete-file\\|delete-file-internal\\|delete-directory"
   "\\|delete-directory-internal\\|rename-file\\|unlock-file\\|unlock-buffer"
   "\\|move-file-to-trash\\|system-move-file-to-trash"
   ;; Need a display.
   "\\|x-.*\\|xw-.*\\|w32.*\\|ns-.*\\|pgtk-.*\\|haiku-.*\\|android-.*\\|gtk-.*"
   "\\|dbus-.*\\|xwidget.*\\|.*xwidget.*\\|menu-or-popup-active-p\\|x-popup.*"
   "\\|play-sound-internal\\|open-termscript"
   "\\)\\'"))

(let ((dir (car command-line-args-left))
      (names nil))
  (setq command-line-args-left nil)
  (dolist (file (directory-files dir t "\\.c\\'"))
    (with-temp-buffer
      (insert-file-contents file)
      (while (re-search-forward "^DEFUN (\"\\([^\"]+\\)\"" nil t)
        (push (intern (match-string 1)) names))))
  (dolist (name (sort (delete-dups names)
                      (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
    (when (and (fboundp name)
               (not (string-match-p rf-excluded (symbol-name name))))
      (let ((arity (func-arity name)))
        (unless (eq (cdr arity) 'unevalled)
          (princ (format "%s %d %s\n" name (car arity)
                         (if (eq (cdr arity) 'many) "-" (cdr arity)))))))))
;;; robust-fuzz-names.el ends here
