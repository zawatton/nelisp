;;; emacs-cc-fileio-1.el --- fileio.c primitives -*- lexical-binding: t; -*-

;;; Code:

(unless (fboundp 'access-file)
  (defun access-file (filename string)
    "Access FILENAME, and get an error if that does not work."
    (unless (file-readable-p filename)
      (signal 'file-missing (list string "No such file or directory" filename)))
    nil))

(unless (fboundp 'clear-buffer-auto-save-failure)
  (defun clear-buffer-auto-save-failure ()
    "Permit a retry of the current buffer's auto-save."
    (setq emacs-cc-fileio-1--auto-save-failure-time nil)))

(unless (fboundp 'delete-directory-internal)
  (defvar emacs-cc-fileio--delete-directory-primitive
    (symbol-function 'delete-directory)
    "Original directory-removal leaf before GNU files.el replaces its facade.")
  (defun delete-directory-internal (directory)
    "Delete the directory named DIRECTORY.  Does not follow symlinks."
    (funcall emacs-cc-fileio--delete-directory-primitive directory)))

(unless (fboundp 'delete-file-internal)
  (defvar emacs-cc-fileio--delete-file-primitive
    (symbol-function 'delete-file)
    "Original file-removal leaf before GNU files.el replaces its facade.")
  (defun delete-file-internal (filename)
    "Delete file named FILENAME; internal use only."
    (unless (stringp filename) (signal 'wrong-type-argument (list 'stringp filename)))
    (funcall emacs-cc-fileio--delete-file-primitive filename)))

(unless (fboundp 'directory-name-p)
  (defun directory-name-p (&rest arguments)
  "Return non-nil if NAME ends with a directory separator character."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'directory-name-p (length arguments))))
  (let ((name (car arguments)))
    (unless (stringp name)
      (signal 'wrong-type-argument (list 'stringp name)))
    (and (> (length name) 0)
         (memq (aref name (1- (length name))) '(?/ ?\\)) t))))

(defvar auto-save-hook)
(defvar auto-save-include-big-deletions)
(defvar emacs-cc-fileio-2--auto-saved-tick)
(defvar-local emacs-cc-fileio-1--auto-save-failure-time nil)
(put 'emacs-cc-fileio-1--auto-save-failure-time 'permanent-local t)

;;; do-auto-save (fileio.c)

(defun emacs-cc-fileio-1--auto-save-mode-bits ()
  "Return the permission bits of the current buffer's auto-save file."
  (let ((modes (and buffer-file-name (file-modes buffer-file-name))))
    (if modes (logand (logior modes #o600) #o777) #o666)))

(defun emacs-cc-fileio-1--write-auto-save ()
  "Write the current buffer to its auto-save file (auto_save_1)."
  (save-restriction
    (widen)
    (let ((coding-system-for-write buffer-file-coding-system)
          (buffer-file-format (if (eq buffer-auto-save-file-format t)
                                  buffer-file-format
                                buffer-auto-save-file-format)))
      (with-file-modes (logand (emacs-cc-fileio-1--auto-save-mode-bits)
                               (default-file-modes))
        (write-region nil nil buffer-auto-save-file-name nil
                      (if auto-save-visited-file-name t 'lambda))))))

(defun emacs-cc-fileio-1--write-list-file (buffers)
  "Record the auto-save files of BUFFERS in `auto-save-list-file-name'."
  (when (stringp auto-save-list-file-name)
    (let* ((file (expand-file-name auto-save-list-file-name))
           (directory (file-name-directory file))
           (text ""))
      (unless (file-directory-p directory)
        (condition-case nil
            (with-file-modes #o700 (make-directory directory t))
          (error nil)))
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (stringp buffer-auto-save-file-name)
              (setq text (concat text (or buffer-file-name "") "\n"
                                 buffer-auto-save-file-name "\n"))))))
      ;; GNU writes the list with stdio and ignores a file it cannot open.
      (condition-case nil
          (let ((coding-system-for-write 'utf-8-emacs-unix)
                (create-lockfiles nil))
            (write-region text nil file nil 'no-message))
        (file-error nil)))))

(defun emacs-cc-fileio-1--auto-save-buffer (no-message announce)
  "Auto-save the current buffer if edits have changed it since the last save.
ANNOUNCE non-nil means no earlier buffer was saved in this round."
  (when (and (stringp buffer-auto-save-file-name)
             (not (buffer-base-buffer))
             ;; Modified, and not already auto-saved since then.
             (eq (buffer-modified-p) t)
             (not (equal (buffer-modified-tick) emacs-cc-fileio-2--auto-saved-tick))
             (natnump buffer-saved-size)
             (or (not emacs-cc-fileio-1--auto-save-failure-time)
                 (>= (- (float-time) emacs-cc-fileio-1--auto-save-failure-time) 1200)))
    (if (and buffer-file-name (not no-message)
             (not auto-save-include-big-deletions)
             (> buffer-saved-size 5000)
             (< (* 4 (save-restriction (widen) (buffer-size)))
                (* 3 buffer-saved-size)))
        (progn
          (setq buffer-saved-size -1)
          (let ((message-log-max (and (not noninteractive) message-log-max)))
            (message "Buffer %s has shrunk a lot; auto save disabled in that buffer until next real save"
                     (buffer-name)))
          (sleep-for 1)
          nil)
      (when (and announce (not no-message))
        ;; GNU's log replaces this line with the "done" one.
        (let ((message-log-max nil))
          (message "Auto-saving...")))
      (let ((before (float-time)))
        (condition-case err
            (emacs-cc-fileio-1--write-auto-save)
          (error
           (ding t)
           (display-warning 'auto-save
                            (format "Auto-saving %s: %s" (buffer-name)
                                    (error-message-string err))
                            :error)))
        (set-buffer-auto-saved)
        ;; A save that took over a minute probably timed out on a network.
        (when (> (- (float-time) before) 60)
          (setq emacs-cc-fileio-1--auto-save-failure-time (float-time))))
      t)))

(unless (fboundp 'do-auto-save)
  (defun do-auto-save (&optional no-message current-only)
    "Auto-save all buffers that need it.
This auto-saves all buffers that have auto-saving enabled and
were changed since last auto-saved.
A non-nil NO-MESSAGE argument means do not print any message if successful.
A non-nil CURRENT-ONLY argument means save only current buffer."
    (interactive "")
    (let ((current (current-buffer))
          (old-message nil)
          (saved nil))
      (when (> (minibuffer-depth) 0) (setq no-message t))
      (unless no-message (setq old-message (current-message)))
      (run-hooks 'auto-save-hook)
      (let ((buffers (buffer-list)))
        (emacs-cc-fileio-1--write-list-file buffers)
        ;; Files without a handler first: a handler may be what is broken.
        (dolist (handled '(nil t))
          (dolist (buffer buffers)
            (when (and (buffer-live-p buffer)
                       (or (not current-only) (eq buffer current)))
              (with-current-buffer buffer
                (when (and (stringp buffer-auto-save-file-name)
                           (or handled
                               (not (find-file-name-handler
                                     buffer-auto-save-file-name 'write-region))))
                  (when (emacs-cc-fileio-1--auto-save-buffer
                         no-message (not saved))
                    (setq saved t))))))))
      (setq emacs-cc-fileio-1-last-auto-save num-nonmacro-input-events)
      (when (and saved (not no-message))
        (if old-message
            (progn (sit-for 1) (message "%s" old-message))
          (message "Auto-saving...done"))))
    nil))

(defvar emacs-cc-fileio-1-last-auto-save 0
  "`num-nonmacro-input-events' at the last auto-save.")

(unless (fboundp 'file-acl)
  (defun file-acl (filename)
    "Return ACL entries of file named FILENAME, or nil if it does not exist."
    (and (stringp filename) nil)))

(unless (fboundp 'file-selinux-context)
  (defun file-selinux-context (filename)
    "Return SELinux context of file named FILENAME."
    (unless (stringp filename) (signal 'wrong-type-argument (list 'stringp filename)))
    '(nil nil nil nil)))

(unless (fboundp 'file-system-info)
  (defun file-system-info (filename)
    "Return storage information about the file system FILENAME is on."
    (unless (stringp filename) (signal 'wrong-type-argument (list 'stringp filename)))
    nil))

(unless (fboundp 'make-directory-internal)
  (defvar emacs-cc-fileio--make-directory-primitive
    (symbol-function 'make-directory)
    "Directory-creation leaf before GNU files.el replaces its facade.")
  (defun make-directory-internal (directory)
    "Create a new directory named DIRECTORY through the captured leaf."
    ;; GNU make-directory calls this primitive.  Looking up its public name
    ;; here would recurse back through the newly loaded Lisp facade.
    (funcall emacs-cc-fileio--make-directory-primitive directory)))

(unless (fboundp 'make-temp-file-internal)
  (defun make-temp-file-internal (prefix dir-flag suffix text)
    "Generate a temporary file or directory beginning with PREFIX."
    (unless (stringp prefix) (signal 'wrong-type-argument (list 'stringp prefix)))
    (let* ((base (make-temp-file prefix dir-flag))
           (name (if suffix (concat base suffix) base)))
      (when suffix
        (if dir-flag
            (progn (delete-directory base) (make-directory name))
          (rename-file base name)))
      (when (stringp text)
        (with-temp-buffer (insert text) (write-region (point-min) (point-max) name)))
      name))
  ;; The I/O owner replaces this compatibility fallback when it is loaded.
  ;; Never use this marker for a native/host primitive.
  (put 'make-temp-file-internal 'emacs-cc-fileio-fallback t))

(unless (fboundp 'next-read-file-uses-dialog-p)
  (defun next-read-file-uses-dialog-p ()
    "Return t if a call to `read-file-name' will use a dialog.
fileio.c: only after a mouse or menu invocation (`last-nonmenu-event' nil
or a list), with `use-dialog-box' and `use-file-dialog', on a window system."
    (and (let ((event (and (boundp 'last-nonmenu-event) last-nonmenu-event)))
           (or (null event) (consp event)))
         (bound-and-true-p use-dialog-box)
         (or (not (boundp 'use-file-dialog)) use-file-dialog)
         (display-graphic-p)
         (fboundp 'x-file-dialog)
         t)))

(provide 'emacs-cc-fileio-1)
