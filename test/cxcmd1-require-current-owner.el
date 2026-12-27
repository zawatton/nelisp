(when (fboundp 'nelisp-ec-match-data)
  (fmakunbound 'message)
  (defun message (&rest args)
    (if (fboundp 'emacs-special-buffers-message)
        (apply #'emacs-special-buffers-message args)
      (if args (apply #'nelisp--write-stderr-line (list (apply #'format args))) nil))))
(defun nelisp--require-preserve-match-data (original &rest args)
  (save-match-data (apply original args)))
(unless (advice-member-p #'nelisp--require-preserve-match-data 'require)
  (advice-add 'require :around #'nelisp--require-preserve-match-data))

(defun write-region (start end filename &optional append visit _lockname mustbenew)
  "Write START..END of the current buffer, or STRING, to FILENAME
(Emacs 31.1 probe).  START nil = whole buffer; START a string = write
it verbatim; both ignore END.  Else START/END are positions (integer
or marker, either order); `wrong-type-argument' if only one is.  A
non-numeric non-nil APPEND writes at the current end of FILENAME; a numeric
APPEND (seek) is not supported below `wrf' (whole-file create/truncate
only) and says so.  VISIT t/string marks the buffer not-modified.
MUSTBENEW non-nil errors if FILENAME exists, `excl' or not -- this
headless runtime cannot answer Emacs's own confirmation prompt."
  (nelisp--check-string filename)
  (when (numberp append)
    (signal 'error
            (list "write-region: a numeric APPEND (seek offset) is not supported by this runtime's file layer"
                  append)))
  (when (and mustbenew (file-exists-p filename))
    (signal 'file-already-exists (list "File exists" filename)))
  (let* ((pos (lambda (v)
                (cond ((integerp v) v)
                      ((nelisp-marker-p v) (nelisp-marker-position v))
                      (t (signal 'wrong-type-argument (list 'integer-or-marker-p v))))))
         (region-bytes
          (cond ((stringp start) start)
                ((null start) (nelisp-buffer-string nelisp--current-buffer))
                (t (let* ((s (funcall pos start)) (e (funcall pos end)))
                     (nelisp-buffer-substring (min s e) (max s e) nelisp--current-buffer)))))
         (selected-coding
          (and (fboundp 'select-safe-coding-system)
               (setq last-coding-system-used
                     (select-safe-coding-system
                      (if (stringp start) start (or start (point-min)))
                      (if (stringp start) nil (or end (point-max)))
                      (and coding-system-for-write (list t coding-system-for-write))
                      nil filename))))
         (coding-cookie-match
          (and selected-coding (not (stringp start))
               (let* ((header-re "\n\\([^\n]*\\)[ \t]*Local Variables:[ \t]*\\([^\n]*\\)\n")
                      (header-start (string-match header-re region-bytes)))
                 (when header-start
                   (let* ((header-end (match-end 0))
                          (prefix (regexp-quote (match-string 1 region-bytes)))
                          (suffix (regexp-quote (match-string 2 region-bytes)))
                          (coding-re
                           (concat prefix "[ \t]*coding[ \t]*:[ \t]*"
                                   "\\([^ \t\n]+\\)[ \t]*" suffix "\n;")))
                     (let ((found (string-match coding-re region-bytes header-end)))
                       (when found
                         (let ((data (match-data)))
                           (set-match-data
                            (list (nth 0 data) (nth 1 data)
                                  (1+ (nth 2 data)) (1+ (nth 3 data)))))
                         found)))))))
         (bytes (if append (string-as-unibyte region-bytes) region-bytes))
         (rc (if append (wrf filename bytes t) (wrf filename bytes)))
         (expected (string-bytes bytes)))
    (when (= rc -32)
      (signal 'file-error (list "Write error" "Broken pipe" filename)))
    (unless (= rc expected)
      (signal 'error
              (list (format "write-region: wrf returned %S (expected %S bytes) path=%s"
                            rc expected filename))))
    (when (and (or (eq visit t) (stringp visit)) nelisp--current-buffer)
      (nelisp-buffer-set-modified nil nelisp--current-buffer)))
  nil)
(defun nelisp--cycle-spacing-preserve-match-data (original &rest args)
  (save-match-data (apply original args)))
(eval-after-load 'simple
  '(unless (advice-member-p #'nelisp--cycle-spacing-preserve-match-data 'cycle-spacing)
     (advice-add 'cycle-spacing :around #'nelisp--cycle-spacing-preserve-match-data)))
(defun nelisp--cua-mode-preserve-match-data (original &rest args)
  (let ((interactivep
         (or (called-interactively-p 'interactive)
             (and (boundp 'emacs-command-loop--called-interactively)
                  (eq emacs-command-loop--called-interactively 'cua-mode))))
        (old-message (and (fboundp 'current-message) (current-message))))
    (prog1 (save-match-data (apply original args))
      (when (and interactivep
                 (or (not (fboundp 'current-message))
                     (equal old-message (current-message))))
        (message "Cua mode %sabled" (if cua-mode "en" "dis"))))))
(eval-after-load 'cua-base
  '(unless (advice-member-p #'nelisp--cua-mode-preserve-match-data 'cua-mode)
     (advice-add 'cua-mode :around #'nelisp--cua-mode-preserve-match-data)))
(defun nelisp--dired-command-empty-match-data (original &rest args)
  (prog1 (save-match-data (apply original args))
    (set-match-data '(0 0))))
(eval-after-load 'dired
  '(dolist (command '(dired dired-from-menubar dired-other-tab))
     (unless (advice-member-p #'nelisp--dired-command-empty-match-data command)
       (advice-add command :around #'nelisp--dired-command-empty-match-data))))
