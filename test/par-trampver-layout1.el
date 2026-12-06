;;; par-trampver-layout1.el --- process destinations and path walk parity -*- lexical-binding: t; -*-

(defun par-trampver-layout1--row (name &rest values)
  (prin1 (cons name values))
  (terpri))

(defun par-trampver-layout1--handler (operation &rest _arguments)
  (pcase operation
    ('file-exists-p t)
    ('expand-file-name "/trampver-handler:expanded")
    ('file-name-directory "/trampver-handler:directory/")
    ('directory-file-name "/trampver-handler:directory")))

(let* ((root (file-name-as-directory (make-temp-file "trampver-par-" t)))
       (default-directory root)
       (nested (expand-file-name "a/b/c/" root))
       (stderr (expand-file-name "stderr" root))
       (shell "/bin/sh")
       (command "printf out; printf err >&2; exit 7"))
  (unwind-protect
      (progn
        (make-directory nested t)
        (with-temp-file (expand-file-name "marker" root) (insert "present"))
        (par-trampver-layout1--row 'exit (call-process "true")
                                 (call-process shell nil nil nil "-c" "exit 7"))
        (with-temp-buffer
          (let ((status (call-process shell nil t nil "-c" command)))
            (par-trampver-layout1--row 'stdout status (buffer-string))))
        (with-temp-buffer
          (let* ((status (call-process shell nil (list t stderr) nil "-c" command))
                 (stdout (buffer-string)))
            (erase-buffer)
            (insert-file-contents stderr)
            (par-trampver-layout1--row 'stderr status stdout (buffer-string))))
        (with-temp-buffer
          (let ((status (call-process shell nil '(t nil) nil "-c"
                                      "printf err >&2 && printf out")))
            (par-trampver-layout1--row 'discard-stderr status (buffer-string))))
        (let ((process-environment
               (append '("TRAMPVER_PAR_UNSET" "TRAMPVER_PAR_UNSET=wrong"
                         "TRAMPVER_PAR_SET=first" "TRAMPVER_PAR_SET=second")
                       process-environment)))
          (with-temp-buffer
            (let ((status (call-process shell nil t nil "-c"
                                        "printf '%s:%s' \"${TRAMPVER_PAR_UNSET-none}\" \"$TRAMPVER_PAR_SET\"")))
              (par-trampver-layout1--row 'capture-environment status (buffer-string)))))
        (with-temp-buffer
          (par-trampver-layout1--row 'discard
                                   (call-process shell nil nil nil "-c" command)
                                   (call-process shell nil 0 nil "-c" command)
                                   (buffer-string)))
        (let ((trigger (expand-file-name "trigger" root))
              (done (expand-file-name "done" root)))
          (call-process shell nil 0 nil "-c"
                        "for i in 1 2 3 4 5 6 7 8 9 10; do
                           if test -f \"$1\"; then : > \"$2\"; exit; fi
                           sleep 0.05
                         done"
                        "trampver-async" trigger done)
          (with-temp-file trigger)
          (let ((deadline (+ (float-time) 5)))
            (while (and (not (file-exists-p done)) (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (par-trampver-layout1--row 'discard-asynchronously (file-exists-p done)))
        (with-temp-buffer
          (let* ((coding-system-for-read 'no-conversion)
                 (status (call-process "head" nil t nil "-c" "131072" "/dev/zero")))
            (par-trampver-layout1--row 'larger-than-pipe status (buffer-size))))
        (par-trampver-layout1--row
         'missing-program
         (condition-case err (call-process "trampver-nonexistent-command")
           (file-missing (car err))))
        (par-trampver-layout1--row
         'lines (process-lines shell "-c" "printf 'one\ntwo\n'")
         (condition-case err (process-lines shell "-c" "exit 7")
           (error (car err))))
        (with-temp-buffer
          (let* ((process (make-process :name "trampver-par"
                                        :buffer (current-buffer)
                                        :command (list shell "-c" "pwd; exit 7")
                                        :connection-type 'pipe :sentinel #'ignore))
                 (deadline (+ (float-time) 5)))
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output process 0.02))
            (accept-process-output process 0.02)
            (par-trampver-layout1--row
             'make-process (process-exit-status process)
             (equal (buffer-string) (concat (directory-file-name root) "\n")))
            (delete-process process)))
        (let* ((entry (copy-sequence "TRAMPVER_PAR_ENV=first"))
               (process-environment (cons entry process-environment)))
          (dotimes (_ 2)
            (let (output events)
              (with-temp-buffer
                (let ((process
                       (make-process
                        :name "trampver-filter" :connection-type 'pipe
                        :command (list shell "-c"
                                       "read ready; printf %s \"$TRAMPVER_PAR_ENV\"; printf error >&2; exit 7")
                        :stderr (current-buffer)
                        :filter (lambda (_process text) (setq output (concat output text)))
                        :sentinel (lambda (_process event) (push event events))))
                      (deadline (+ (float-time) 5)))
                  (unwind-protect
                      (progn
                        (process-send-string process "ready\n")
                        (while (and (or (null events) (= (buffer-size) 0))
                                    (< (float-time) deadline))
                          (accept-process-output nil 0.02))
                        (par-trampver-layout1--row
                         'make-process-filter output
                         (string-prefix-p "error" (buffer-string))
                         (equal events '("exited abnormally with code 7\n"))
                         (process-exit-status process)))
                    (delete-process process)))))
            (aset entry (1- (length entry)) ?!)))
        (par-trampver-layout1--row
         'make-process-missing
         (condition-case err
             (make-process :name "trampver-missing"
                           :command '("trampver-nonexistent-command")
                           :connection-type 'pipe)
           (file-missing (car err))))
        (let* ((absolute-root (expand-file-name root))
               (found (locate-dominating-file nested "marker"))
               (matched (locate-dominating-file
                         nested (lambda (dir)
                                  (equal (expand-file-name dir) absolute-root)))))
          (par-trampver-layout1--row
           'dominating (and found (equal (expand-file-name found) absolute-root))
           (locate-dominating-file nested "trampver-nonexistent-marker")
           (and matched (equal (expand-file-name matched) absolute-root))))
        (par-trampver-layout1--row
         'file-exists-p (file-exists-p (concat root "marker"))
         (file-exists-p (concat root "missing"))
         (file-exists-p (concat nested "../marker")))
        (par-trampver-layout1--row
         'expand-file-name (equal (concat nested ".git")
                                  (expand-file-name ".git" nested))
         (equal (concat root "a/b/next") (expand-file-name ".././next" nested)))
        (par-trampver-layout1--row
         'file-name-directory (file-name-directory "/a/b/leaf")
         (file-name-directory "leaf")
         (condition-case err (file-name-directory 3)
           (wrong-type-argument (car err))))
        (par-trampver-layout1--row
         'directory-file-name (directory-file-name "/a/b/")
         (directory-file-name "/") (directory-file-name "//")
         (condition-case err (directory-file-name 3)
           (wrong-type-argument (car err)))))
    (delete-directory root t)))

(let ((file-name-handler-alist '(("\\`/trampver-handler:" . par-trampver-layout1--handler)))
      (path "/trampver-handler:fixture"))
  (par-trampver-layout1--row
   'file-handlers (file-exists-p path)
   (expand-file-name path)
   (file-name-directory path)
   (directory-file-name path)))

;; A Tramp completion-style handler can match before the path has a colon.
(let ((file-name-handler-alist
       '(("\\(?:\\`/\\)\\(trampver-completion\\)\\'" . par-trampver-layout1--handler))))
  (par-trampver-layout1--row
   'completion-handler (expand-file-name "/trampver-completion")))
