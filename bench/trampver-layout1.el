;;; trampver-layout1.el --- batch timing rows for runtime paths and subprocesses -*- lexical-binding: t; -*-

(defvar trampver-layout1--library (locate-library "tramp"))
(defvar trampver-layout1--directory (file-name-directory trampver-layout1--library))
(defvar trampver-layout1--root
  (or (locate-dominating-file trampver-layout1--library ".git") source-directory))

(defun trampver-layout1--async ()
  (let ((process (make-process :name "trampver-layout1" :command '("true")
                               :connection-type 'pipe :sentinel #'ignore)))
    (while (process-live-p process)
      (accept-process-output process 0.01))
    (delete-process process)))

(defvar trampver-layout1--rows
  '((control . (ignore))
    (locate-library . (locate-library "tramp"))
    (locate-dominating-file . (locate-dominating-file trampver-layout1--library ".git"))
    (dominating-missing . (locate-dominating-file trampver-layout1--library
                                                 "trampver-layout1-no-such-file"))
    (repository-branch . (ignore-errors (emacs-repository-get-branch trampver-layout1--root)))
    (repository-version . (ignore-errors (emacs-repository-get-version trampver-layout1--root)))
    (call-true . (call-process "true"))
    (call-git . (call-process "git" nil t nil "--version"))
    (process-lines . (process-lines "git" "--version"))
    (make-process . (trampver-layout1--async))
    (file-exists-p . (file-exists-p trampver-layout1--library))
    (expand-file-name . (expand-file-name ".git" trampver-layout1--directory))
    (file-name-directory . (file-name-directory trampver-layout1--library))
    (directory-file-name . (directory-file-name trampver-layout1--directory))
    (trampver . (load (or (getenv "TRAMPVER_ELC") (locate-library "trampver"))
                      nil 'nomessage t))))

(let* ((selection (getenv "TRAMPVER_ROW"))
       (count (string-to-number (or (getenv "TRAMPVER_COUNT") "20"))))
  (dolist (row trampver-layout1--rows)
    (when (or (not selection) (equal selection (symbol-name (car row))))
      (let ((form (cdr row)))
        (unless (eq (car row) 'trampver) (eval form))
        (let ((start (float-time)))
          (dotimes (_ count) (eval form))
          (princ (format "%s %.4f\n" (car row) (/ (* 1000 (- (float-time) start)) count))))))))
