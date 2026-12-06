;;; trampver-r58.el --- Subprocess and VC timing rows -*- lexical-binding: t; -*-

(defun trampver-r58--async (command &optional retain)
  (let (done)
    (let ((p (make-process :name "wait-profile" :connection-type 'pipe
                           :command command
                           :sentinel (lambda (_ event) (setq done event))))
          (deadline (+ (float-time) 3)))
      (unwind-protect
          (progn
            (while (and (not done) (< (float-time) deadline))
              (accept-process-output p .05))
            (unless (and done (= 0 (process-exit-status p))) (error "Child failed"))
            p)
        (unless retain (delete-process p))))))

(defun trampver-r58--visit (file vc-enabled)
  (let ((vc-handled-backends (and vc-enabled vc-handled-backends))
        (auto-mode-alist '(("." . fundamental-mode)))
        (enable-local-variables nil))
    (find-file-noselect file)))

(let* ((row (intern (getenv "R58_ROW")))
       (count (string-to-number (or (getenv "R58_COUNT") "30")))
       (repo (file-name-as-directory (getenv "R58_PUBLIC_REPO")))
       (file (expand-file-name "index.html" repo))
       dead)
  (pcase row
    ((or 'call-true 'call-current 'call-buffer 'call-sleep 'process-lines)
     (unless (getenv "R58_COLD") (call-process "/bin/true")))
    ('accept-dead
     (dotimes (_ 150) (push (trampver-r58--async '("/bin/true") t) dead)))
    ('vc-git-state
     (require 'vc-git)
     (let ((default-directory repo))
       (unless (eq (vc-git-state file) 'up-to-date)
         (error "Fixture isn't clean"))))
    ((or 'find-file-vc 'find-file-no-vc)
     (kill-buffer (trampver-r58--visit (expand-file-name "README.md" repo)
                                       (eq row 'find-file-vc)))
     (setq count 1)))
  (let ((start (float-time)))
    (dotimes (_ count)
      (pcase row
        ('call-true (call-process "/bin/true"))
        ('call-sleep (call-process "/bin/sleep" nil nil nil "0.01"))
        ('call-current (call-process "/bin/true" nil t))
        ('call-buffer (with-temp-buffer (call-process "/bin/true" nil (current-buffer))))
        ('accept-dead (accept-process-output nil 0))
        ('make-pipe (trampver-r58--async '("/bin/true")))
        ('make-sleep (trampver-r58--async '("/bin/sleep" "0.01")))
        ('process-lines (process-lines "git" "--version"))
        ('vc-git-state (let ((default-directory repo)) (vc-git-state file)))
        ('repository-branch (emacs-repository-get-branch repo))
        ((or 'find-file-vc 'find-file-no-vc)
         (trampver-r58--visit file (eq row 'find-file-vc)))))
    (princ (format "%s %.4f\n" row (* 1000 (/ (- (float-time) start) count)))))
  (mapc #'delete-process dead))
