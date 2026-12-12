;;; par-process-vc-sentinel.el --- VC callback registration -*- lexical-binding: t; -*-

(require 'vc-dir)

(defun par-process-vc-sentinel--git (&rest arguments)
  (with-temp-buffer
    (unless (eql 0 (apply #'call-process "git" nil t nil arguments))
      (error "git %S failed: %s" arguments (buffer-string)))))

(let* ((root (make-temp-file "par-process-vc-" t))
       (default-directory (file-name-as-directory root))
       (debug-on-error t)
       (completed 0)
       buffer)
  (unwind-protect
      (progn
        (par-process-vc-sentinel--git "init" "-q")
        (dotimes (index 300)
          (write-region "original\n" nil (format "tracked-%d" index) nil 'silent))
        (par-process-vc-sentinel--git "add" ".")
        (par-process-vc-sentinel--git
         "-c" "user.name=NeLisp Test" "-c" "user.email=fixture@example.invalid"
         "-c" "commit.gpgsign=false" "commit" "-qm" "fixture")
        (write-region "edited\n" nil "tracked-0" nil 'silent)
        (dotimes (iteration 20)
          (save-window-excursion
            (vc-dir default-directory)
            (setq buffer (current-buffer))
            (let ((deadline (+ (float-time) 3)))
              (while (and (vc-dir-busy) (< (float-time) deadline))
                (accept-process-output nil 0.1))
              (goto-char (point-min))
              (unless (and (not (vc-dir-busy))
                           (re-search-forward "^[ \t]*edited[ \t]+tracked-0$" nil t))
                (error "VC directory status incomplete at iteration %d" iteration)))
            (kill-buffer buffer)
            (setq buffer nil)
            (setq completed (1+ completed))))
        (prin1 (list completed))
        (terpri))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (ignore-errors (vc-dir-kill-dir-status-process))
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buffer))))
    (delete-directory root t)))
