;;; par-sync-process-cwd.el --- Synchronous child directory -*- lexical-binding: t; -*-

(let ((directory (make-temp-file "par sync cwd-" t)))
  (unwind-protect
      (let ((default-directory (file-name-as-directory directory)))
        (prin1 (list 'existing (call-process "/bin/true")))
        (terpri)
        (write-region "child input" nil (expand-file-name "child input" directory)
                      nil 'silent)
        (with-temp-buffer
          (let ((status (call-process "/bin/sh" "child input"
                                      '(t "stderr $") nil "-c"
                                      "cat; printf '%s' error >&2; exit 7")))
            (prin1 (list 'redirection status (buffer-string)
                         (with-temp-buffer
                           (insert-file-contents (expand-file-name "stderr $" directory))
                           (buffer-string))))
            (terpri)))
        (let ((default-directory (expand-file-name "missing/" default-directory)))
          (dolist (entry '(call-process process-file shell-command-to-string))
            (prin1
             (list entry
                   (condition-case err
                       (funcall entry (if (eq entry 'shell-command-to-string)
                                          "true"
                                        "/bin/true"))
                     (file-error
                      (list (car err) (nth 1 err) (nth 2 err)
                            (equal (nth 3 err) default-directory))))))
            (terpri)))
        (let ((default-directory (expand-file-name "child input/" directory)))
          (prin1 (list 'not-a-directory
                       (condition-case err
                           (call-process "/bin/true")
                         (file-error
                          (list (car err) (nth 1 err) (nth 2 err)
                                (equal (nth 3 err) default-directory))))))
          (terpri)))
    (delete-directory directory t)))
