;;; par-native-comp-async-capability.el --- Async worker admission -*- lexical-binding: t; -*-

(require 'comp-run)

(let* ((root (make-temp-file "par-async-capability-" t))
       (process-environment (copy-sequence process-environment))
       (user-emacs-directory (file-name-as-directory root))
       (native-comp-eln-load-path (list (expand-file-name "eln-cache" root)))
       (native-comp-async-report-warnings-errors t)
       (local (fboundp 'nelisp--native-subr-create))
       (spawned 0)
       (observe (lambda (&rest _) (setq spawned (1+ spawned))))
       files)
  (unwind-protect
      (progn
        (setenv "HOME" root)
        (when local (advice-add 'nelisp-comp-async--start :before observe))
        (dotimes (i 39)
          (let ((file (expand-file-name (format "ordinary-%d.el" i) root)))
            (with-temp-file file
              (insert (format ";;; -*- lexical-binding: t -*-\n(defvar ordinary-%d 1)\n(defun ordinary-f-%d (x) (if x (list x) nil))\n" i i)))
            (push file files)))
        (let ((result (native--compile-async files nil 'late (unless local (lambda (_) nil)))))
          (when local
            ;; Retry before pumping the event loop. The fallback is immediate.
            (native--compile-async files nil 'late)
            (sleep-for 0.06)
            (unless (and (zerop spawned) (null comp-files-queue)
                         (native-comp-available-p) (not (get-buffer "*Warnings*"))
                         (cl-every (lambda (file) (gethash file comp-no-native-file-h)) files)
                         (with-current-buffer comp-async-buffer-name
                           (= 39 (count-lines (point-min) (point-max)))))
              (error "Rejected units were queued, retried, or warned about"))
            (let ((bad (expand-file-name "syntax.el" root)) warning)
              (with-temp-file bad (insert ")\n"))
              (cl-letf (((symbol-function 'display-warning)
                         (lambda (type message &optional level &rest _)
                           (setq warning (list type message (or level :warning))))))
                (native--compile-async bad nil 'late))
              (unless (and (eq (car warning) 'native-compiler)
                           (eq (nth 2 warning) :warning)
                           (string-search "Error:" (cadr warning))
                           (null comp-files-queue))
                (error "Malformed source lost its compiler warning"))))
          (prin1 result)
          (terpri)))
    (when local (advice-remove 'nelisp-comp-async--start observe))
    (delete-directory root t)))
