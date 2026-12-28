;;; par-buffer-registry-lookup.el --- Compatibility registry precedence -*- lexical-binding: t; -*-
;; The bridge registry and its saved fallback are specific to standalone.
(if (fboundp 'nelisp-ec-buffer--make-raw)
    (let* ((name " *registry-lookup-test*")
           (record (nelisp-ec-buffer--make-raw :name name))
           (nelisp-ec--buffers (list (cons name record)))
           (emacs-buffer-builtins--native-get-buffer (lambda (x)
              (unless (stringp x) (signal 'wrong-type-argument (list 'stringp x)))
              (list 'fallback x))))
      (prin1 (list (eq (get-buffer name) record)
                   (eq (get-buffer record) record)
                   (get-buffer "missing")
                   ;; GNU signals for nil; the saved native one does too.
                   (condition-case nil (get-buffer nil) (wrong-type-argument nil)))) (terpri)
      (setf (nelisp-ec-buffer-killed-p record) t)
      (prin1 (buffer-live-p (get-buffer record))) (terpri))
  ;; Host API equivalents; standalone's saved fallback is tested above.
  (let ((b (generate-new-buffer " *registry-lookup-test*")))
    (unwind-protect
        (progn
          (prin1 (list (eq (get-buffer (buffer-name b)) b)
                       (eq (get-buffer b) b) '(fallback "missing") nil)) (terpri)
          (kill-buffer b)
          (prin1 (buffer-live-p (get-buffer b))) (terpri))
      (when (buffer-live-p b) (kill-buffer b)))))
