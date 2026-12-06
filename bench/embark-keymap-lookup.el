;;; embark-keymap-lookup.el --- Command lookup microbenchmarks -*- lexical-binding: t; -*-

;; Compile with GNU Emacs 31.1 and call embark-keymap-lookup-run after reinit.
;; EMBARK_LOOKUP_N controls repetitions. Timings use an empty-loop control.

(defvar embark-keymap-lookup-inactive nil)
(declare-function emacs-keymap-lookup-key nil (map key &optional default))
(declare-function emacs-keymap-key-binding nil (key &optional default no-remap position))

(defun embark-keymap-lookup-run ()
  (let* ((n (string-to-number (or (getenv "EMBARK_LOOKUP_N") "3000")))
         (gc-cons-threshold most-positive-fixnum)
         (absent [embark-lookup-absent])
         (bound [?a])
         (minor-mode-map-alist
          (make-list 20 (cons 'embark-keymap-lookup-inactive (make-sparse-keymap))))
         (rows (list (cons "key-binding" (lambda () (key-binding bound)))
                     (cons "lookup-key function-key-map"
                           (lambda () (lookup-key function-key-map absent)))
                     (cons "current-active-maps" (lambda () (current-active-maps)))))
         (control (lambda () nil)))
    (when (fboundp 'emacs-keymap-lookup-key)
      (setq rows
            (append rows
                    (list (cons "command-loop function-key-map"
                                (lambda () (emacs-keymap-lookup-key function-key-map absent)))
                          (cons "command-loop key-translation-map"
                                (lambda () (emacs-keymap-lookup-key key-translation-map absent)))
                          (cons "command-loop key-binding"
                                (lambda () (emacs-keymap-key-binding bound)))))))
    (let ((start (float-time)))
      (dotimes (_ n) (funcall control))
      (setq control (- (float-time) start)))
    (dolist (row rows)
      (funcall (cdr row))
      (let ((start (float-time)))
        (dotimes (_ n) (funcall (cdr row)))
        (princ (format "%s\t%.3f\n" (car row)
                       (* 1e6 (/ (- (float-time) start control) n))))))))

;;; embark-keymap-lookup.el ends here
