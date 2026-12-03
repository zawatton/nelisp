;;; par-native-call-rebind.el --- Invalidation in a warmed native caller -*- lexical-binding: t; -*-

(require 'regexp-opt)

(defun par-native-call-rebind--replacement (&rest _)
  "replacement")

(defun par-native-call-rebind--advice (&rest _)
  "advised")

(let* ((words '("alpha" "beta"))
       (original (symbol-function 'regexp-opt-group))
       (expected (regexp-opt words)))
  ;; Warm the call site in the same caller that every probe below uses.
  (regexp-opt words)
  (unwind-protect
      (progn
        (fset 'regexp-opt-group #'par-native-call-rebind--replacement)
        (prin1 (regexp-opt words))
        (terpri)
        (defalias 'regexp-opt-group 'par-native-call-rebind--replacement)
        (prin1 (regexp-opt words))
        (terpri)
        (fset 'regexp-opt-group original)
        (regexp-opt words)
        (advice-add 'regexp-opt-group :override #'par-native-call-rebind--advice)
        (prin1 (regexp-opt words))
        (terpri)
        (advice-remove 'regexp-opt-group #'par-native-call-rebind--advice)
        (prin1 (equal (regexp-opt words) expected))
        (terpri))
    (advice-remove 'regexp-opt-group #'par-native-call-rebind--advice)
    (fset 'regexp-opt-group original)))

(defun par-native-call-rebind--capture-frames (&rest _)
  (if (memq 'regexp-opt (mapcar #'cadr (backtrace-frames)))
      "named frame"
    "missing frame"))

(let ((original (symbol-function 'regexp-opt-group))
      (debug-on-error t))
  (unwind-protect
      (progn
        (fset 'regexp-opt-group #'par-native-call-rebind--capture-frames)
        (prin1 (regexp-opt '("alpha" "beta")))
        (terpri))
    (fset 'regexp-opt-group original)))
