;;; par-cxman4-set-transient-map.el --- transient keymap parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((old overriding-terminal-local-map))
  (unwind-protect
      (let* ((exit (set-transient-map (make-sparse-keymap)))
             (active (keymapp overriding-terminal-local-map)))
        (funcall exit)
        (let ((edge (set-transient-map nil)))
          (when (functionp edge) (funcall edge))
          (prin1 (list active (null overriding-terminal-local-map)
                       (cxman4-capture-call #'set-transient-map)
                       (cxman4-capture-call #'set-transient-map
                                            (make-sparse-keymap) nil nil nil nil nil)))
          (terpri)))
    (setq overriding-terminal-local-map old)))
