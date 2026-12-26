;;; par-langs2-files-time.el --- seconds per file and operation -*- lexical-binding: t; -*-
;; Not a comparison row (no .gnu).  Run it in GNU and in the runtime and compare.
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)
(require 'imenu)
(require 'newcomment)

(defmacro pl2-time (&rest body)
  `(let ((start (float-time)))
     (condition-case err (let ((inhibit-message t)) ,@body)
       (error (pl2-say "ERROR %S" err)))
     (- (float-time) start)))

(dolist (name pl2-files)
  (let (visit font indent index sexp)
    (setq visit
          (pl2-time
           (pl2-with-file name
             (setq font (pl2-time (font-lock-mode 1) (font-lock-ensure)))
             (setq index (pl2-time (ignore-errors (funcall imenu-create-index-function))))
             (setq sexp (pl2-time (goto-char (point-min))
                                  (ignore-errors
                                    (while (not (eobp)) (forward-sexp 1)))))
             (setq indent (pl2-time (indent-region (point-min) (point-max)))))))
    (pl2-say "%-12s visit %.3f font %.3f imenu %.3f sexp %.3f indent %.3f"
             name (- visit (or font 0) (or index 0) (or sexp 0) (or indent 0))
             (or font 0) (or index 0) (or sexp 0) (or indent 0))))
