;;; par-buffer-base-and-line-motion.el --- buffer-base-buffer and line motion around indirect buffers -*- lexical-binding: t; -*-
;; geo170 (2026-12-02) gave `buffer-base-buffer' a fast path while no indirect buffer exists, and
;; replaced the advice on the line-motion primitives with fixed-arity wrappers.  These rows check the
;; answers before and after the first indirect buffer, the argument checks, and the line-motion return
;; values and interactive specs.  GNU 31.1 is the spec; expected output in the .gnu file.
(defun pbl-row (name form)
  (princ (format "%-34s %S\n" name (condition-case e (funcall form) (error (list 'ERR (car e)))))))
(pbl-row "base of plain buffer" (lambda () (with-temp-buffer (buffer-base-buffer))))
(pbl-row "base with non-buffer arg" (lambda () (buffer-base-buffer "x")))
(pbl-row "line motion returns"
         (lambda () (with-temp-buffer
                      (insert "ab\ncd\nef")
                      (goto-char 5)
                      (list (line-beginning-position) (line-end-position) (line-beginning-position 2)
                            (line-end-position 0) (progn (beginning-of-line) (point))
                            (progn (end-of-line) (point)) (forward-line 1) (point)
                            (forward-line 5) (point) (forward-line -9) (point)))))
(pbl-row "interactive specs"
         (lambda () (list (interactive-form 'beginning-of-line) (interactive-form 'end-of-line)
                          (commandp 'beginning-of-line) (commandp 'forward-line))))
(pbl-row "indirect buffer base"
         (lambda () (let* ((base (generate-new-buffer "pbl-base"))
                           (ind (make-indirect-buffer base "pbl-ind")))
                      (prog1 (list (eq (buffer-base-buffer ind) base) (buffer-base-buffer base)
                                   (with-current-buffer ind (eq (buffer-base-buffer) base))
                                   (with-current-buffer ind (insert "x\ny") (forward-line -1)))
                        (kill-buffer ind) (kill-buffer base)))))
(pbl-row "plain buffer after an indirect" (lambda () (with-temp-buffer (buffer-base-buffer))))
