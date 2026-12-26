;;; repl.el --- the read-eval-print loop of the demo page -*- lexical-binding: t; -*-
;; Each input line is a list (SOURCE BUFFER-TEXT).  SOURCE is evaluated in
;; the editor buffer, so that it can change it.  The answer is the printed
;; value and then the buffer, between control characters the page splits at.

(defvar demo-buffer (get-buffer-create "*scratch*"))

(defun demo-eval (source)
  "Evaluate every form of SOURCE; return the printed last value."
  (let ((start 0) value)
    (while (not (string-match-p "\\`[ \t\n\r]*\\(;.*\n?[ \t\n\r]*\\)*\\'" (substring source start)))
      (let ((form (read-from-string source start)))
        (setq value (eval (car form) t)
              start (cdr form))))
    (let ((print-length 200) (print-level 20) (print-circle t))
      (prin1-to-string value))))

(defun demo-loop ()
  (while t
    (let* ((message (read (nelisp--stdin-read-line)))
           (source (nth 0 message))
           (text (nth 1 message))
           answer)
      (with-current-buffer demo-buffer
        (unless (equal text (buffer-string))
          (erase-buffer)
          (insert text))
        (setq answer (condition-case err (demo-eval source)
                       (error (concat "error: " (error-message-string err)))
                       (quit "quit"))))
      (princ (concat (string 1) "R" answer (string 1) "B"
                     (with-current-buffer demo-buffer (buffer-string))
                     (string 1) "E\n")))))

;; A browser fixes the stack of a worker: keep GNU's depth, so that deep
;; recursion signals `excessive-lisp-nesting' before the stack ends.
(setq max-lisp-eval-depth 1600)

(with-current-buffer demo-buffer (emacs-lisp-mode))
(princ (concat (string 1) "Y\n"))
(demo-loop)
