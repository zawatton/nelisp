;;; gnu-run.el --- Run an application program in GNU Emacs -*- lexical-binding: t; -*-

;; Usage: emacs -Q --batch -l gnu-run.el -- PROGRAM [ARGUMENT...]
;; Evaluates the start form inside PROGRAM, so that GNU Emacs reads the same
;; embedded files with the same Lisp code.  Its output is the specification.

;; `load-path' will hold only the directories of the application.  These
;; libraries are in the heap image of the program, but not in GNU Emacs.
(mapc #'require '(cl-lib cl-macs cl-seq cl-extra gv pcase macroexp subr-x))

(let* ((words (if (equal (car command-line-args-left) "--") (cdr command-line-args-left)
                command-line-args-left))
       (program (expand-file-name (car words)))
       (size (file-attribute-size (file-attributes program)))
       (footer (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally program nil (- size 64) size)
                 (buffer-string)))
       (word (lambda (index)
               (let ((value 0))
                 (dotimes (byte 8 value)
                   (setq value (+ value (ash (aref footer (+ (* 8 index) byte)) (* 8 byte))))))))
       (start (funcall word 4)))
  (unless (and (string-prefix-p "NLAPPEX1" footer) (= (funcall word 1) size))
    (error "No application in %s" program))
  (setq command-line-args-left nil
        command-line-args (cons program (cdr words)))
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents program nil start (+ start (funcall word 5))))
    (goto-char (point-min))
    (let (form)
      (while (setq form (ignore-errors (read (current-buffer))))
        (when (eq (car form) 'nelisp-application-start) (setcar (cdr form) program))
        (eval form t)))))
