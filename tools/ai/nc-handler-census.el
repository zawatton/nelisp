;;; nc-handler-census.el --- Count handler-bearing Lisp definitions -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; emacs -Q --batch -l tools/ai/nc-handler-census.el -f nc-handler-census-batch
;; Or pass explicit source files after -f nc-handler-census-batch.

(require 'cl-lib)
(require 'macroexp)
(require 'cl-generic)

(defconst nc-handler-census--definitions
  '(defun cl-defun defsubst cl-defmethod define-inline))

(defconst nc-handler-census--operators
  '(condition-case unwind-protect catch handler-bind))

(defun nc-handler-census--handler-p (expanded)
  (and (consp expanded)
       (let ((head (car expanded)))
         (cond
          ((memq head nc-handler-census--operators) t)
          ((eq head 'quote) nil)
          ((consp head) (or (nc-handler-census--handler-p head)
                            (cl-some #'nc-handler-census--handler-p (cdr expanded))))
          (t (cl-some #'nc-handler-census--handler-p (cdr expanded)))))))

(defun nc-handler-census--library-source (name)
  (let* ((loaded-path (or (locate-library name) (error "Library unavailable: %s" name)))
         (plain (replace-regexp-in-string "\\.elc?\\(?:\\.gz\\)?\\'" ".el" loaded-path)))
    (cond ((file-readable-p plain) plain)
          ((file-readable-p (concat plain ".gz")) (concat plain ".gz"))
          (t (error "Source unavailable: %s" loaded-path)))))

(defun nc-handler-census--file (file)
  (let ((total 0) (affected 0) (failed 0))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let ((lexical-binding
             (looking-at-p ".*-\\*-.*lexical-binding:[ 	]*t\\_>")))
        (condition-case nil
            (while t
              (let ((form (read (current-buffer))))
                (when (memq (car-safe form) nc-handler-census--definitions)
                  (cl-incf total)
                  (condition-case failure
                      (when (nc-handler-census--handler-p (macroexpand-all form))
                        (cl-incf affected))
                    (error (cl-incf failed)
                           (message "%s: %s: %s" file (cadr form)
                                    (error-message-string failure)))))))
          (end-of-file nil))))
    (princ (format "%s\t%d\t%d\t%d\n" (file-name-nondirectory file)
                   affected total failed))))

(defun nc-handler-census-batch ()
  "Print counts for the given source files or the standard census corpus."
  (let* ((libraries '(subr-x seq ring rx cl-seq org transient cl-lib))
         (files (or command-line-args-left
                    (mapcar (lambda (library)
                              (nc-handler-census--library-source (symbol-name library)))
                            libraries))))
    (setq command-line-args-left nil)
    (dolist (library libraries) (require library))
    (princ "file\thandler-bearing\tdefinitions\texpansion-errors\n")
    (mapc #'nc-handler-census--file files)))

(provide 'nc-handler-census)
;;; nc-handler-census.el ends here
