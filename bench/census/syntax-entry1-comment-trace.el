;;; syntax-entry1-comment-trace.el --- Trace comment command costs -*- lexical-binding: t; -*-

(require 'newcomment)
(require 'bytecomp)

(defvar syntax-census-comment-active nil)
(defvar syntax-census-comment-caller nil)
(defvar syntax-census-comment-timings (make-hash-table :test 'eq))
(defvar syntax-census-comment-copies (make-hash-table :test 'eq))

(defun syntax-census-comment-time (function original &rest args)
  (if (not syntax-census-comment-active)
      (apply original args)
    (let* ((syntax-census-comment-caller function)
           (start (float-time))
           (result (apply original args))
           (seconds (- (float-time) start))
           (previous (gethash function syntax-census-comment-timings '(0 . 0))))
      (puthash function (cons (1+ (car previous)) (+ seconds (cdr previous)))
               syntax-census-comment-timings)
      result)))

(defun syntax-census-comment-substring (original &rest args)
  (let ((result (apply original args)))
    (when (and syntax-census-comment-active (stringp result))
      (let* ((caller syntax-census-comment-caller)
             (previous (gethash caller syntax-census-comment-copies '(0 . 0))))
        (puthash caller (cons (1+ (car previous)) (+ (length result) (cdr previous)))
                 syntax-census-comment-copies)))
    result))

(let ((operation (intern (or (getenv "SYNTAX_CENSUS_COMMENT_CASE")
                             (error "Set SYNTAX_CENSUS_COMMENT_CASE")))))
  (unless (memq operation '(comment-region uncomment-region))
    (error "Unknown comment census workload %s" operation))
  (with-temp-buffer
    (insert-file-contents "vendor/emacs-lisp/subr.el")
    (goto-char (point-min))
    (forward-line 3000)
    (delete-region (point) (point-max))
    (emacs-lisp-mode)
    (when (eq operation 'uncomment-region)
      (comment-region (point-min) (point-max)))
    (dolist (function '(combine-change-calls-1 comment-region-internal
                        comment-normalize-vars comment-quote-nested
                        comment-search-forward comment-forward
                        looking-at re-search-forward
                        current-indentation move-to-column
                        forward-comment skip-syntax-forward skip-syntax-backward
                        emacs-syntax-table--skip-syntaxes
                        parse-partial-sexp emacs-syntax-table--parse-interval
                        syntax-ppss syntax-propertize
                        nelisp-insert emacs-buffer-builtins--change-edit
                        emacs-buffer-builtins--indirect-edit))
      (when (fboundp function)
        (advice-add function :around
                    (apply-partially #'syntax-census-comment-time function))))
    (when (fboundp 'nelisp--gb-substring)
      (advice-add 'nelisp--gb-substring :around #'syntax-census-comment-substring))
    (let* ((step (byte-compile `(lambda () (,operation (point-min) (point-max)))))
           (syntax-census-comment-active t)
           (inhibit-message t)
           (start (float-time)))
      (funcall step)
      (prin1 (list operation (- (float-time) start)
                   (secure-hash 'sha256
                                (encode-coding-string (buffer-string) 'utf-8-unix))))
      (terpri)))
  (maphash (lambda (function stats)
             (prin1 (list 'timing function (car stats) (cdr stats)))
             (terpri))
           syntax-census-comment-timings)
  (maphash (lambda (function stats)
             (prin1 (list 'copy function (car stats) (cdr stats)))
             (terpri))
           syntax-census-comment-copies))
