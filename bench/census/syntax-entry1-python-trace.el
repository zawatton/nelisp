;;; Trace Python indentation parse work -*- lexical-binding: t; -*-
(require 'python)
(require 'bytecomp)

;; Run from the checkout root with SYNTAX_CENSUS_FIXTURE set to argparse.py.
;; Load the ordinary runtime first.  Only the trace process replaces the
;; byte-compiled loop with a version that records its current line.

(defvar syntax-census-python-line 0)
(defvar syntax-census-python-target nil)
(defvar syntax-census-python-events nil)
(defvar syntax-census-python-in-ppss nil)
(defvar syntax-census-python-in-propertize nil)
(defvar syntax-ppss-wide)
(defvar syntax-ppss-narrow)
(defvar syntax-ppss-narrow-start)
(defvar syntax-propertize--done)

(defun syntax-census-python-note (name &rest fields)
  (when (eq syntax-census-python-target (current-buffer))
    (push (cons name (cons syntax-census-python-line fields)) syntax-census-python-events)))

(defun syntax-census-python-next-line ()
  (setq syntax-census-python-line (1+ syntax-census-python-line))
  (syntax-census-python-note 'line (point) (- (line-end-position) (point))))

(defun syntax-census-python-mark-loop (form)
  (cond
   ((not (consp form)) form)
   ((equal (car-safe (cdr form)) '(< (point) end))
    (unless (eq (car form) 'while) (error "Unexpected Python line loop"))
    (cons 'while (cons '(< (point) end)
                       (cons '(syntax-census-python-next-line) (cddr form)))))
   (t (cons (syntax-census-python-mark-loop (car form)) (syntax-census-python-mark-loop (cdr form))))))

(let ((form (with-temp-buffer
              (insert-file-contents
               "vendor/emacs-lisp/progmodes/python.el")
              (re-search-forward "^(defun python-indent-region " nil)
              (goto-char (match-beginning 0))
              (read (current-buffer)))))
  (unless (eq (nth 1 form) 'python-indent-region) (error "Missing Python indent loop"))
  (eval (syntax-census-python-mark-loop form) t)
  (fset 'python-indent-region (byte-compile (symbol-function 'python-indent-region))))

(defun syntax-census-python-ppss (original &optional pos)
  (let* ((target (or pos (point)))
         (cell (if (= (point-min) 1)
                   syntax-ppss-wide
                 (and (equal (point-min) syntax-ppss-narrow-start)
                      syntax-ppss-narrow)))
         (near (cdr cell))
         (syntax-census-python-in-ppss t))
    (while (and near (> (caar near) target)) (setq near (cdr near)))
    (syntax-census-python-note 'ppss target (caar cell) (caar near))
    (funcall original pos)))

(defun syntax-census-python-parse (original from to &rest rest)
  (let* ((lo (point-min))
         (result (apply original from to rest)))
    (syntax-census-python-note 'parse from to (point) lo (and (nth 2 rest) t)
                     syntax-census-python-in-ppss syntax-census-python-in-propertize)
    result))

(defun syntax-census-python-interval (original &rest args)
  (let* ((start (aref (nth 7 args) 0))
         (result (apply original args)))
    (syntax-census-python-note 'interval (- (aref result 0) start))
    result))

(defun syntax-census-python-propertize (original pos &rest args)
  (let* ((before syntax-propertize--done)
         (syntax-census-python-in-propertize t)
         (result (apply original pos args)))
    (syntax-census-python-note 'propertize pos before syntax-propertize--done)
    result))

(defun syntax-census-python-flush (original beg &rest args)
  (syntax-census-python-note 'flush beg (caar syntax-ppss-wide)
                   syntax-census-python-in-propertize)
  (apply original beg args))

(defun syntax-census-python-comment (original count)
  (let* ((start (point))
         (lo (point-min))
         (result (funcall original count)))
    (syntax-census-python-note 'comment count start (point) lo)
    result))

(defun syntax-census-python-complex-comment (original pos lo hi)
  (syntax-census-python-note 'complex-comment pos lo hi)
  (funcall original pos lo hi))

(dolist (item '((syntax-ppss . syntax-census-python-ppss)
                (parse-partial-sexp . syntax-census-python-parse)
                (emacs-syntax-table--parse-interval . syntax-census-python-interval)
                (syntax-propertize . syntax-census-python-propertize)
                (syntax-ppss-flush-cache . syntax-census-python-flush)
                (forward-comment . syntax-census-python-comment)
                (emacs-syntax-table--backward-comment-complex . syntax-census-python-complex-comment)))
  (when (fboundp (car item))
    (advice-add (car item) :around (cdr item))))

(defvar nelisp--syntax-comment-spans)
(defvar emacs-syntax-table--comment-before-memo)
(when (bound-and-true-p emacs-syntax-table--comment-before-memo)
  (let ((original emacs-syntax-table--comment-before-memo))
    (setq emacs-syntax-table--comment-before-memo
          (lambda (table text lo hi pos)
            (let* ((before nelisp--syntax-comment-spans)
                   (index (if before (aref before 4) lo))
                   (result (funcall original table text lo hi pos))
                   (after nelisp--syntax-comment-spans))
              (when after
                (syntax-census-python-note 'comment-memo
                                 (- (aref after 4) (if (eq before after) index lo))
                                 (if (eq before after) nil t)))
              result)))))

(with-temp-buffer
  (insert-file-contents
   (or (getenv "SYNTAX_CENSUS_FIXTURE") (error "Set SYNTAX_CENSUS_FIXTURE")))
  (goto-char (point-min))
  (forward-line (string-to-number (or (getenv "SYNTAX_CENSUS_LINES") "1500")))
  (delete-region (point) (point-max))
  (python-mode)
  (let ((syntax-census-python-target (current-buffer))
        (inhibit-message t)
        (step (byte-compile '(lambda () (indent-region (point-min) (point-max))))))
    (funcall step))
  (prin1 (list 'sha256 (secure-hash 'sha256 (encode-coding-string (buffer-string) 'utf-8-unix))))
  (terpri))
(dolist (event (nreverse syntax-census-python-events))
  (prin1 event)
  (terpri))
