;;; syntax-entry1-probe.el --- Syntax performance census  -*- lexical-binding: t; -*-

;; Set SYNTAX_CENSUS_CASE to stx, sta, lists, sexps, partial, comment,
;; comment-backward, indent, python, trace, python-trace, python-edits-trace
;; parity, lists-long or partial-long. Set SYNTAX_CENSUS_UTF8 for the
;; multibyte variant of either long scanner case. For the
;; repeated rows, SYNTAX_CENSUS_N is the number of byte-compiled steps.
;; Run from the repository root with the baked runtime or GNU Emacs -Q.

(defvar syntax-census-buffer)
(defvar syntax-census-text)
(defvar syntax-census-size)

(defun syntax-census-elisp ()
  (setq syntax-census-buffer (get-buffer-create " *syntax-census*"))
  (with-current-buffer syntax-census-buffer
    (insert-file-contents "vendor/emacs-lisp/subr.el")
    (emacs-lisp-mode)
    (setq syntax-census-text (buffer-string))))

(defun syntax-census-python (blocks)
  (with-temp-buffer
    (dotimes (i blocks)
      (insert (format "def func_%04d(items):\n" i)
              "    \"\"\"Return a summary of items.\n"
              "\n"
              "    Empty sequences produce zero.\n"
              "    \"\"\"\n"
              "    # Sum only positive items.\n"
              "    return sum(item for item in items\n"
              "               if item > 0)\n"
              "\n"
              "\n"))
    (buffer-string)))

(defconst syntax-census-scan-text
  "  ; lead\n (list [alpha beta] \"(string)\"\n       ;; comment\n       (nested value))\n")

(defun syntax-census-scan-buffer ()
  (setq syntax-census-buffer (get-buffer-create " *syntax-census*"))
  (with-current-buffer syntax-census-buffer
    (emacs-lisp-mode)
    (insert syntax-census-scan-text)
    (setq syntax-census-size (point-max))))

(defun syntax-census-long-scan (case-name n)
  (let* ((lists (eq case-name 'lists-long))
         (term (if (getenv "SYNTAX_CENSUS_UTF8")
                   "(λé尾 \"ascii λé尾\" ; αβγ\n foo)\n"
                 "(abc \"long ascii string\" ; mini comment\n def_abc)\n"))
         (step (byte-compile
                (if lists '(lambda (beg) (scan-lists beg 1 0))
                  ;; An unreachable target depth bypasses parse checkpoints.
                  '(lambda (beg end) (parse-partial-sexp beg end -10000)))))
         result)
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(")
      (dotimes (_ 700) (insert term))
      (insert ")")
      (goto-char (/ (point-max) 2))
      ;; Leave the gap inside the fixture.
      (insert "a")
      (delete-char -1)
      (set-buffer-modified-p nil)
      (if lists (funcall step (point-max))
        (funcall step (point-min) (point-min)))
      (let ((start (float-time)))
        (dotimes (_ n)
          (setq result (if lists (funcall step (point-min))
                         (funcall step (point-min) (point-max)))))
        (prin1 (list case-name n (buffer-size) result (- (float-time) start)))
        (terpri)))))

(defun syntax-census-indent (mode text)
  (with-temp-buffer
    (funcall mode)
    (insert text)
    (let ((inhibit-message t))
      (indent-region (point-min) (point-max)))
    (buffer-string)))

(defun syntax-census-bench (case-name n)
  (let ((form
         (pcase case-name
           ('stx '(with-current-buffer syntax-census-buffer
                    (progn (char-syntax (char-after (1+ (% (* i 7919) 300000)))) 0)))
           ('sta '(with-current-buffer syntax-census-buffer
                    (syntax-after (1+ (% (* i 7919) 300000)))))
           ('lists '(with-current-buffer syntax-census-buffer (scan-lists 11 1 0)))
           ('sexps '(with-current-buffer syntax-census-buffer (scan-sexps 11 1)))
           ('partial '(with-current-buffer syntax-census-buffer
                       (parse-partial-sexp 1 syntax-census-size)))
           ('comment '(with-current-buffer syntax-census-buffer
                       (goto-char 1) (forward-comment 1)))
           ('comment-backward '(with-current-buffer syntax-census-buffer
                                (goto-char 10) (forward-comment -1)))
           ('indent '(with-temp-buffer (emacs-lisp-mode)
                       (insert (substring syntax-census-text 0 8000))
                       (indent-region (point-min) (point-max)) 0))
           ('python '(with-temp-buffer (python-mode) (insert syntax-census-text)
                       (indent-region (point-min) (point-max)) 0)))))
    (cond ((memq case-name '(stx sta indent)) (syntax-census-elisp))
          ((eq case-name 'python) (setq syntax-census-text (syntax-census-python 200)))
          (t (syntax-census-scan-buffer)))
    (let* ((inhibit-message t)
           (step (byte-compile `(lambda (i) ,form)))
           (before (float-time)) result)
      (unless (byte-code-function-p step)
        (error "Census step did not compile to bytecode"))
      (dotimes (i n) (setq result (funcall step i)))
      (prin1 (list case-name n result (- (float-time) before)))
      (terpri))))

(defvar syntax-census-counts nil)
(defvar syntax-census-trace-active nil)

(defun syntax-census-record (name original &rest args)
  (if (not syntax-census-trace-active)
      (apply original args)
    (let ((stat (gethash name syntax-census-counts))
          (parse (memq name '(parse-partial-sexp emacs-syntax-table-parse-partial-sexp)))
          (start (and (eq name 'emacs-syntax-table--parse-interval)
                      (aref (nth 7 args) 0))))
      (unless stat
        (setq stat (vector 0 0 0 0 0))
        (puthash name stat syntax-census-counts))
      (aset stat 0 (1+ (aref stat 0)))
      (when (and (or parse (eq name 'emacs-syntax-table--comment-start))
                 (= (car args) (point-min)))
        (aset stat 1 (1+ (aref stat 1))))
      (when (and (eq name 'forward-comment) (< (car args) 0))
        (aset stat 4 (1+ (aref stat 4))))
      (let ((result (apply original args)))
        (when parse
          (let ((distance (max 0 (- (point) (car args)))))
            (aset stat 2 (+ (aref stat 2) distance))
            (aset stat 3 (max (aref stat 3) distance))))
        (when start
          (let ((distance (- (aref result 0) start)))
            (aset stat 2 (+ (aref stat 2) distance))
            (aset stat 3 (max (aref stat 3) distance))))
        result))))

(defun syntax-census-trace (python)
  (if python (require 'python) (syntax-census-elisp))
  (setq syntax-census-counts (make-hash-table :test 'eq))
  (dolist (name '(char-syntax syntax-after syntax-table scan-lists scan-sexps
                  syntax-ppss syntax-propertize parse-partial-sexp
                  lisp-indent-line python-indent-line
                  forward-sexp backward-sexp forward-comment
                  emacs-edit-scan-sexp-forward emacs-edit-scan-sexp-backward
                  emacs-syntax-table-current emacs-syntax-table--entry-at
                  emacs-syntax-table--backward-code
                  emacs-syntax-table--comment-start emacs-syntax-table--comment-end
                  emacs-syntax-table-parse-partial-sexp emacs-syntax-table--parse-interval
                  emacs-char-table-ref nelisp--syntax-class nelisp--syntax-flags-at
                  nelisp--syntax-scan-ascii nelisp-syntax-table-properties-p
                  nelisp--cc03-scan-lists-forward nelisp--cc03-scan-lists-backward
                  nelisp--cc03-scan-sexp nelisp--forward-comment-1))
    (when (fboundp name) (advice-add name :around (apply-partially #'syntax-census-record name))))
  (let ((syntax-census-trace-active t))
    (if python
        (let ((blocks (string-to-number (or (getenv "SYNTAX_CENSUS_N") "4"))))
          (syntax-census-indent
           #'python-mode
           (if (eq python 'edits)
               (with-temp-buffer
                 (dotimes (i blocks)
                   (insert (format "def func_%04d(items):\n" i)
                           "    value = (\n  1 + 2\n    )\n    return value\n\n"))
                 (buffer-string))
             (syntax-census-python blocks))))
      (syntax-census-indent #'emacs-lisp-mode (substring syntax-census-text 0 8000))))
  (princ "function calls from-min total-parse-distance max-parse-distance backward-comments\n")
  (maphash (lambda (name counts) (prin1 (cons name (append counts nil))) (terpri))
           syntax-census-counts))

(defun syntax-census-parity ()
  (syntax-census-elisp)
  (with-current-buffer syntax-census-buffer
    (let ((seen (make-hash-table :test 'eql))
          (compiled (byte-compile '(lambda (ch) (char-syntax ch)))))
      (dotimes (i 20000)
        (let* ((pos (1+ (% (* i 7919) 300000)))
               (ch (char-after pos)))
          (unless (gethash ch seen)
            (puthash ch t seen)
            (prin1 (list i pos ch (char-syntax ch) (funcall compiled ch)
                         (syntax-after pos)))
            (terpri))))))
  (let ((file (getenv "SYNTAX_CENSUS_OUTPUT"))
        (python (getenv "SYNTAX_CENSUS_PYTHON")))
    (when file
      (with-temp-file file
        (insert (if python
                    (syntax-census-indent #'python-mode (syntax-census-python 200))
                  (syntax-census-indent #'emacs-lisp-mode
                                        (substring syntax-census-text 0 8000))))))))

(defun syntax-census-run ()
  (let ((case-name (intern (getenv "SYNTAX_CENSUS_CASE"))))
    (pcase case-name
      ('trace (syntax-census-trace nil))
      ('python-trace (syntax-census-trace t))
      ('python-edits-trace (syntax-census-trace 'edits))
      ('parity (syntax-census-parity))
      ((or 'lists-long 'partial-long)
       (syntax-census-long-scan case-name (string-to-number (getenv "SYNTAX_CENSUS_N"))))
      (_ (syntax-census-bench case-name (string-to-number (getenv "SYNTAX_CENSUS_N")))))))
