;;; ir-rows.el --- public Ir rows for the lane self-gate  -*- lexical-binding: t; -*-

;; Each row is a function `selfgate-ROW' taking an iteration count N.
;; lane-selfgate.sh runs every row twice under callgrind, with N = 0 and
;; N = the row's count, and reports (Ir(N) - Ir(0)) / N as Ir per call.
;; The environment variables SELFGATE_ROW and SELFGATE_N select the row.
;; Rows must not depend on the user's files or configuration, or on the
;; environment: the file row uses the fixed system directory /usr, so its
;; cost does not change with TMPDIR.  The file row also binds its own
;; default-directory so the checkout path is never scanned for handlers.

(defvar selfgate-sink nil)
(defvar selfgate-path "/usr/share/foo/bar.el")
(defvar selfgate-alist (let (r) (dotimes (i 300) (push (cons i i) r)) r))
(defvar selfgate-dir "/usr")

(defun selfgate-vp (n)
  "vectorp on a vector."
  (let ((v (vector 1 2)) r) (dotimes (_ n) (setq r (vectorp v))) (setq selfgate-sink r)))

(defun selfgate-hp (n)
  "hash-table-p on a hash table."
  (let ((h (make-hash-table)) r) (dotimes (_ n) (setq r (hash-table-p h))) (setq selfgate-sink r)))

(defun selfgate-sm (n)
  "Literal string-match on a short string."
  (dotimes (_ n) (setq selfgate-sink (string-match "bar" selfgate-path))))

(defun selfgate-mapc (n)
  "mapc #'car over a 300-element alist."
  (dotimes (_ n) (setq selfgate-sink (mapc #'car selfgate-alist))))

(defun selfgate-la (n)
  "search-backward for an Org heading over a 400 KB buffer."
  (with-temp-buffer
    (insert (make-string 400000 ?a) "\n* h\n")
    (goto-char (point-max))
    (dotimes (_ n)
      (setq selfgate-sink (search-backward "\n* " nil t))
      (goto-char (point-max)))))

(defun selfgate-fa (n)
  "file-attributes of an existing directory."
  (let ((default-directory "/usr/"))
    (dotimes (_ n) (setq selfgate-sink (file-attributes selfgate-dir)))))

(defun selfgate-dv (n)
  "define-key with a vector key into a sparse keymap."
  (let ((m (make-sparse-keymap)) (k (kbd "C-c a")))
    (dotimes (_ n) (define-key m k 'ignore))))

;; Gate-hole rows (mechanism 4, 2026-12-06): regressions that were found
;; outside the gate.  special-let was +46% against the 2026-10-25 build, and
;; evaluation of pre-read forms went from 1.61 to 1.86 s, with no row
;; catching either.

(defvar selfgate-special 0)

(defun selfgate-sl (n)
  "let of a special variable, read inside the body."
  (dotimes (i n)
    (let ((selfgate-special i))
      (setq selfgate-sink selfgate-special))))

(defvar selfgate-forms
  (car (read-from-string
        "((defvar selfgate-pe-v 1)
          (defun selfgate-pe-f (x) (if (> x 0) (* x 2) (- x)))
          (let ((a 1) (b 2)) (setq selfgate-sink (+ a b)))
          (when (selfgate-pe-f 3) (setq selfgate-sink (list 1 2 3)))
          (dolist (y '(1 2 3)) (setq selfgate-sink y))
          (condition-case nil (car 1) (error nil))
          (let* ((s \"abc\") (n (length s))) (setq selfgate-sink (concat s (number-to-string n))))
          (setq selfgate-sink (mapcar (lambda (z) (1+ z)) '(1 2 3)))
          (cond ((eq selfgate-sink 'x) 1) (t 2))
          (unless nil (setq selfgate-sink (assq 'b '((a . 1) (b . 2))))))"))
  "Pre-read top-level forms: plain eval of forms already read, as a source
load evaluates them.")

(defun selfgate-pe (n)
  "eval each pre-read form, lexically, N times."
  (dotimes (_ n)
    (dolist (f selfgate-forms) (eval f t))))

;; Face-heavy package load (gate hole found 2026-12-06: face-mutator advice
;; added 0.68% Ir to a ddskk source load and no row saw it).
(defvar selfgate-face-counter 0)
(defun selfgate-df (n)
  "Define a fresh face and set two attributes on it, N times."
  (dotimes (_ n)
    (let ((f (intern (format "selfgate-face-%d" (setq selfgate-face-counter (1+ selfgate-face-counter))))))
      (custom-declare-face f '((t :weight bold)) "Self-gate face." :group 'faces)
      (set-face-attribute f nil :foreground "red")
      (set-face-attribute f nil :underline t))))
(defun selfgate-syntax-buffer (count)
  "Populate the current Emacs Lisp buffer with COUNT generated defuns."
  (dotimes (i count)
    (insert (format "(defun selfgate-f%03d (x)\n  ;; Sample comment.\n  (if x (list x \"text\") nil))\n" i)))
  (emacs-lisp-mode))

(defun selfgate-bs (n)
  "Move backward one sexp from the end of a 100-defun buffer."
  (with-temp-buffer
    (selfgate-syntax-buffer 100)
    (let ((parse-sexp-lookup-properties t))
      (dotimes (_ n)
        (goto-char (point-max))
        (backward-sexp)))))

(defun selfgate-pp (n)
  "Parse a generated 8 KB Emacs Lisp buffer."
  (with-temp-buffer
    (selfgate-syntax-buffer 108)
    (dotimes (_ n)
      (setq selfgate-sink (parse-partial-sexp (point-min) (point-max))))))

(defun selfgate-fs (n)
  "Walk a generated 8 KB Emacs Lisp buffer one forward sexp at a time."
  (with-temp-buffer
    (selfgate-syntax-buffer 108)
    (dotimes (_ n)
      (goto-char (point-min))
      (dotimes (_ 108) (forward-sexp)))))

(defun selfgate-fl (n)
  "Fontify a generated 8 KB Emacs Lisp buffer from scratch."
  (with-temp-buffer
    (dotimes (i 8)
      (insert (format "(defun selfgate-fontify-%d (x)\n  ;; Sample comment.\n  (list \"text\"\n" i))
      (dotimes (_ 53)
        (insert "   (1+ (min x 9))\n"))
      (insert "   ))\n"))
    (emacs-lisp-mode)
    (dotimes (_ n)
      (setq font-lock-fontified nil)
      (syntax-ppss-flush-cache (point-min))
      (font-lock-ensure))))

(defun selfgate-jp (n)
  "Parse a JSON array of 2,000 small objects."
  (let ((text (concat "[" (mapconcat #'identity
                                    (make-list 2000 "{\"id\":42,\"name\":\"a small object\"}")
                                    ",") "]")))
    (dotimes (_ n)
      (setq selfgate-sink (json-parse-string text)))))

(defun selfgate-json-serialize (n)
  "Serialize a vector of 2,000 two-key alists."
  (let ((objects (vconcat
                  (mapcar (lambda (i) (list (cons 'id i)
                                           (cons 'name "a small object")))
                          (number-sequence 1 2000)))))
    (dotimes (_ n)
      (setq selfgate-sink (json-serialize objects)))))

(defun selfgate-indent-line (n lines mode indent header body statement trailer column)
  "Indent the penultimate line of a generated LINES-line buffer N times."
  (with-temp-buffer
    (insert header)
    (dotimes (_ (- lines 3))
      (insert body))
    (let ((target (point)))
      (insert statement "\n" trailer "\n")
      (funcall mode)
      (setq indent-tabs-mode nil)
      (dotimes (i n)
        (goto-char target)
        (when (> i 0)
          (delete-horizontal-space))
        (funcall indent)
        (unless (= (current-indentation) column)
          (error "Unexpected indentation in %s" mode))))))

(defun selfgate-py (n &optional lines)
  "Indent one Python statement in a generated 140-line buffer."
  (require 'python)
  (let ((python-indent-guess-indent-offset nil))
    (selfgate-indent-line n (or lines 140) #'python-mode #'python-indent-line
                          "def sample():\n" "    value = call(1)  # sample\n"
                          "return value" "# end" 4)))

(defun selfgate-js (n &optional lines)
  "Indent one JavaScript statement in a generated 140-line buffer."
  (require 'js)
  (selfgate-indent-line n (or lines 140) #'js-mode #'js-indent-line
                        "function sample() {\n" "    value = call(1); // sample\n"
                        "return value;" "}" 4))

(defun selfgate-cc (n &optional lines)
  "Indent one C statement in a generated 140-line buffer."
  (require 'cc-mode)
  (let ((c-default-style "gnu"))
    (selfgate-indent-line n (or lines 140) #'c-mode #'c-indent-line
                          "int sample(void) {\n" "  value = call(1); /* sample */\n"
                          "return value;" "}" 2)))

(defun selfgate-sk (n)
  "Load the six generated Japanese UTF-8 sources N times (source-load row).
The fixture comes from gen-sk-fixture.py; lane-selfgate.sh generates it and
names its directory in SELFGATE_SKDIR.  It stands in for loading an input
method package from source: coding cookie detection, multibyte reading,
defcustom and defun evaluation."
  (let ((dir (getenv "SELFGATE_SKDIR")))
    (dotimes (_ n)
      (dotimes (i 6)
        (load (expand-file-name (format "sgsk%d.el" i) dir) nil t t)))))

(defun selfgate-run ()
  "Run the row named by SELFGATE_ROW for SELFGATE_N iterations."
  (setq gc-cons-threshold most-positive-fixnum)
  (funcall (intern (concat "selfgate-" (getenv "SELFGATE_ROW")))
           (string-to-number (getenv "SELFGATE_N"))))

(provide 'ir-rows)
;;; ir-rows.el ends here
