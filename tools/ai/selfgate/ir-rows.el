;;; ir-rows.el --- public Ir rows for the lane self-gate  -*- lexical-binding: t; -*-

;; Each row is a function `selfgate-ROW' taking an iteration count N.
;; lane-selfgate.sh runs every row twice under callgrind, with N = 0 and
;; N = the row's count, and reports (Ir(N) - Ir(0)) / N as Ir per call.
;; The environment variables SELFGATE_ROW and SELFGATE_N select the row.
;; Rows must not depend on the user's files or configuration, or on the
;; environment: the file row uses the fixed system directory /usr, so its
;; cost does not change with TMPDIR or the checkout path.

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
  (dotimes (_ n) (setq selfgate-sink (file-attributes selfgate-dir))))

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

(defvar selfgate-apply-function (symbol-function '+))
(defvar selfgate-apply-arguments '(1 2))

(defun selfgate-ac (n)
  "Call the symbol alias for the Lisp buffer-size provider from bytecode."
  (let ((loop (byte-compile
               '(lambda (count)
                  (while (> count 0)
                    (setq selfgate-sink (buffer-size) count (1- count)))))))
    (funcall loop 2)
    (funcall loop n)))

(defun selfgate-ap (n)
  "Spread a run-time argument list to the variadic addition subr."
  (let ((loop (byte-compile
               '(lambda (count)
                  (while (> count 0)
                    (setq selfgate-sink
                          (apply selfgate-apply-function selfgate-apply-arguments)
                          count (1- count)))))))
    (funcall loop 2)
    (funcall loop n)))

(defun selfgate-cb (n)
  "Read the current buffer through the bytecode opcode."
  (let ((loop (byte-compile
               '(lambda (count)
                  (while (> count 0)
                    (setq selfgate-sink (current-buffer) count (1- count)))))))
    (funcall loop 2)
    (funcall loop n)))

(defvar nelisp--fx-table)
(defvar selfgate-fx-countdown-key (list 'selfgate-fx-countdown))

(defun selfgate-fx (n)
  "Call a prepared function between writes to a separate FX countdown."
  (eval '(defun selfgate-fx-callee (arg) (identity arg)) t)
  (nelisp--fx-register 'selfgate-fx-callee)
  (let ((loop (byte-compile
               '(lambda (count)
                  (while (> count 0)
                    (puthash selfgate-fx-countdown-key 63 nelisp--fx-table)
                    (setq selfgate-sink (selfgate-fx-callee count)
                          count (1- count)))))))
    (funcall loop 2)
    (funcall loop n)))

(defun selfgate-run ()
  "Run the row named by SELFGATE_ROW for SELFGATE_N iterations."
  (setq gc-cons-threshold most-positive-fixnum)
  (funcall (intern (concat "selfgate-" (getenv "SELFGATE_ROW")))
           (string-to-number (getenv "SELFGATE_N"))))

(provide 'ir-rows)
;;; ir-rows.el ends here
