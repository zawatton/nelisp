;;; tof-diff-dump.el --- dump type-of and predicate answers for every object reachable from the obarray -*- lexical-binding: t; -*-
;; Run the same file on the old and the new build and diff the outputs.
;; Env: TOF_OUT (output file), TOF_GC (gc-cons-threshold, optional).
;; When `nelisp--type-of-reference' exists, type-of is also compared to it in-process
;; and any difference is written to the output as a DIFF line.
(let ((gc (getenv "TOF-GC"))) (ignore gc))
(when (getenv "TOF_GC") (setq gc-cons-threshold (string-to-number (getenv "TOF_GC"))))
(defvar tof-preds
  (delq nil (mapcar (lambda (s) (and (fboundp s) s))
                    '(recordp hash-table-p char-table-p byte-code-function-p
                      nelisp--closure-p nelisp--lisp-primitive-p
                      nelisp--native-sub-char-table-p nelisp--native-hash-table-p
                      subrp functionp stringp symbolp consp vectorp bufferp))))
(defvar tof-out (let ((f (getenv "TOF_OUT"))) (if f f "/dev/stdout")))
(defvar tof-lines nil)
(defvar tof-count 0)
(defun tof-answer (path x)
  (let ((ty (condition-case e (type-of x) (error (list 'err e))))
        (bits (mapconcat (lambda (p) (condition-case _ (if (funcall p x) "1" "0") (error "E")))
                         tof-preds "")))
    (setq tof-count (1+ tof-count))
    (push (format "%s|%S|%s" path ty bits) tof-lines)
    (when (fboundp 'nelisp--type-of-reference)
      (let ((ref (condition-case e (nelisp--type-of-reference x) (error (list 'err e)))))
        (unless (equal ref ty) (push (format "DIFF %s|%S|%S" path ty ref) tof-lines))))))
(defun tof-walk (path x depth)
  (tof-answer path x)
  (when (< depth 2)
    (cond
     ((consp x)
      (let ((i 0) (cur x))
        (while (and (consp cur) (< i 40))
          (tof-walk (format "%s/c%d" path i) (car cur) (1+ depth))
          (setq cur (cdr cur) i (1+ i)))
        (when (and cur (not (consp cur))) (tof-walk (format "%s/tail" path) cur (1+ depth)))))
     ((or (vectorp x) (recordp x))
      (let ((n (min (if (recordp x) (let ((l 0)) (while (condition-case nil (progn (aref x l) t) (error nil)) (setq l (1+ l))) l) (length x)) 40)))
        (dotimes (i n) (tof-walk (format "%s/v%d" path i) (aref x i) (1+ depth))))))))
(let (syms)
  (mapatoms (lambda (s) (push s syms)))
  (setq syms (sort syms (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
  (dolist (s syms)
    (let ((n (symbol-name s)))
      (when (boundp s) (condition-case nil (tof-walk (concat n ":val") (symbol-value s) 0) (error nil)))
      (when (fboundp s) (condition-case nil (tof-walk (concat n ":fn") (symbol-function s) 0) (error nil)))
      (condition-case nil (tof-walk (concat n ":plist") (symbol-plist s) 0) (error nil)))))
(with-temp-file tof-out
  (dolist (l (nreverse tof-lines)) (insert l "\n"))
  (insert (format "COUNT %d\n" tof-count)))
