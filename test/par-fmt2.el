;;; par-fmt2.el --- Mixed format field parity -*- lexical-binding: t; -*-

(defun par-fmt2-observe (label function)
  (let ((result (let ((text-quoting-style 'curve))
                  (condition-case condition
                      (funcall function)
                    (error (list (car condition) (error-message-string condition)))))))
    (prin1 (cons label
                 (if (stringp result)
                     (list (substring-no-properties result)
                           (multibyte-string-p result)
                           (let (properties)
                             (dotimes (i (length result))
                               (push (text-properties-at i result) properties))
                             (nreverse properties)))
                   result)))
    (terpri)))

;; Exercise every combination of the four flags both with and without
;; precision, preceded by an ordinary field and followed by a literal %.
(dolist (field '(("d" 17) ("s" "abc") ("S" (a 1)) ("c" 65)
                 ("x" 171) ("o" 63) ("f" 1.25) ("g" 1.25) ("e" 1.25)))
  (dotimes (mask 16)
    (let ((flags (concat (if (/= (logand mask 1) 0) "0" "")
                         (if (/= (logand mask 2) 0) "-" "")
                         (if (/= (logand mask 4) 0) "+" "")
                         (if (/= (logand mask 8) 0) " " ""))))
      (dolist (precision '("" ".2"))
        (let ((spec (concat flags "8" precision (car field))))
          (par-fmt2-observe spec
                            (lambda () (format (concat "%d|%" spec "%%|%s")
                                               3 (cadr field) "end"))))))))

(par-fmt2-observe 'changing
                  (lambda ()
                    (mapcar (lambda (i) (format "%d-%s-%05d" i "abc" i))
                            '(0 1 -1 99 -990 100000))))
(par-fmt2-observe 'many
                  (lambda () (format "%02d%%/%s/%05d/%010i/%d/%04d"
                                     2 "x" -1 2 4 -12345)))
(par-fmt2-observe 'fixnum-min
                  (lambda () (format "%s:%025d" "min" most-negative-fixnum)))
(par-fmt2-observe 'wide (lambda () (length (format "%s:%0256d" "x" 1))))
(par-fmt2-observe 'left-flag (lambda () (format "a%-12dZ" 1)))
(par-fmt2-observe 'columns
                  (lambda () (format "漢:%6.4s|%-5c|%05d%%" "字文z" ?漢 4)))
(par-fmt2-observe 'buffer-width
                  (lambda ()
                    (mapcar (lambda (width)
                              (with-temp-buffer
                                (setq-local tab-width width)
                                (format "%d:%8s:%05d" 1 "\t" 2)))
                            '(2 4))))
(par-fmt2-observe 'argument-properties
                  (lambda () (format "%d:%-5s:%05d" 1 (propertize "abc" 'face 'bold) 2)))
(par-fmt2-observe 'template-properties
                  (lambda () (format (propertize "%d:%s:%05d" 'face 'bold) 1 "abc" 2)))
(par-fmt2-observe 'multibyte-extra
                  (lambda () (format "%d-%s-%05d" 1 "abc" 2 "漢")))
(par-fmt2-observe 'raw-string
                  (lambda () (string-to-list (format "%d-%s-%05d" 1 (unibyte-string 255) 2))))
(par-fmt2-observe 'missing (lambda () (format "%d-%s-%05d" 1 "abc")))
(par-fmt2-observe 'wrong-type (lambda () (format "%d-%s-%05d" 1 "abc" 'bad)))
(par-fmt2-observe 'float-argument (lambda () (format "%d-%s-%05d" 1 "abc" -2.5)))
(par-fmt2-observe 'incomplete (lambda () (format "%d-%s-%05" 1 "abc" 2)))
(par-fmt2-observe 'unknown (lambda () (format "%d-%s-%05q" 1 "abc" 2)))
(par-fmt2-observe 'invalid-width (lambda () (format "x%02-5d" 1)))
(par-fmt2-observe 'width-suffix (lambda () (format "%05d-tail" 1)))
(par-fmt2-observe 'width-other-flag (lambda () (format "x%+5d" 1)))
(par-fmt2-observe 'width-below-digit (lambda () (format "x%0/d" 1)))
(par-fmt2-observe 'width-above-digit (lambda () (format "x%0:d" 1)))
(par-fmt2-observe 'order (lambda () (format "%3$05d-%2$s-%1$d" 1 "abc" 2)))

(defun par-fmt2-call (x)
  (format "%d-%s-%05d" x "abc" x))

(defun par-fmt2-around (original &rest arguments)
  (concat "[" (apply original arguments) "]"))

(par-fmt2-observe 'advice
                  (lambda ()
                    (let ((byte (byte-compile (symbol-function 'par-fmt2-call))))
                      (unwind-protect
                          (progn
                            (advice-add 'format :around #'par-fmt2-around)
                            (list (par-fmt2-call 4) (funcall byte 4)))
                        (advice-remove 'format #'par-fmt2-around)))))
(par-fmt2-observe 'redefinition
                  (lambda ()
                    (let ((byte (byte-compile (symbol-function 'par-fmt2-call)))
                          (original (symbol-function 'format)))
                      (unwind-protect
                          (progn
                            (fset 'format (lambda (&rest _) "redefined"))
                            (list (par-fmt2-call 4) (funcall byte 4)))
                        (fset 'format original)))))
(par-fmt2-observe 'state
                  (lambda ()
                    (with-temp-buffer
                      (insert "abc")
                      (goto-char 2)
                      (string-match "b" "abc")
                      (list (par-fmt2-call 4) (point) (match-data t)))))
