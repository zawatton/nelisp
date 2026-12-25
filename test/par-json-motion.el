;;; -*- lexical-binding: t; -*-
(require 'json)

(defun par-json-motion-row (name value)
  (princ (format "%-26s %S\n" name value)))

(with-temp-buffer
  (insert "x {\"a\":[{\"b\":\"\\u00e9\\ud83d\\ude00\"},-1.25e+2,4E-1,false,null],\"c\":true} y")
  (narrow-to-region 3 (- (point-max) 2))
  (goto-char (point-min))
  (let ((json-array-type 'vector)
        (json-object-type 'alist)
        (json-key-type 'symbol)
        (json-false 'false-value)
        (json-null 'null-value))
    (par-json-motion-row "nested, escapes, exponent" (json-read))
    (par-json-motion-row "at narrowed end" (list (eobp) (char-after) (following-char)))))

(dolist (object-type '(alist plist hash-table))
  (dolist (key-type '(string symbol keyword))
    (let* ((json-array-type 'list)
           (json-object-type object-type)
           (json-key-type key-type)
           (json-false nil)
           (json-null :null)
           (value (json-read-from-string "{\"key\":[false,null]}")))
      (par-json-motion-row
       (format "%s %s" object-type key-type)
       (if (hash-table-p value)
           (let (entries)
             (maphash (lambda (key item) (push (cons key item) entries)) value)
             entries)
         value)))))

(par-json-motion-row "literal and escaped text"
                     (let ((result (json-read-from-string
                                    "[\"日本語😀\",\"\\u65e5\\u672c\\u8a9e\\ud83d\\ude00\",\"\\\"\\\\\\t\\n\"]")))
                       (list (aref result 0) (aref result 1)
                             (string-to-list (aref result 2)))))

(dolist (test '(("invalid Unicode escape" . "\"\\u12xz\"")
                ("unknown escape" . "\"\\q\"")
                ("literal control character" . "\"a\nb\"")
                ("unterminated string" . "\"a")
                ("missing colon" . "{\"a\" 1}")
                ("missing comma" . "{\"a\":1 \"b\":2}")
                ("invalid nested value" . "{\"a\":[1,truX]}")))
  (par-json-motion-row (car test)
                       (condition-case e (json-read-from-string (cdr test))
                         (error e))))

;; Exercise both the function cell and GNU 31.1's BconcatN with one operand.
(dolist (concat-list (list (symbol-function 'concat)
                           (make-byte-code 257 (unibyte-string 137 176 1 135) [] 2)))
  (dolist (chars '((0 65 127) (65 128) (65 . 66) (65 nil) (65 -1)))
    (par-json-motion-row
     "concat character list"
     (condition-case e
         (let ((string (funcall concat-list chars)))
           (list (string-to-list string) (multibyte-string-p string)))
       (error e))))
  (dolist (length '(128 129))
    (let ((string (funcall concat-list (make-list length ?x))))
      (par-json-motion-row "concat list length"
                           (list (length string) (multibyte-string-p string))))))

;; The compiled lambda executes Bforward_char even when its argument is nil.
(let ((step (make-byte-code 257 (unibyte-string 137 117 135) [] 2)))
  (with-temp-buffer
    (insert "aé😀z")
    (goto-char 3)
    (insert "β")
    (narrow-to-region 2 5)
    (goto-char (point-min))
    (par-json-motion-row "before gap" (list (point) (following-char)))
    (funcall step nil)
    (par-json-motion-row "at gap" (list (point) (char-after)))
    (funcall step 1)
    (par-json-motion-row "across gap" (list (point) (following-char)))
    (par-json-motion-row "clamp forward"
                         (list (condition-case e (funcall step 5)
                                 (end-of-buffer e))
                               (point) (following-char) (char-after 5)))
    (backward-char)
    (par-json-motion-row "back over multibyte" (list (point) (char-after)))
    (par-json-motion-row "clamp backward"
                         (list (condition-case e (backward-char 5)
                                 (beginning-of-buffer e))
                               (point) (char-after 1)))
    (par-json-motion-row "huge forward"
                         (list (condition-case e (funcall step most-positive-fixnum)
                                 (error (car e)))
                               (point)))
    (par-json-motion-row "huge backward"
                         (list (condition-case e (backward-char most-negative-fixnum)
                                 (error (car e)))
                               (point)))
    (par-json-motion-row "invalid motion argument"
                         (list (condition-case e (forward-char 1.5)
                                 (wrong-type-argument e))
                               (condition-case e (funcall step 1.5)
                                 (wrong-type-argument e))))))

;; GNU 31.1 byte compiler output for (lambda (set limit) (skip-chars-forward set limit))
;; and (lambda (pos) (list (char-after pos) (following-char))).
(let ((skip (make-byte-code 514 (unibyte-string 1 1 119 135) [] 4))
      (peek (make-byte-code 257 (unibyte-string 137 102 103 68 135) [] 3)))
  (with-temp-buffer
    (insert "x \t é \nz")
    (goto-char 4)
    (insert " ")
    (narrow-to-region 2 9)
    (goto-char (point-min))
    (par-json-motion-row "skip across gap"
                         (list (funcall skip " \t\n" nil) (point) (funcall peek nil)))
    (goto-char (point-min))
    (par-json-motion-row "skip with limit"
                         (list (funcall skip " \t\n" 4) (point) (funcall peek 6)))
    (goto-char (point-min))
    (par-json-motion-row "skip with marker"
                         (list (funcall skip " \t\n" (copy-marker 4)) (point)))
    (goto-char (point-min))
    (par-json-motion-row "skip nonliteral set"
                         (list (funcall skip "^é" nil) (point)))
    (par-json-motion-row "skip multibyte set"
                         (list (funcall skip "é" nil) (point)))
    (par-json-motion-row "skip to narrowed end"
                         (list (funcall skip " \t\n" nil) (point) (funcall peek nil)))))

(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert (unibyte-string 127 32 9 255 32))
  (goto-char (point-min))
  (let ((skip (make-byte-code 514 (unibyte-string 1 1 119 135) [] 4)))
    (par-json-motion-row "skip unibyte ASCII"
                         (list (funcall skip (unibyte-string 127 32 9) nil)
                               (point) (following-char)))))

;; Calibrate against the bytecode call boundary, using the best of three
;; 100,000-call runs to allow for scheduling pauses. The 0.5 us ceilings
;; are regression guards for the two bytecode paths, independent of JSON.
(with-temp-buffer
  (let* ((iterations 100000)
         (forward (make-byte-code
                   257 (unibyte-string 192 137 2 87 133 14 0 193 117 136 84 130 1 0 135)
                   [0 1] 4))
         (skip (make-byte-code
                257 (unibyte-string 192 137 2 87 133 15 0 193 194 119 136 84 130 1 0 135)
                [0 " \t\n" nil] 4)))
    (insert (make-string iterations ?x))
    (dolist (probe (list (cons "bytecode motion cost" forward)
                         (cons "bytecode skip cost" skip)))
      (let ((best 5.0))
        (dotimes (_ 3)
          (goto-char (point-min))
          (let ((start (float-time)))
            (funcall (cdr probe) iterations)
            (setq best (min best (- (float-time) start)))))
        (par-json-motion-row (car probe) (< best 0.05))))))
