;;; fmt1-census.el --- Checked format and printing census -*- lexical-binding: t; -*-

(defvar fmt1-sink nil)
(defvar fmt1-template (propertize "x%s" 'face 'bold))
(defvar fmt1-argument (propertize "abc" 'face 'bold))

(defconst fmt1-cases
  '((fmt-s-string (format "%s" a) "alpha" nil nil "alpha")
    (fmt-s-symbol (format "%s" a) alpha nil nil "alpha")
    (fmt-s-number (format "%s" a) -12345 nil nil "-12345")
    (fmt-d (format "%d" a) -12345 nil nil "-12345")
    (fmt-f (format "%5.2f" a) 1.25 nil nil " 1.25")
    (fmt-f-plain (format "%.2f" a) 1.25 nil nil "1.25")
    (fmt-f-decline (format "%+7.2f" a) 1.25 nil nil "  +1.25")
    (fmt-fields (format "%-10s|%5d" a b) "abc" 42 nil "abc       |   42")
    (fmt-S (format "%S" a) (alpha 42) nil nil "(alpha 42)")
    (fmt-S-number (format "%S" a) 42 nil nil "42")
    (fmt-percent (format a) "100%%" nil nil "100%")
    (fmt-c (format "%c" a) 65 nil nil "A")
    (fmt-x (format "%x" a) 255 nil nil "ff")
    (fmt-o (format "%o" a) 511 nil nil "777")
    (fmt-order (format "%2$s:%1$d" a b) 42 "abc" nil "abc:42")
    (fmt-template-props (format fmt1-template a) "abc" nil nil
                        "xabc" ((face bold) (face bold) (face bold) (face bold)))
    (fmt-arg-props (format "x%s" fmt1-argument) nil nil nil
                   "xabc" (nil (face bold) (face bold) (face bold)))
    (fmt-message (format-message "hello %s" a) "abc" nil nil "hello abc")
    (fmt-number (number-to-string a) -12345 nil nil "-12345")
    (fmt-prin-number (prin1-to-string a) -12345 nil nil "-12345")
    (fmt-prin-string (prin1-to-string a) "alpha" nil nil "\"alpha\"")
    (fmt-prin-symbol (prin1-to-string a) alpha nil nil "alpha")
    (fmt-prin-list (prin1-to-string a) (alpha 42 "beta") nil nil
                   "(alpha 42 \"beta\")")
    (fmt-concat (concat a b c) "alpha" "/" "beta" "alpha/beta")
    (fmt-pad (string-pad a b) "alpha" 10 nil "alpha     ")
    (fmt-nop a "alpha" nil nil "alpha"))
  "Each row is (NAME FORM A B C EXPECTED [PROPERTIES]).")

(defun fmt1-loop (row)
  "Compile a caller with FORM directly inside the measured loop."
  (let ((code (byte-compile
               `(lambda (n a b c)
                  (ignore a b c)
                  (dotimes (_ n) (setq fmt1-sink ,(nth 1 row)))))))
    (unless (byte-code-function-p code) (error "Caller was not byte-compiled"))
    code))

(defun fmt1-check (row)
  (let ((expected (nth 5 row)) (properties (nth 6 row)))
    (unless (equal fmt1-sink expected)
      (error "%S expected %S, got %S" (car row) expected fmt1-sink))
    (dotimes (i (length properties))
      (unless (equal (text-properties-at i fmt1-sink) (nth i properties))
        (error "%S has unexpected text properties at %d" (car row) i)))))

(defun fmt1-run (name n &optional time)
  (let* ((row (assq name fmt1-cases))
         (loop (fmt1-loop row))
         (a (nth 2 row)) (b (nth 3 row)) (c (nth 4 row))
         (gc-cons-threshold most-positive-fixnum)
         best)
    (funcall loop 1 a b c)
    (fmt1-check row)
    (dotimes (_ (if time 3 1))
      (let ((start (and time (current-time))))
        (funcall loop n a b c)
        (when time
          (let ((elapsed (float-time (time-subtract (current-time) start))))
            (setq best (if best (min elapsed best) elapsed))))))
    (fmt1-check row)
    (when time
      (princ (format "%s\t%.6f\n" name (/ (* 1000000.0 best) n))))))

(defun fmt1-census ()
  (dolist (row fmt1-cases)
    (fmt1-run (car row) 5000 t)))
