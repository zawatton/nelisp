;;; sexp1-census.el --- Checked syntax-motion census  -*- lexical-binding: t; -*-

;; Run in GNU Emacs 31.1 with -Q --batch -l, or load after reinitializing
;; the NeLisp runtime dump. Each time is the best of three bytecode loops.
;; Gate rows can load this file with SELFGATE_ROW set to select one case.

(defvar selfgate-syntax-motion-cases
  '((forward-word (forward-word 1) 1 (t 6) (t 6))
    (backward-word (backward-word 1) 11 (t 7) (t 7))
    (forward-sexp (forward-sexp 1) 12 (nil 25) (nil 25))
    (backward-sexp (backward-sexp 1) 25 (nil 12) (nil 12))
    (scan-lists (scan-lists 12 1 0) 1 (25 1) (25 1))
    (scan-sexps (scan-sexps 12 1) 1 (25 1) (25 1))
    (up-list (up-list 1) 15 (nil 25) (nil 25))
    (skip-syntax-forward (skip-syntax-forward "w") 13 (5 18) (5 18))
    (skip-syntax-backward (skip-syntax-backward "w") 18 (-5 13) (-5 13))
    (skip-chars-forward (skip-chars-forward "a-z") 13 (5 18) (5 18))
    (skip-chars-backward (skip-chars-backward "a-z") 18 (-5 13) (-5 13))
    (forward-comment (forward-comment 1) 26 (t 35) (nil 26))
    (char-syntax (char-syntax ?g) 1 (119 1) (119 1))
    (syntax-after (syntax-after 13) 1 ((2) 1) ((2) 1))
    (syntax-ppss-cached (car (syntax-ppss 15)) 1 (1 15) (1 15))
    (syntax-ppss-uncached
     (let ((syntax-ppss-wide nil)) (car (syntax-ppss 15))) 1 (1 15) (1 15))))

(defconst selfgate-synentry-extra-cases
  '((parse-partial-sexp (car (parse-partial-sexp 12 15)) 1 (1 15) (1 15)))
  "Additional syntax entry points measured by the synentry census.")

(defun selfgate-syntax-motion-propertize (start end)
  (when (and (<= start 13) (< 13 end))
    (put-text-property 13 14 'syntax-table (string-to-syntax "w"))))

(defun selfgate-syntax-motion-run (mode row n &optional census no-properties padding)
  (with-temp-buffer
    (funcall mode)
    (when no-properties
      (setq-local parse-sexp-lookup-properties nil)
      (setq-local syntax-propertize-function nil))
    (insert "alpha-beta (gamma delta) ; remark\n  omega\n")
    (when padding (insert (make-string padding ?\s)))
    (when (and (not no-properties) (eq mode 'emacs-lisp-mode))
      (setq-local parse-sexp-lookup-properties t)
      (setq-local syntax-propertize-function
                  #'selfgate-syntax-motion-propertize)
      (syntax-propertize (point-max)))
    (let* ((case (or (assq row selfgate-syntax-motion-cases)
                     (assq row selfgate-synentry-extra-cases)))
           (position (nth 2 case))
           (expected (nth (if (eq mode 'emacs-lisp-mode) 3 4) case))
           (loop (byte-compile
                  `(lambda (count)
                     (let (value)
                       (dotimes (_ count)
                         (goto-char ,position)
                         (setq value ,(nth 1 case)))
                       (list value (point))))))
           (actual (if (byte-code-function-p loop)
                       (funcall loop 1)
                     (error "Census caller did not byte-compile")))
           best)
      (unless (equal actual expected)
        (error "%s/%s yielded %S, expected %S" mode row actual expected))
      (if census
          (dotimes (_ 3)
            (let* ((start (float-time))
                   (result (funcall loop n))
                   (elapsed (- (float-time) start)))
              (unless (equal result expected)
                (error "%s/%s ended with %S, expected %S" mode row result expected))
              (setq best (if best (min best elapsed) elapsed))))
        (unless (equal (funcall loop (1+ n)) expected)
          (error "%s/%s returned an unexpected final result" mode row)))
      (when census
        (* best (/ 1000000.0 n))))))

(unless (getenv "SELFGATE_ROW")
  (let ((n (string-to-number (or (getenv "SEXP1_ITERATIONS") "1000")))
        (no-properties (equal (getenv "SEXP1_PROPERTIES") "off"))
        (padding (getenv "SEXP1_PADDING")))
    (dolist (case (append selfgate-syntax-motion-cases selfgate-synentry-extra-cases))
      (dolist (mode '(emacs-lisp-mode text-mode))
        (condition-case data
            (princ (format "%s\t%s\t%.3f\n" (car case) mode
                           (selfgate-syntax-motion-run mode (car case) n t
                                                       no-properties
                                                       (and padding
                                                            (string-to-number padding)))))
          (error (princ (format "%s\t%s\t%S\n" (car case) mode data))))))))
