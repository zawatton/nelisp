;;; word-forms-identity.el --- Compare sources before and after a rewrite -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Commentary:
;; emacs --batch -Q -L lisp -l tools/value-layout/word-forms-identity.el REV FILE...
;; Read every form of FILE at git REV and in the working tree, lower the
;; value-word forms on both sides, and require `equal' trees.  This proves in
;; seconds that a rewrite changed only the spelling of the published layout.
;;; Code:
(require 'nelisp-value-layout)

(defun nelisp-value-layout-identity--lower (x)
  "Lower X everywhere, also below quotes: sources are data here."
  (if (not (consp x)) x
    (let (out (tail x))
      (while (consp tail)
        (push (nelisp-value-layout-identity--lower (car tail)) out)
        (setq tail (cdr tail)))
      (let ((form (nconc (nreverse out) tail)))
        (if (memq (car form) nelisp-value-layout-forms)
            (nelisp-value-layout--lower-form form)
          form)))))

(defun nelisp-value-layout-identity--forms ()
  "Return the lowered forms of the current buffer."
  (goto-char (point-min))
  (let (forms (eof (list nil)) form)
    (while (not (eq eof (setq form (condition-case nil (read (current-buffer))
                                     (end-of-file eof)))))
      (push (nelisp-value-layout-identity--lower form) forms))
    (nreverse forms)))

(let ((rev (pop command-line-args-left)) (checked 0) (bad 0)
      (max-lisp-eval-depth 100000) (coding-system-for-read 'utf-8-unix))
  (unless command-line-args-left (error "Usage: REV FILE..."))
  (while command-line-args-left
    (let* ((file (pop command-line-args-left))
           (old (with-temp-buffer
                  (unless (eq 0 (call-process "git" nil t nil "show" (concat rev ":" file)))
                    (error "No %s at %s" file rev))
                  (nelisp-value-layout-identity--forms)))
           (new (with-temp-buffer
                  (insert-file-contents file)
                  (nelisp-value-layout-identity--forms))))
      (unless (= (length old) (length new))
        (princ (format "%s: %d forms became %d\n" file (length old) (length new)))
        (setq bad (1+ bad)))
      (while (and old new)
        (setq checked (1+ checked))
        (unless (equal (car old) (car new))
          (setq bad (1+ bad))
          (princ (format "%s: %S differs\n" file (car-safe (cdr-safe (car old))))))
        (setq old (cdr old) new (cdr new)))))
  (princ (format "VALUE-WORD-IDENTITY checked=%d different=%d %s\n"
                 checked bad (if (= bad 0) "PASS" "FAIL")))
  (kill-emacs (if (= bad 0) 0 1)))
;;; word-forms-identity.el ends here
