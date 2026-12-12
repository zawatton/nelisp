;;; ir-orgff-row.el --- Visit a mixed Org document -*- lexical-binding: t; -*-

(require 'org)

(defun selfgate-orgff-file ()
  (let ((file (make-temp-file "gen" nil ".org")))
    (with-temp-file file
      (dotimes (i 300)
        (insert (format "* TODO Section %03d\n" i)
                "Some text with *emphasis* and a [[https://example.org][link]].\n"
                "- alpha\n- beta\n| name | value |\n| item | 42 |\n"
                "#+begin_src emacs-lisp\n(message \"hello\")\n#+end_src\n\n")))
    file))

(defun selfgate-orgff (n)
  (let ((file (selfgate-orgff-file))
        (enable-local-variables nil)
        (enable-local-eval nil))
    (unwind-protect
        (progn
          (kill-buffer (find-file-noselect file))
          (dotimes (_ n)
            (pcf-ir-request 0)
            (find-file file)
            (pcf-ir-request 1)
            (unless (and (eq major-mode 'org-mode)
                         (= (count-lines (point-min) (point-max)) 3000))
              (error "Incomplete Org visit"))
            (kill-buffer (current-buffer)))
          (princ "IR-ROW-COMPLETE\n"))
      (delete-file file))))
