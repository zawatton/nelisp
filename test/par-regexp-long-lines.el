;;; par-regexp-long-lines.el --- Native search over multibyte lines -*- lexical-binding: t; -*-

(defconst par-long-lines-archive "^\\*+ .*:ARCHIVE:")

(defun par-long-lines-capture (group)
  (let ((capture (match-string-no-properties group)))
    (if (and capture (> (length capture) 100)) (length capture) capture)))

(defun par-long-lines-search (regexp text fold &optional bound)
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((case-fold-search fold)
          (original (and (fboundp 'nlre--string-match-lisp-1)
                         (symbol-function 'nlre--string-match-lisp-1)))
          (fallbacks 0)
          result)
      (unwind-protect
          (progn
            (when original
              (fset 'nlre--string-match-lisp-1
                    (lambda (&rest args)
                      (setq fallbacks (1+ fallbacks))
                      (apply original args))))
            (setq result (re-search-forward regexp bound t))
            (list result (and result (par-long-lines-capture 0))
                  (and result (par-long-lines-capture 1))
                  (zerop fallbacks)))
        (when original (fset 'nlre--string-match-lisp-1 original))))))

(dolist (line '("** aaa :b:" "** 漢字 :b:" "** aaa 漢字" "** 漢字"
                "* 漢字" "** a:b 漢字" "** 漢字:" "**漢字"))
  (prin1 (cons line (par-long-lines-search par-long-lines-archive line nil)))
  (terpri))

(let ((text (concat "** 漢字\n" (make-string 70000 ?日)
                    "\n** 日本 :ARCHIVE: 語 :ARCHIVE: 後\n")))
  (dolist (fold '(nil t))
    (prin1 (par-long-lines-search par-long-lines-archive text fold))
    (terpri)))

(prin1 (par-long-lines-search "^\\(.*\\)終" (concat (make-string 70000 ?日) "終 日本") nil))
;; Keep this row compact while exercising the undo stack on a long line.
(terpri)

(let ((text (concat (make-string 8000 ?日) "\n  :PROPERTIES:\n")))
  (prin1 (par-long-lines-search "^[\t ]*:\\([_[:word:]-]+\\):[\t ]*$" text nil))
  (terpri))

;; The optional whitespace and mandatory colon prove that no wide character
;; can start a drawer, even though its name depends on the syntax table.
(prin1
 (list 'drawer-first-map
       (if (not (fboundp 'nlre--nat-program-cls)) t
         (let ((entry (nlre--nat-program-cls "^[\t ]*:\\([_[:word:]-]+\\):[\t ]*$" t)))
           ;; Header flags are a little-endian word at byte offset 8.
           (and entry (/= (logand (aref (car entry) 9) 1) 0))))))
(terpri)

(let ((text "** 日本 :ARCHIVE: 後\n"))
  (prin1 (par-long-lines-search par-long-lines-archive text nil 10))
  (terpri)
  (prin1 (par-long-lines-search par-long-lines-archive text nil 16))
  (terpri))

(with-temp-buffer
  (insert "** 一行目\n** 日 :ARCHIVE: 中\n" (make-string 5000 ?語))
  (goto-char 3)
  (insert "編")
  (goto-char (point-min))
  (let* ((case-fold-search nil)
         (hit (re-search-forward par-long-lines-archive nil t)))
    (prin1 (list hit (match-beginning 0) (match-string-no-properties 0))))
  (terpri))
