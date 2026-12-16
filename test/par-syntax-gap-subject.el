;;; par-syntax-gap-subject.el --- Live gap syntax scanning -*- lexical-binding: t; -*-
(setq print-escape-newlines t)

(defun par-syntax-gap-state (state)
  (list (nth 0 state) (nth 3 state) (nth 4 state) (nth 5 state)
        (nth 7 state) (nth 8 state) (nth 9 state)))

(defun par-syntax-gap-ne-lisp-p ()
  ;; The host marker is independent of the providers under test, so a missing
  ;; NeLisp function cannot silently turn these checks into GNU skips.
  (or (boundp 'nelisp--current-buffer)
      (boundp 'nelisp--runtime-version)))

;; Move the gap through every character boundary, on both sides of
;; multibyte characters. Exercise continuations and both scan directions.
(dolist (uni '(nil t))
  (with-temp-buffer
    (when uni (set-buffer-multibyte nil))
    (emacs-lisp-mode)
    (insert (if uni "(ab \"c;d\") ;ef\n xy" "(αb \"語;😀\") ;é𝄞\n xy"))
    (let (all)
      (dotimes (gap (buffer-size))
        (goto-char (1+ gap)) (insert "x") (delete-char -1)
        (let ((mid 8) (hi (point-max)) part)
          (setq part (parse-partial-sexp 1 mid))
          (push (list (par-syntax-gap-state (parse-partial-sexp 1 hi))
                      (par-syntax-gap-state (parse-partial-sexp mid hi nil nil part))
                      (scan-sexps 1 1)
                      (scan-sexps 11 -1)
                      (progn (goto-char hi) (skip-syntax-backward "w_") (point))
                      (progn (goto-char 2) (skip-syntax-forward "w_") (point))
                      (progn (goto-char 17) (forward-comment -1) (point))) all)))
      (prin1 (list 'all-gap-boundaries uni (nreverse all))) (terpri))))

(with-temp-buffer
  (emacs-lisp-mode)
  (setq-local syntax-propertize-function nil)
  (insert "語 xx XzzY yy 😀")
  (put-text-property 6 7 'syntax-table (string-to-syntax "<"))
  (put-text-property 9 10 'syntax-table (string-to-syntax ">"))
  (narrow-to-region 3 13)
  (let ((parse-sexp-lookup-properties t))
    (prin1 (list 'narrow-properties
                 (par-syntax-gap-state (parse-partial-sexp 3 10))
                 (progn (goto-char 6) (skip-syntax-forward "<w") (point))
                 (progn (goto-char 10) (forward-comment -1) (point))))
    (terpri)))

;; Small syntax subjects materialize once per text tick so regexp readers can
;; reuse the memo. Large buffers keep the direct/live path and do not force a
;; whole-buffer copy.
(with-temp-buffer
  (insert (make-string 22000 ?x))
  (let ((buffer (current-buffer)))
    (when (par-syntax-gap-ne-lisp-p)
      (unless (and (nelisp-buffer-p buffer)
                   (fboundp 'nelisp--syntax-buffer-subject))
        (error "NeLisp small-subject providers are missing"))
      (let* ((first (nelisp--syntax-buffer-subject buffer))
             (memo (aref buffer 15))
             (again (nelisp--syntax-buffer-subject buffer)))
        (unless (and (consp memo) (= (car memo) (aref buffer 11))
                     (eq first (cdr memo)) (eq first again))
          (error "Small syntax subject did not reuse its tick memo"))
        (goto-char 1) (insert "!")
        (let ((next (nelisp--syntax-buffer-subject buffer)))
          (unless (and (not (eq first next))
                       (consp (aref buffer 15))
                       (= (car (aref buffer 15)) (aref buffer 11)))
            (error "Small syntax subject did not refresh its tick memo"))))))
  (prin1 '(small-subject-cache once-per-tick)) (terpri))

(with-temp-buffer
  (insert (make-string 33000 ?x))
  (let ((buffer (current-buffer)))
    (when (par-syntax-gap-ne-lisp-p)
      (unless (and (nelisp-buffer-p buffer)
                   (fboundp 'nelisp--syntax-buffer-subject))
        (error "NeLisp large-subject providers are missing"))
      (unless (and (null (aref buffer 15))
                   (eq (nelisp--syntax-buffer-subject buffer) (aref buffer 2))
                   (null (aref buffer 15)))
        (error "Large syntax subject forced a whole-buffer snapshot"))))
  (prin1 '(large-subject-cache no-forced-copy)) (terpri))

;; Keep the original syntax-operation coverage on a large subject, where the
;; policy intentionally keeps using live/direct reads.
(let ((copies 0)
      (original (and (fboundp 'nelisp-buffer-string)
                     (symbol-function 'nelisp-buffer-string))))
  (unwind-protect
      (progn
        (when original
          (fset 'par-syntax-gap-original original)
          (fset 'nelisp-buffer-string
                (lambda (&optional buffer)
                  (setq copies (1+ copies))
                  (par-syntax-gap-original buffer))))
        (with-temp-buffer
          (emacs-lisp-mode)
          ;; Exclude the mode's syntax propertizer, whose regexp search owns
          ;; independent buffer-string materialization; callback behavior is
          ;; exercised by the dedicated gap/propertizer fixture below.
          (setq-local syntax-propertize-function nil)
          (insert "(α b) ;語\n; " (make-string 33000 ?x) "\n")
          ;; Mode/fixture setup is allowed to prime small text memos; count
          ;; only materializations caused by the large-buffer operations.
          (setq copies 0)
          (goto-char 2) (skip-syntax-forward "w_")
          (goto-char 4) (skip-syntax-backward "w_ ")
          (parse-partial-sexp 1 (point-max))
          (scan-sexps 1 1)
          (scan-sexps 6 -1)
          (scan-lists 1 1 0)
          (scan-lists 6 -1 0)
          (goto-char 7) (forward-comment 1)
          (goto-char (point-max)) (forward-comment -1)
          (goto-char 2) (insert "é")
          (skip-syntax-forward "w_")
          (parse-partial-sexp 1 (point-max)))
        (when (and (par-syntax-gap-ne-lisp-p)
                   (not (= copies 0)))
          (error "Large syntax operations materialized text: %d" copies))
        (prin1 (list 'syntax-materializations copies)) (terpri))
    (when original (fset 'nelisp-buffer-string original))))

;; The prelude scanner does not refresh a retained subject after each
;; propertizer call. A pending callback that only moves the gap must therefore
;; receive the live buffer. The syntax descriptor makes the unique x a
;; string delimiter, so a stale backing-store read loses IN-STRING.
(with-temp-buffer
  (emacs-lisp-mode)
  (setq-local parse-sexp-lookup-properties t)
  (let* ((position 20000)
         (size 33000)
         (buffer (current-buffer))
         (descriptor (string-to-syntax "\""))
         (did-propertize nil)
         (gap-moved nil))
    (insert (concat (make-string (1- position) ?\s) "x"
                    (make-string (- size position) ?\s)))
    (setq-local syntax-propertize--done (point-min))
    (setq-local syntax-propertize-function
                (lambda (_start _end)
                  (unless did-propertize
                    (setq did-propertize t)
                    (when (par-syntax-gap-ne-lisp-p)
                      (unless (and (nelisp-buffer-p buffer)
                                   (fboundp 'nelisp--gb-move)
                                   (fboundp 'nelisp--syntax-buffer-subject))
                        (error "NeLisp propertizer providers are missing"))
                      (let ((tick (buffer-chars-modified-tick)))
                        (nelisp--gb-move buffer 15000)
                        (unless (= tick (buffer-chars-modified-tick))
                          (error "Gap-only move changed character tick")))
                      (setq gap-moved t))
                    (put-text-property position (1+ position) 'syntax-table descriptor))))
    (let* ((state (syntax-ppss (point-max)))
           (in-string (nth 3 state)))
      (unless did-propertize
        (error "Public syntax-ppss did not invoke the syntax propertizer"))
      (unless in-string
        (error "Syntax descriptor property was not read after gap move"))
      (when (and (par-syntax-gap-ne-lisp-p) (not gap-moved))
        (error "Pending propertizer did not move the NeLisp gap"))
      (prin1 (list 'propertizer-gap-subject in-string)) (terpri))))

;; Internal five-byte characters and BYTE8 are distinct from the byte values
;; of a unibyte buffer. Each must stay one character across a moved gap.
(dolist (uni '(nil t))
  (with-temp-buffer
    (when uni (set-buffer-multibyte nil))
    (set-syntax-table (copy-syntax-table))
    (let ((chars (if uni '(128 255) '(128 255 2048 65536 2097152 4194176))))
      (dolist (ch chars) (modify-syntax-entry ch "w"))
      (insert (apply #'string chars))
      (let (out)
        (dotimes (gap (1+ (buffer-size)))
          (goto-char (1+ gap)) (insert "x") (delete-char -1)
          (goto-char 1)
          (let ((forward (skip-syntax-forward "w")))
            (push (list forward (skip-syntax-backward "w")
                        (par-syntax-gap-state (parse-partial-sexp 1 (point-max)))) out)))
        (prin1 (list 'internal-encoding uni (nreverse out))) (terpri)))))

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "語 '`,x")
  (goto-char (point-max))
  (delete-char -1)
  (prin1 (list 'prefix-after-edit (backward-prefix-chars) (point)))
  (terpri))

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(α b) ;é\n")
  (let ((child (make-indirect-buffer (current-buffer) "par-syntax-gap-child" t)))
    (unwind-protect
        (progn
          (goto-char 2) (insert "語")
          (with-current-buffer child
            (narrow-to-region 2 6)
            (goto-char 2)
            (prin1 (list 'indirect-after-edit
                         (skip-syntax-forward "w_")
                         (par-syntax-gap-state (parse-partial-sexp 2 6))
                         (progn (goto-char 4) (skip-syntax-backward "w_") (point))))
            (terpri)))
      (kill-buffer child))))
