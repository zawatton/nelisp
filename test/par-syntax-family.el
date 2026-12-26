;;; -*- lexical-binding: t -*-
;; Every user of the syntax-table lookup, with a plain table, a table whose
;; entry comes from its parent, a table changed after it was set, and the
;; table of `emacs-lisp-mode', byte-compiled and interpreted.
(setq byte-compile-warnings nil)
(require 'elisp-mode)

(defvar par-sf-probes
  '((char-syntax (lambda () (list (char-syntax ?a) (char-syntax ?_) (char-syntax ?-)
                                  (char-syntax ?\n) (char-syntax ?\;) (char-syntax ?!))))
    (char-syntax-at (lambda () (let (r (p 1)) (while (< p (point-max)) (push (char-syntax (char-after p)) r) (setq p (1+ p))) (apply #'string (nreverse r)))))
    (syntax-after (lambda () (let (r (p 1)) (while (< p (point-max)) (push (car (syntax-after p)) r) (setq p (1+ p))) (nreverse r))))
    (skip-syntax-forward (lambda () (let (r) (goto-char 1) (dolist (s '("w" "w_" " " ">" "<" "." "^ " "^>")) (goto-char 1) (skip-syntax-forward s) (push (point) r)) (nreverse r))))
    (skip-syntax-walk (lambda () (let (r) (goto-char 1) (while (not (eobp)) (let ((c (char-syntax (char-after)))) (if (= 0 (skip-syntax-forward (string c))) (progn (forward-char 1) (push 0 r))) (push (point) r))) (nreverse r))))
    (skip-syntax-backward (lambda () (let (r) (goto-char (point-max)) (while (not (bobp)) (let ((c (char-syntax (char-before)))) (if (= 0 (skip-syntax-backward (string c))) (progn (forward-char -1) (push 0 r))) (push (point) r))) (nreverse r))))
    (skip-chars-word (lambda () (let (r) (dolist (s '("[:word:]" "[:space:]" "^[:word:]" "^[:space:]" "[:alnum:]_" "[:punct:]")) (goto-char 1) (skip-chars-forward s) (push (point) r) (goto-char (point-max)) (skip-chars-backward s) (push (point) r)) (nreverse r))))
    (forward-word (lambda () (let (r) (goto-char 1) (while (and (not (eobp)) (< (length r) 40)) (forward-word 1) (push (point) r)) (nreverse r))))
    (backward-word (lambda () (let (r) (goto-char (point-max)) (while (and (not (bobp)) (< (length r) 40)) (forward-word -1) (push (point) r)) (nreverse r))))
    (re-syntax (lambda () (mapcar (lambda (re) (goto-char 1) (let (r) (while (and (< (length r) 40) (re-search-forward re nil t)) (push (match-beginning 0) r) (push (point) r)) (nreverse r))) '("\\sw+" "\\s_+" "\\s +" "\\s>" "\\s<" "\\s.+" "\\w+" "\\W+" "[[:word:]]+" "[[:space:]]+" "\\_<" "\\b"))))
    (looking-at-syntax (lambda () (let (r (p 1)) (while (< p (point-max)) (goto-char p) (push (list (looking-at-p "\\sw") (looking-at-p "\\s>") (looking-at-p "\\w") (string-match-p "\\s_" (buffer-substring p (1+ p)))) r) (setq p (1+ p))) (nreverse r))))
    (scan-lists (lambda () (mapcar (lambda (from) (condition-case e (scan-lists from 1 0) (scan-error (list 'err (nth 2 e) (nth 3 e))))) '(1 5 12))))
    (scan-sexps (lambda () (mapcar (lambda (from) (condition-case e (scan-sexps from 1) (scan-error (list 'err (nth 2 e) (nth 3 e))))) '(1 5 12))))
    (forward-comment (lambda () (mapcar (lambda (from) (goto-char from) (list (forward-comment 1) (point))) '(1 9 22))))
    (parse-partial (lambda () (let ((s (parse-partial-sexp 1 (point-max)))) (list (nth 0 s) (nth 3 s) (nth 4 s) (nth 8 s)))))))

(defvar par-sf-text "a_b-c !d ; note_x\n(e_f \"g\" h-i) j;k\nlm_n.o")

(defun par-sf-plain ()
  (let ((tb (make-syntax-table)))
    (modify-syntax-entry ?_ "." tb) (modify-syntax-entry ?\n ">" tb) (modify-syntax-entry ?\; "<" tb)
    tb))
(defun par-sf-child ()
  (make-syntax-table (par-sf-plain)))

;; Each entry: name and a function which sets the current buffer's table up and
;; answers a function changing it afterwards, or nil.
(defvar par-sf-setups
  `((standard ,(lambda () nil))
    (plain ,(lambda () (set-syntax-table (par-sf-plain)) nil))
    (child ,(lambda () (set-syntax-table (par-sf-child)) nil))
    (plain-changed ,(lambda () (let ((tb (par-sf-plain))) (set-syntax-table tb)
                                 (lambda () (modify-syntax-entry ?_ "w" tb) (modify-syntax-entry ?- "_" tb) (modify-syntax-entry ?\n " " tb)))))
    (child-changed ,(lambda () (let ((tb (par-sf-child))) (set-syntax-table tb)
                                 (lambda () (modify-syntax-entry ?_ "w" tb) (modify-syntax-entry ?- "_" tb) (modify-syntax-entry ?\n " " tb)))))
    (parent-changed ,(lambda () (let* ((up (par-sf-plain)) (tb (make-syntax-table up))) (set-syntax-table tb)
                                  (lambda () (modify-syntax-entry ?_ "w" up) (modify-syntax-entry ?- "_" up) (modify-syntax-entry ?\n " " up)))))
    (elisp ,(lambda () (emacs-lisp-mode) nil))
    (elisp-child ,(lambda () (set-syntax-table (make-syntax-table emacs-lisp-mode-syntax-table)) nil))
    (elisp-copy ,(lambda () (set-syntax-table (copy-syntax-table emacs-lisp-mode-syntax-table)) nil))
    (lisp-data ,(lambda () (set-syntax-table lisp-data-mode-syntax-table) nil))
    (elisp-own-changed ,(lambda () (let ((tb (copy-syntax-table emacs-lisp-mode-syntax-table))) (set-syntax-table tb)
                                     (lambda () (modify-syntax-entry ?_ "w" tb) (modify-syntax-entry ?\n " " tb)))))
    (std-then-elisp ,(lambda () (set-syntax-table (standard-syntax-table)) (emacs-lisp-mode) nil))))

(let ((compiled (mapcar (lambda (p) (list (car p) (byte-compile (cadr p)) (eval (cadr p) t))) par-sf-probes)))
  (dolist (setup par-sf-setups)
    (dolist (probe compiled)
      (with-temp-buffer
        (insert par-sf-text)
        (let ((change (funcall (cadr setup))))
          (dolist (phase (if change '(before after) '(set)))
            (when (eq phase 'after) (funcall change))
            (dolist (how '((byte . 1) (eval . 2)))
              (princ (format "%s %s %s %s %S\n" (car setup) (car probe) phase (car how)
                             (condition-case e (funcall (nth (cdr how) probe))
                               (error (list 'error (car e))))))))))))) 

;; A child of a table whose ancestors are native: the classes read from the
;; syntax table, repeated, in the buffer and in a string.
(require 'elisp-mode)
(with-temp-buffer
  (insert "ab  c_d. e")
  (set-syntax-table (make-syntax-table emacs-lisp-mode-syntax-table))
  (dolist (re '("[[:space:]]" "[[:word:]]" "[[:punct:]]" "[[:space:]x]" "[^[:word:]]"))
    (goto-char 1)
    (princ (format "child %S %S\n" re
                   (list (re-search-forward re nil t) (re-search-forward re nil t)
                         (string-match re "a b.") (string-match re "a b.")
                         (progn (goto-char 3) (looking-at re)) (looking-at re))))))
