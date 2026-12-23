;;; par-syntax-cache.el --- what a syntax regexp search remembers between runs  -*- lexical-binding: t; -*-

;; Each row asks the same question before and after a change which has to be
;; seen by whatever is kept between searches.

(defun sc-propertize (start end)
  (goto-char start)
  (while (re-search-forward "@" end t)
    (put-text-property (1- (point)) (point) 'syntax-table (string-to-syntax "w"))))

(defvar sc-text "ab@cd-ef gh_ij kl:mn q@x q héllo@wörld 日本-x\n")

(defun sc-ask ()
  "What the matchers answer about the current buffer."
  (let (out)
    (dolist (re '("\\sw+" "\\_<[a-z@]+\\_>" "\\<q\\>" "\\S-+\\s-" "[a-z]\\b"))
      (let (hits (n 0))
        (goto-char (point-min))
        (while (and (< n 20) (re-search-forward re nil t))
          (push (list (match-beginning 0) (match-end 0)) hits)
          (setq n (1+ n)))
        (let (at (p (point-min)))
          (while (< p (point-max))
            (goto-char p)
            (when (looking-at re) (push (cons p (match-end 0)) at))
            (setq p (+ p 3)))
          (let (back (m 0))
            (goto-char (point-max))
            (while (and (< m 20) (re-search-backward re nil t))
              (push (match-beginning 0) back)
              (setq m (1+ m)))
            (push (list (nreverse hits) (nreverse at) (nreverse back)) out)))))
    (nreverse out)))

(defun sc-say (tag value)
  (princ (format "%S %S\n" tag value)))

(defmacro sc-buffer (kind &rest body)
  "Run BODY in a fresh buffer: KIND is `plain', `lazy' (a propertizer which
has not run) or `props' (properties already there)."
  `(with-temp-buffer
     (insert sc-text sc-text)
     (set-syntax-table (make-syntax-table text-mode-syntax-table))
     (unless (eq ,kind 'plain)
       (setq-local parse-sexp-lookup-properties t)
       (if (eq ,kind 'lazy)
           (progn (setq-local syntax-propertize-function #'sc-propertize)
                  (setq-local syntax-propertize-chunk-size 17))
         (put-text-property 3 4 'syntax-table (string-to-syntax "w"))))
     ,@body))

(defun sc-reset ()
  "Forget the propertization so that the next question runs lazily again."
  (when syntax-propertize-function
    (setq syntax-propertize--done -1)
    (remove-text-properties (point-min) (point-max) '(syntax-table nil))))

(dolist (kind '(plain lazy props))
  (sc-buffer kind
    (sc-say (list kind 'first) (sc-ask))
    (sc-reset)
    (sc-say (list kind 'again) (sc-ask))
    (modify-syntax-entry ?- "w")
    (sc-reset)
    (sc-say (list kind 'modify) (sc-ask))
    (aset (syntax-table) ?: (string-to-syntax "w"))
    (sc-reset)
    (sc-say (list kind 'aset) (sc-ask))
    (set-char-table-range (syntax-table) '(?_ . ?_) (string-to-syntax "w"))
    (sc-reset)
    (sc-say (list kind 'range) (sc-ask))
    (aset (syntax-table) ?q (string-to-syntax "."))
    (sc-reset)
    (sc-say (list kind 'wide-off) (sc-ask))
    (let ((parent (make-syntax-table)))
      (set-char-table-parent (syntax-table) parent)
      (aset (syntax-table) ?- nil)
      (sc-reset)
      (sc-say (list kind 'parent) (sc-ask))
      (aset parent ?- (string-to-syntax "w"))
      (sc-reset)
      (sc-say (list kind 'parent-write) (sc-ask)))
    (set-syntax-table (make-syntax-table text-mode-syntax-table))
    (sc-reset)
    (sc-say (list kind 'switched) (sc-ask))
    (let ((other (current-buffer)))
      (with-temp-buffer
        (insert sc-text)
        (let ((table (make-syntax-table text-mode-syntax-table)))
          (modify-syntax-entry ?- "w" table)
          (set-syntax-table table))
        (sc-say (list kind 'other-buffer) (sc-ask))
        (with-current-buffer other
          (sc-reset)
          (sc-say (list kind 'back) (sc-ask)))))
    (let ((original (symbol-function 'modify-syntax-entry)))
      (unwind-protect
          (progn
            (defalias 'modify-syntax-entry
              (lambda (char entry &optional table)
                (funcall original char (if (eq char ?:) "w" entry) table)))
            (modify-syntax-entry ?: ".")
            (sc-reset)
            (sc-say (list kind 'redefined) (sc-ask)))
        (defalias 'modify-syntax-entry original)))
    (let ((ind (make-indirect-buffer (current-buffer) " sc-ind" t)))
      (unwind-protect
          (with-current-buffer ind
            (modify-syntax-entry ?_ "w")
            (sc-say (list kind 'indirect) (sc-ask)))
        (kill-buffer ind)))))

;; Property and category writes between two runs over the same text.
(put 'sc-cat 'syntax-table (string-to-syntax "w"))
(dolist (lazy '(nil t))
  (with-temp-buffer
    (insert sc-text sc-text)
    (set-syntax-table (make-syntax-table text-mode-syntax-table))
    (setq-local parse-sexp-lookup-properties t)
    (when lazy (setq-local syntax-propertize-function #'ignore))
    (let ((tag (if lazy 'lazy 'props))
          (value (copy-sequence (string-to-syntax "w"))))
      (put-text-property 6 7 'syntax-table value)
      (put-text-property 9 10 'category 'sc-cat)
      (sc-say (list tag 'put) (sc-ask))
      (setcar value 1)
      (sc-say (list tag 'setcar) (sc-ask))
      (put 'sc-cat 'syntax-table (string-to-syntax "."))
      (sc-say (list tag 'category-changed) (sc-ask))
      (put-text-property 6 8 'syntax-table (string-to-syntax "."))
      (sc-say (list tag 'reput) (sc-ask))
      (remove-text-properties 6 10 '(syntax-table nil category nil))
      (sc-say (list tag 'removed) (sc-ask))
      (put 'sc-cat 'syntax-table (string-to-syntax "w"))
      ;; Intervals of one and two characters: the bounds of each must hold.
      (dotimes (i 60)
        (let ((p (1+ i)))
          (put-text-property p (1+ p) 'syntax-table
                             (string-to-syntax (if (memq (% i 5) '(0 2)) "w" ".")))))
      (sc-say (list tag 'striped) (sc-ask))
      (goto-char 7) (insert "zz") (goto-char 2) (delete-char 3)
      (sc-say (list tag 'edited) (sc-ask))
      (set-text-properties 1 (point-max) nil)
      (sc-say (list tag 'cleared) (sc-ask)))))

;; A string subject with its own properties, changed between matches.
;; In a temporary buffer: the batch start buffers of the two runtimes differ.
(with-temp-buffer
  (let ((s (copy-sequence "ab@cd-ef gh q@x")) (parse-sexp-lookup-properties t))
    (dolist (step '(1 2 3))
      (pcase step
        (2 (put-text-property 2 3 'syntax-table (string-to-syntax "w") s))
        (3 (put-text-property 5 6 'syntax-table (string-to-syntax "w") s)))
      (sc-say (list 'string step)
              (mapcar (lambda (re) (let (out (p 0))
                                (while (and (< p (length s)) (string-match re s p))
                                  (push (cons (match-beginning 0) (match-end 0)) out)
                                  (setq p (max (1+ p) (match-end 0))))
                                out))
                      '("\\sw+" "\\<q\\>" "\\_<[a-z@]+\\_>"))))))

;; The same regexp string mutated in place: what it reads is asked again.
(dolist (kind '(lazy props))
  (sc-buffer kind
    (let ((re (copy-sequence "qabc")))
      (goto-char (point-min))
      (sc-say (list kind 'mutate 1) (list (and (re-search-forward re nil t) (point))
                                          (progn (goto-char 22) (looking-at re))))
      (aset re 1 ?\\) (aset re 2 ?_) (aset re 3 ?>)
      (sc-reset)
      (goto-char (point-min))
      (sc-say (list kind 'mutate 2) (list (and (re-search-forward re nil t) (list (match-beginning 0) (point)))
                                          (progn (goto-char 22) (and (looking-at re) (match-end 0)))))
      (aset re 0 ?x)
      (sc-reset)
      (goto-char (point-min))
      (sc-say (list kind 'mutate 3) (and (re-search-forward re nil t) (list (match-beginning 0) (point))))
      (aset re 1 ?a) (aset re 2 ?b) (aset re 3 ?c)
      (sc-reset)
      (goto-char (point-min))
      (sc-say (list kind 'mutate 4) (re-search-forward re nil t)))))

;; A search gives the same answers when this cached answer is stale (it ends
;; on the Lisp route), so ask it directly.  `t' where there is no such cache.
(sc-buffer 'lazy
  (let ((re (copy-sequence "qabc")))
    (sc-say 'text-answer
            (or (not (fboundp 'nlre--syntax-pending))
                (and (not (nlre--syntax-pending re))
                     (progn (aset re 1 ?\\) (aset re 2 ?_) (aset re 3 ?>)
                            (integerp (nlre--syntax-pending re))))))))
