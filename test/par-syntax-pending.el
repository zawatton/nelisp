;;; par-syntax-pending.el --- syntax regexps over text still to be propertized  -*- lexical-binding: t; -*-

(require 'cl-lib)
(defvar sp-mode 'word)
(defconst sp-regexps
  '("\\_<[a-z@:-]+\\_>" "\\<[a-z@]+\\>" "\\sw+" "\\s_+" "[a-z]\\b" "a.*b\\_>\\|a" "\\(\\_<q[a-z@]*\\)[ \n]" "\\S-+\\s-"))

(defun sp-propertize (start end)
  (goto-char start)
  (cond
   ;; A signalling propertizer is not covered: NeLisp reports its error where GNU
   ;; demotes it, independently of this file's subject.
   ((eq sp-mode 'nothing) nil)
   (t (while (re-search-forward "[@:]" end t)
        (let ((c (char-before)) (p (point)))
          (put-text-property
           (1- p) p (if (eq sp-mode 'category) 'category 'syntax-table)
           (cond
            ((eq sp-mode 'category) (if (= c ?@) 'sp-cat-word 'sp-cat-punct))
            ((eq sp-mode 'table) sp-table)
            (t (string-to-syntax (if (= c ?@) "w" "_"))))))))))

(put 'sp-cat-word 'syntax-table (string-to-syntax "w"))
(put 'sp-cat-punct 'syntax-table (string-to-syntax "."))
(defconst sp-table (let ((tab (make-syntax-table))) (modify-syntax-entry ?@ "w" tab) (modify-syntax-entry ?: "_" tab) tab))

(defun sp-text (multibyte)
  (dotimes (i 90)
    (insert (format "(q%s@x foo:bar-baz a xx b@ %s\n  \"s@:\" ; c@ q@q::%d\n"
                    (make-string (% i 5) ?z) (if multibyte "héllo@wörld" "hello@world") i))))

(defun sp-buffer (mode multibyte fn)
  (with-temp-buffer
    (sp-text multibyte)
    (pcase mode
      ('lisp (set-syntax-table emacs-lisp-mode-syntax-table))
      ('text (set-syntax-table text-mode-syntax-table))
      ('c (let ((tab (make-syntax-table)))
            (modify-syntax-entry ?_ "_" tab) (modify-syntax-entry ?- "." tab)
            (modify-syntax-entry ?/ ". 124b" tab) (set-syntax-table tab))))
    (setq-local syntax-propertize-function #'sp-propertize)
    (setq-local syntax-propertize-chunk-size 40)
    (setq-local parse-sexp-lookup-properties t)
    (goto-char (point-min))
    (funcall fn)))

(defun sp-md () (and (match-beginning 0) (list (match-beginning 0) (match-end 0) (match-beginning 1))))
(defun sp-hash (list)
  (let ((h 0))
    (dolist (md list h)
      (dolist (n md) (setq h (% (+ (* h 31) (or n 7)) 1000000007))))))

(defun sp-forward (re &optional bound)
  (let (all (n 0))
    (while (and (< n 60) (re-search-forward re bound t))
      (push (sp-md) all) (setq n (1+ n))
      (when (= (match-beginning 0) (match-end 0)) (forward-char 1)))
    (list (length all) (sp-hash (nreverse all)) (last all 1) (point))))

(defun sp-backward (re)
  (goto-char (point-max))
  (let (all (n 0))
    (while (and (< n 40) (re-search-backward re nil t))
      (push (sp-md) all) (setq n (1+ n)))
    (list n (sp-hash all) (car all) (point))))

(defun sp-looking (re)
  (let (all (p (point-min)))
    (while (< p (min (point-max) 1500))
      (goto-char p)
      (when (looking-at re) (push (sp-md) all))
      (setq p (+ p 7)))
    (list (length all) (sp-hash all) (car all))))

(defun sp-try (tag thunk)
  (princ (format "%S %S\n" tag (condition-case e (funcall thunk) (error (list 'error (car e)))))))

(dolist (table '(lisp text c))
  (dolist (mode '(word table category))
    (let ((i 0))
      (dolist (re sp-regexps)
        (setq i (1+ i) sp-mode mode)
        (sp-try (list table mode i 'f) (lambda () (sp-buffer table nil (lambda () (sp-forward re)))))
        (sp-try (list table mode i 'l) (lambda () (sp-buffer table nil (lambda () (sp-looking re)))))
        (sp-try (list table mode i 'b) (lambda () (sp-buffer table nil (lambda () (sp-backward re)))))))))

(let ((i 0))
  (dolist (re sp-regexps)
    (setq i (1+ i) sp-mode 'word)
    (sp-try (list 'multibyte i) (lambda () (sp-buffer 'lisp t (lambda () (sp-forward re)))))
    ;; A bound inside a symbol, and matches at, before and across the done position.
    (sp-try (list 'bound i)
            (lambda () (sp-buffer 'lisp nil
                             (lambda () (mapcar (lambda (b) (goto-char 1) (sp-forward re b))
                                                '(4 7 45 46 47 600 601 602 1203))))))
    (sp-try (list 'at-done i)
            (lambda () (sp-buffer
                   'lisp nil
                   (lambda ()
                     (let (out)
                       (dolist (d '(-9 -4 -2 -1 0 1 3))
                         (syntax-propertize 700)
                         (let ((done syntax-propertize--done))
                           (goto-char (max 1 (+ done d)))
                           (push (list (and (looking-at re) (sp-md))
                                       (and (re-search-forward re nil t) (sp-md)))
                                 out))
                         (setq syntax-propertize--done -1)
                         (remove-text-properties 1 (point-max) '(syntax-table nil)))
                       out)))))
    (sp-try (list 'lookback i)
            (lambda () (sp-buffer 'lisp nil
                             (lambda () (mapcar (lambda (p) (goto-char p)
                                                  (and (looking-back re (max 1 (- p 30))) (sp-md)))
                                                '(3 8 11 500 900 2000))))))
    (sp-try (list 'narrow i)
            (lambda () (sp-buffer 'lisp nil (lambda () (narrow-to-region 61 1400)
                                              (list (sp-forward re) (sp-looking re))))))
    (sp-try (list 'no-lookup i)
            (lambda () (sp-buffer 'lisp nil (lambda () (setq-local parse-sexp-lookup-properties nil)
                                              (list (sp-forward re) (sp-looking re))))))
    (sp-try (list 'alias i)
            (lambda () (let ((char-property-alias-alist '((syntax-table sp-alias))))
                    (sp-buffer 'lisp nil (lambda () (put-text-property 8 30 'sp-alias '(1))
                                           (sp-forward re))))))
    (sp-try (list 'indirect i)
            (lambda () (sp-buffer 'lisp nil
                             (lambda ()
                               (let ((ind (make-indirect-buffer (current-buffer) " sp-ind" t)))
                                 (unwind-protect (with-current-buffer ind (goto-char 1) (sp-forward re))
                                   (kill-buffer ind)))))))
    (dolist (mode '(nothing))
      (setq sp-mode mode)
      (sp-try (list mode i 'f) (lambda () (sp-buffer 'lisp nil (lambda () (sp-forward re)))))
      (sp-try (list mode i 'l) (lambda () (sp-buffer 'lisp nil (lambda () (sp-looking re))))))
    (setq sp-mode 'word)
    (dolist (noerror '(nil t move))
      (sp-try (list 'miss i noerror)
              (lambda () (sp-buffer 'lisp nil
                               (lambda () (goto-char 40)
                                 (list (re-search-forward (concat re "zzzzz") 900 noerror) (point)))))))))

;; Matches far past the step the callers take in advance, so the matcher
;; itself meets the unpropertized text.
(setq sp-mode 'word)
(defun sp-far ()
  (dotimes (_ 60) (insert "+-*/= .,;'# (()) \n"))
  (insert "a ")
  (dotimes (i 300) (insert (if (= (% i 8) 7) "x@:-\n" "x@:- ")))
  (insert "b@ ")
  (dotimes (i 200) (insert (if (= (% i 16) 15) "q@x:\n" "q@x:"))))
(dolist (table '(lisp text c))
  (let ((i 0))
    (dolist (re (append sp-regexps '("\\_<q[a-z@:]+\\_>" "a.*b\\_>\\|a" "x\\sw:\\_>")))
      (setq i (1+ i))
      (dolist (origin '(1 1081 1083))
        (sp-try (list 'far table i origin)
                (lambda ()
                  (with-temp-buffer
                    (sp-far)
                    (pcase table
                      ('lisp (set-syntax-table emacs-lisp-mode-syntax-table))
                      ('text (set-syntax-table text-mode-syntax-table))
                      ('c (set-syntax-table (make-syntax-table))))
                    (setq-local syntax-propertize-function #'sp-propertize)
                    (setq-local syntax-propertize-chunk-size 40)
                    (setq-local parse-sexp-lookup-properties t)
                    ;; Some text before the origin already has properties.
                    (syntax-propertize (min (point-max) (+ origin 2)))
                    (goto-char origin)
                    (list (and (looking-at re) (sp-md))
                          (and (re-search-forward re nil t) (sp-md))
                          (sp-forward re)))))))))
