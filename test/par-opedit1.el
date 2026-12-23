;;; par-opedit1.el --- Editing and sequence differential cases -*- lexical-binding: t; -*-

(require 'bytecomp)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defun par-opedit1-print (name value)
  (let ((print-escape-newlines t)
        (print-escape-nonascii t))
    (prin1 (list name value))
    (terpri)))

(defun par-opedit1-result (function)
  (condition-case err
      (let ((result (funcall function)))
        (if (overlayp result)
            (list 'overlay (overlay-start result) (overlay-end result)
                  (eq (overlay-buffer result) (current-buffer))
                  (overlay-properties result))
          result))
    (error err)))

(defconst par-opedit1-cases
  '((indent-to (4) (nil) (wrong) () (1 2 3))
    (next-char-property-change (5) (nil) (wrong) () (1 2 3))
    (looking-back ("b" 1) (nil 1) ("b" wrong) () ("b" 1 nil nil))
    (make-overlay (1 3) (nil 3) (wrong 3) (1) (1 2 nil nil nil nil))
    (insert-char (97 3) (97 nil) (wrong 1) () (97 1 nil nil))
    (match-string (0) (nil) (wrong) () (0 nil nil))
    (count-lines (1 4) (nil 1) (1 wrong) () (1 2 nil nil))
    (make-list (3 0) (0 nil) (wrong 0) () (1 2 3))
    (mapconcat (identity ("a" "b") ",") (identity nil nil)
               (identity wrong ",") () (identity nil nil nil))
    (vconcat ((1 2)) (nil) (wrong) ())
    (delq (a (b a)) (a nil) (a wrong) () (a nil nil))
    (last ((1 2 3)) (nil) (wrong) () (nil nil nil))
    (line-number-at-pos () (nil) (wrong) (nil t nil))
    (back-to-indentation () (nil) (wrong))
    (current-indentation () (nil) (wrong))
    (append ((1 2) (3)) (nil) (wrong nil) ())
    (make-hash-table () (:size nil) (:size wrong) (:size))
    (cl-some (integerp (a 1)) (integerp nil) (integerp wrong) ())
    (end-of-line () (nil) (wrong) (1 2))
    (make-vector (3 0) (0 nil) (wrong nil) () (1 2 3))
    (remove ("a" ("b" "a")) (a nil) (a wrong) () (a nil nil))
    (seq-filter (integerp (1 a)) (integerp nil) (integerp wrong) () (integerp nil nil))
    (hash-table-count () (nil) (wrong) (nil nil))
    (delete ("a" ("b" "a")) (a nil) (a wrong) () (a nil nil))
    (pos-bol () (nil) (wrong) (1 2))
    (delete-char (-1) (nil) (wrong) () (1 nil nil))
    (pos-eol () (nil) (wrong) (1 2))
    (cl-find (2 (1 2 3)) (2 nil) (2 wrong) () (2 nil :unexpected t))
    (cl-position (2 (1 2)) (2 nil) (2 wrong) () (2 nil :unexpected t))
    (beginning-of-line () (nil) (wrong) (1 2))
    (overlays-at (5) (nil) (wrong) () (1 nil nil))))

(defun par-opedit1-apply (name args)
  (with-temp-buffer
    (insert " ab\n  cd\n")
    (goto-char 4)
    (string-match "a" "ba")
    (let ((value
           (par-opedit1-result
            (lambda ()
              (pcase (list name args)
                ('(make-hash-table nil) (hash-table-p (make-hash-table)))
                ('(hash-table-count nil) (hash-table-count (make-hash-table)))
                (_ (apply name (copy-tree args))))))))
      (list value (point) (buffer-string)))))

(defvar par-opedit1-hash-original nil)

(defun par-opedit1-replacement (&rest arguments)
  (list 'replacement (length arguments)))

(defun par-opedit1-hash-replacement (&rest arguments)
  ;; The standalone runtime uses hash tables for advice and compilation.
  (if (equal arguments '(:size 13 :test eq))
      (apply #'par-opedit1-replacement arguments)
    (apply par-opedit1-hash-original arguments)))

(setq-default lexical-binding t)
(dolist (entry par-opedit1-cases)
  (let* ((name (car entry))
         (args (pcase name
                 ('hash-table-count (list (make-hash-table)))
                 ('make-hash-table '(:size 13 :test eq))
                 (_ (cadr entry))))
         (saved (symbol-function name))
         (par-opedit1-hash-original (and (eq name 'make-hash-table) saved))
         (replacement (if par-opedit1-hash-original
                          #'par-opedit1-hash-replacement
                        #'par-opedit1-replacement))
         (parameters (mapcar (lambda (_) (make-symbol "arg")) args))
         (probe (byte-compile `(lambda ,parameters (,name ,@parameters))))
         (call (lambda () (apply probe (copy-tree args))))
         (named-call (lambda () (apply name (copy-tree args)))))
    (par-opedit1-print name
      (mapcar (lambda (arguments) (par-opedit1-apply name arguments)) (cdr entry)))
    (unwind-protect
        (progn
          (advice-add name :override replacement)
          (par-opedit1-print (list name 'advice)
            (list (par-opedit1-result named-call) (par-opedit1-result call))))
      (advice-remove name replacement))
    (unwind-protect
        (progn
          (fset name replacement)
          (par-opedit1-print (list name 'redefinition)
            (list (par-opedit1-result named-call) (par-opedit1-result call))))
      (fset name saved))))

(dolist (multibyte '(t nil))
  (with-temp-buffer
    (set-buffer-multibyte multibyte)
    (insert "out\n\t é\nend")
    (narrow-to-region 5 9)
    (setq-local tab-width 4)
    (setq-local indent-tabs-mode t)
    (goto-char 7)
    (put-text-property 5 7 'par-opedit1-tag 'keep)
    (let ((at (copy-marker (point) t))
          (tab-width 3)
          (indent-tabs-mode nil))
      (par-opedit1-print (list 'edit multibyte)
        (list (current-indentation)
              (indent-to 7 1)
              (insert-char ?é 2 t)
              (marker-position at)
              (text-properties-at 7)
              (back-to-indentation)
              (point)
              (let ((case-fold-search t))
                (looking-back "[ \t]+" (point-min) t))
              (pos-bol) (pos-eol)
              (count-lines (copy-marker (point-min)) (point-max))
              (line-number-at-pos at t)
              (buffer-string))))))

(save-window-excursion
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (insert "abc\ndef")
    (let ((start (copy-marker 2))
          (end (copy-marker 4 t)))
      (par-opedit1-print 'window
        (list (pos-bol) (pos-eol)
              (par-opedit1-result (lambda () (make-overlay start end)))
              (length (overlays-at 2))
              (progn (goto-char start) (looking-back "a" (point-min)))
              (list (match-beginning 0) (match-end 0)))))))

(let ((dead (generate-new-buffer " *par-opedit1-dead*"))
      (marker (make-marker)))
  (set-marker marker 1 dead)
  (kill-buffer dead)
  (par-opedit1-print 'dead
    (list (par-opedit1-result (lambda () (make-overlay 1 1 dead)))
          (par-opedit1-result (lambda () (make-overlay marker marker)))
          (par-opedit1-result (lambda () (looking-back "a" marker)))
          (par-opedit1-result (lambda () (count-lines marker marker))))))

(par-opedit1-print 'control-flow
  (list (catch 'a (throw 'a 1))
        (condition-case err (car 1) (error err))
        (let (seen) (dolist (x '(1 2) seen) (push x seen)))))

(with-temp-buffer
  (insert "abc")
  (goto-char 2)
  (let* ((overlay (make-overlay 2 3 nil t t))
         (left (copy-marker 2))
         (right (copy-marker 2 t))
         (changes nil)
         (before-change-functions (list (lambda (beg end) (push (list 'before beg end) changes))))
         (after-change-functions
          (list (lambda (beg end length) (push (list 'after beg end length) changes)))))
    (insert-char ?x 2)
    (par-opedit1-print 'markers-and-hooks
      (list (marker-position left) (marker-position right)
            (overlay-start overlay) (overlay-end overlay) (nreverse changes)
            (buffer-string)))))

(let* ((tail (list 'b 'c))
       (joined (append '(a) tail))
       (suffix (last joined))
       (list (list 'a 'b 'a)))
  (par-opedit1-print 'sequence-identity
    (list (eq (cdr joined) tail) (eq suffix (cdr tail))
          (eq (delq 'a list) (cdr list))
          (remove "a" (propertize "abc" 'par-opedit1-tag 'keep))
          (mapconcat #'identity (list (propertize "a" 'par-opedit1-tag 'keep) "b") ","))))
