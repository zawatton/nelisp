;;; nelisp-symbol-view-lowering-test.el --- Symbol storage boundary -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'ert)
(require 'cl-lib)
(require 'nelisp-heap-accessors)

(ert-deftest nelisp-symbol-view-object-uses-physical-storage ()
  ;; Exercise the production definition, including nil and uninterned views.
  ;; VIEW is an aligned legacy symbol view; E is a symbol object WORD and
  ;; (- E 6) its physical header. None is a String WORD at these reads.
  (let* ((source (with-temp-buffer
                   (insert-file-contents "scripts/nelisp-standalone-build.el")
                   (search-forward "(defun nl_symview_object ")
                   (goto-char (match-beginning 0))
                   (read (current-buffer))))
         (lowered (nelisp-heap-accessors-lower source))
         (fn (eval (cons 'lambda (cddr lowered)) t)))
    (cl-labels ((calls-p (name form)
                  (and (consp form)
                       (or (eq (car form) name)
                           (calls-p name (car form))
                           (calls-p name (cdr form))))))
      ;; The old lowering passed every one of these reads through the
      ;; mapping classifier, even though their storage identity is known.
      (should-not (calls-p 'nl_string_read64 lowered)))
    (dolist (case '((0 2054 7 0 41 0 0)
                    (1000 0 7 0 41 0 0)
                    (1000 1 7 0 41 0 0)
                    (1000 2054 3 0 41 0 0)
                    (1000 2054 7 0 41 0 2054)
                    (1000 2054 7 8192 41 41 0)
                    (1000 2054 7 8192 41 42 2054)))
      (pcase-let ((`(,mirror ,entry ,name ,uninterned ,view-bytes ,other-bytes ,expected) case))
        (let ((memory `((2056 . ,name) (268436336 . ,uninterned)
                        (4112 . ,view-bytes) (8208 . ,other-bytes))))
          (cl-letf (((symbol-function 'nl_symcells_mirror) (lambda () mirror))
                    ((symbol-function 'nl_symcell_entry)
                     (lambda (mp view) (should (= mp mirror)) (should (= view 4096)) entry))
                    ((symbol-function 'ptr-read-u64)
                     (lambda (base offset)
                       (or (cdr (assq (+ base offset) memory))
                           (error "Unexpected storage read %s+%s" base offset)))))
            (should (= (funcall fn 4096) expected))))))))
