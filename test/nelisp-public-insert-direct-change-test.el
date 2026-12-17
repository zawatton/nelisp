;;; nelisp-public-insert-direct-change-test.el --- Insert change-path checks -*- lexical-binding: t; -*-
(require 'ert)
(require 'emacs-buffer-builtins)

(define-error 'nelisp-public-insert-direct-change-test-orig-error
  "Injected original insert failure")

(defvar nelisp-public-insert-direct-change--events nil)

(defun nelisp-public-insert-direct-change--interval-behind (&rest args)
  (push (cons 'behind args) nelisp-public-insert-direct-change--events))

(defun nelisp-public-insert-direct-change--interval-front (&rest args)
  (push (cons 'front args) nelisp-public-insert-direct-change--events))

(defun nelisp-public-insert-direct-change--overlay-hook (_overlay after &rest _args)
  (push (if after 'overlay-after 'overlay-before)
        nelisp-public-insert-direct-change--events))

(ert-deftest nelisp-public-insert-direct-change/multi-args-empty-and-invalid-tail ()
  (with-temp-buffer
    (let* ((events nil)
           (before-change-functions
           (list (lambda (beg end) (push (list 'before beg end) events))))
          (after-change-functions
           (list (lambda (beg end old) (push (list 'after beg end old) events)))))
      (should-error (insert "A" "" ?B nil "unreached")
                    :type 'wrong-type-argument)
      (should (equal (buffer-string) "AB"))
      (should (= (point) 3))
      (should (equal (nreverse events)
                     '((before 1 1) (after 1 2 0)
                       (before 2 2) (after 2 3 0)))))))

(ert-deftest nelisp-public-insert-direct-change/before-hook-point-and-narrowing ()
  (with-temp-buffer
    (insert "abcd")
    (goto-char 2)
    (let* ((events nil)
           (before-change-functions
           (list (lambda (beg end)
                   (push (list 'before beg end) events)
                   (goto-char 3)
                   (narrow-to-region 1 4))))
          (after-change-functions
           (list (lambda (beg end old)
                   (push (list 'after beg end old) events)))))
      (insert "X")
      (should (equal (buffer-string) "abXc"))
      (should (= (point) 4))
      (should (= (point-min) 1))
      (should (= (point-max) 5))
      (should (equal (nreverse events)
                     '((before 2 2) (after 2 4 0)))))))

(ert-deftest nelisp-public-insert-direct-change/before-hook-buffer-switch ()
    (let* ((origin (generate-new-buffer " *insert-direct-origin*"))
           (other (generate-new-buffer " *insert-direct-other*")))
    (unwind-protect
        (progn
          (with-current-buffer origin (insert "ab") (goto-char 2))
          (with-current-buffer other (insert "xy") (goto-char 2))
          (with-current-buffer origin
            (let* ((before-change-functions
                   (list (lambda (_beg _end) (set-buffer other)))))
              (insert "N"))
            (should (eq (current-buffer) other))
            (should (equal (buffer-string) "xNy")))
          (with-current-buffer origin
            (should (equal (buffer-string) "ab")))
          (with-current-buffer other
            (should (equal (buffer-string) "xNy"))))
      (when (buffer-live-p origin) (kill-buffer origin))
      (when (buffer-live-p other) (kill-buffer other)))))

(ert-deftest nelisp-public-insert-direct-change/reentrant-hook-install-and-live-after-hook ()
  (with-temp-buffer
    (let* ((events nil) (entered nil)
          (before-change-functions
           (list (lambda (_beg _end)
                   (push 'before events)
                   (unless entered
                     (setq entered t)
                     (setq after-change-functions
                           (list (lambda (&rest _args) (push 'after events))))
                     (insert "N"))))))
      (insert "O")
      (should (equal (buffer-string) "NO"))
      (let ((transcript (reverse events)))
        (princ (format "REENTRANT-EVENTS %S\n" transcript))
        (should (equal transcript '(before after)))))))

(ert-deftest nelisp-public-insert-direct-change/errors-before-original-and-after ()
  (with-temp-buffer
    (let ((before-change-functions (list (lambda (&rest _) (error "before failure"))))
          (after-change-functions nil))
      (should-error (insert "A"))
      (should (equal (buffer-string) "")))
    (let* ((events nil)
          (before-change-functions
           (list (lambda (&rest _) (push 'before events))))
          (after-change-functions
           (list (lambda (&rest _) (push 'after events)))))
      (should-error (insert "A" nil "B") :type 'wrong-type-argument)
      (should (equal (buffer-string) "A"))
      (should (equal (nreverse events) '(before after))))
    (let ((after-change-functions (list (lambda (&rest _) (error "after failure")))))
      (should-error (insert "Z"))
      (should (equal (buffer-string) "AZ")))))

(ert-deftest nelisp-public-insert-direct-change/original-error-skips-post-hook ()
  (skip-unless (emacs-buffer-builtins--standalone-p))
  (with-temp-buffer
    (let* ((events nil)
           (orig-called nil)
           (before-change-functions
            (list (lambda (&rest _) (push 'before events))))
           (after-change-functions
            (list (lambda (&rest _) (push 'after events))))
           (orig (lambda (_arg)
                   (setq orig-called t)
                   (signal 'nelisp-public-insert-direct-change-test-orig-error
                           nil))))
      (should-error
       (emacs-buffer-builtins--public-insert-each orig '("A"))
       :type 'nelisp-public-insert-direct-change-test-orig-error)
      (should orig-called)
      (should (equal (buffer-string) ""))
      (should (equal (nreverse events) '(before))))))

(ert-deftest nelisp-public-insert-direct-change/interval-overlay-and-combined-notifications ()
  (with-temp-buffer
    (let ((nelisp-public-insert-direct-change--events nil)
          (after-change-functions
           (list (lambda (&rest _) (push 'after-change
                                        nelisp-public-insert-direct-change--events))))
          (ov nil))
      (insert "ab")
      (put-text-property 1 2 'insert-behind-hooks
                         '(nelisp-public-insert-direct-change--interval-behind))
      (put-text-property 2 3 'insert-in-front-hooks
                         '(nelisp-public-insert-direct-change--interval-front))
      (setq ov (make-overlay 2 2))
      (overlay-put ov 'insert-in-front-hooks
                   '(nelisp-public-insert-direct-change--overlay-hook))
      (setq nelisp-public-insert-direct-change--events nil)
      (unwind-protect
          (progn
            (goto-char 2)
            (insert "X")
            (should (equal (buffer-string) "aXb"))
            (should (equal (nreverse nelisp-public-insert-direct-change--events)
                           '(overlay-before after-change overlay-after
                             (behind 2 3) (front 2 3)))))
        (when (overlayp ov) (delete-overlay ov))))))

(ert-deftest nelisp-public-insert-direct-change/combined-after-change-pending ()
  (with-temp-buffer
    (let* ((events nil)
          (after-change-functions
           (list (lambda (&rest args) (push args events)))))
      (combine-after-change-calls
        (insert "1")
        (insert "2"))
      (should (equal (buffer-string) "12"))
      (should (= (length events) 1)))))

(ert-deftest nelisp-public-insert-direct-change/inhibit-modification-hooks ()
  (with-temp-buffer
    (let* ((events nil)
          (before-change-functions (list (lambda (&rest _) (push 'before events))))
          (after-change-functions (list (lambda (&rest _) (push 'after events)))))
      (let ((inhibit-modification-hooks t))
        (insert "A" "B"))
      (should (equal (buffer-string) "AB"))
      (should-not events))))

(provide 'nelisp-public-insert-direct-change-test)
;;; nelisp-public-insert-direct-change-test.el ends here
