;;; emacs-ielm-test.el --- ERT tests for emacs-ielm  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Code:

(require 'ert)
(require 'emacs-ielm)
(require 'ielm)

(defmacro emacs-ielm-test--with-clean-ielm (&rest body)
  "Run BODY with a fresh `*emacs-ielm*' buffer and empty module state."
  (declare (indent 0) (debug (body)))
  `(let ((emacs-ielm--state (make-hash-table :test 'eq :weakness nil)))
     (when (get-buffer emacs-ielm-buffer-name)
       (kill-buffer (get-buffer emacs-ielm-buffer-name)))
     (unwind-protect
         (progn ,@body)
       (when (get-buffer emacs-ielm-buffer-name)
         (kill-buffer (get-buffer emacs-ielm-buffer-name))))))

(defun emacs-ielm-test--buffer-string ()
  "Return the full contents of the active emacs-ielm buffer."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun emacs-ielm-test--current-input ()
  "Return the current editable input in the active emacs-ielm buffer."
  (buffer-substring-no-properties (emacs-ielm--input-start) (point-max)))

(ert-deftest inferior-emacs-lisp-mode-map-is-canonical ()
  (should (keymapp emacs-ielm-mode-map))
  (dolist (key '("RET" "M-p" "M-n" "C-c C-l"))
    (let ((command (lookup-key emacs-ielm-mode-map (kbd key))))
      (should (functionp command))
      (should (commandp command))
      (should-not (symbolp command)))))

(ert-deftest emacs-ielm-test/loading-does-not-replace-gnu-commands-or-add-aliases ()
  (let* ((source (locate-library "emacs-ielm"))
         (public (mapcar (lambda (name) (cons name (symbol-function name)))
                         '(ielm ielm-return)))
         (private-public-names '(ielm-mode ielm-previous-input
                                 ielm-next-input ielm-clear-buffer))
         (old-private (mapcar (lambda (name)
                                (cons name (and (fboundp name)
                                                (symbol-function name))))
                              private-public-names))
         (old-repr (and (fboundp 'nelisp--repr)
                        (symbol-function 'nelisp--repr))))
    (unwind-protect
        (progn
          (fset 'nelisp--repr (lambda (&rest _) nil))
          (load source nil 'nomessage)
          (dolist (entry public)
            (should (eq (cdr entry) (symbol-function (car entry)))))
          (dolist (name private-public-names)
            (should-not (fboundp name))))
      (dolist (entry public)
        (fset (car entry) (cdr entry)))
      (dolist (entry old-private)
        (if (cdr entry)
            (fset (car entry) (cdr entry))
          (when (fboundp (car entry)) (fmakunbound (car entry)))))
      (if old-repr
          (fset 'nelisp--repr old-repr)
        (when (fboundp 'nelisp--repr) (fmakunbound 'nelisp--repr))))))

(ert-deftest emacs-ielm-test/loading-leaves-non-gnu-command-names-unbound ()
  (let* ((source (locate-library "emacs-ielm"))
         (names '(ielm-mode ielm-previous-input ielm-next-input ielm-clear-buffer))
         (saved (mapcar (lambda (name)
                          (cons name (and (fboundp name) (symbol-function name))))
                        names))
         (old-repr (and (fboundp 'nelisp--repr)
                        (symbol-function 'nelisp--repr))))
    (unwind-protect
        (progn
          (dolist (name names) (when (fboundp name) (fmakunbound name)))
          (fset 'nelisp--repr (lambda (&rest _) nil))
          (load source nil 'nomessage)
          (dolist (name names)
            (should-not (fboundp name))))
      (dolist (entry saved)
        (if (cdr entry)
            (fset (car entry) (cdr entry))
          (when (fboundp (car entry)) (fmakunbound (car entry)))))
      (if old-repr
          (fset 'nelisp--repr old-repr)
        (when (fboundp 'nelisp--repr) (fmakunbound 'nelisp--repr))))))

(ert-deftest emacs-ielm-test/private-runtime-entries-are-not-commands ()
  (dolist (name '(emacs-ielm emacs-ielm-mode emacs-ielm-input-handler
                  emacs-ielm-previous-input emacs-ielm-next-input
                  emacs-ielm-clear-buffer))
    (should-not (interactive-form name))
    (should-not (commandp name))))

(ert-deftest ielm-creates-buffer-with-prompt ()
  (emacs-ielm-test--with-clean-ielm
    (let ((buffer (emacs-ielm)))
      (should (buffer-live-p buffer))
      (should (equal emacs-ielm-buffer-name (buffer-name buffer)))
      (with-current-buffer buffer
        (should (eq major-mode 'emacs-ielm-mode))
        (should (string-suffix-p emacs-ielm-prompt
                                 (emacs-ielm-test--buffer-string)))))))

(ert-deftest ielm-evaluates-and-prints-result ()
  (emacs-ielm-test--with-clean-ielm
    (with-current-buffer (emacs-ielm)
      (goto-char (point-max))
      (insert "(+ 1 2)\n")
      (emacs-ielm-input-handler)
      (should (equal (concat emacs-ielm-prompt "(+ 1 2)\n3\n" emacs-ielm-prompt)
                     (emacs-ielm-test--buffer-string)))
      (should (equal '("(+ 1 2)") (emacs-ielm--history))))))

(ert-deftest ielm-handles-error-and-returns-to-prompt ()
  (emacs-ielm-test--with-clean-ielm
    (with-current-buffer (emacs-ielm)
      (goto-char (point-max))
      (insert "(foo)\n")
      (emacs-ielm-input-handler)
      (let ((contents (emacs-ielm-test--buffer-string)))
        (should (string-match-p (regexp-quote "(foo)\n") contents))
        (should (string-match-p "foo" contents))
        (should (string-suffix-p emacs-ielm-prompt contents))))))

(ert-deftest ielm-history-recall-with-m-p ()
  (emacs-ielm-test--with-clean-ielm
    (with-current-buffer (emacs-ielm)
      (goto-char (point-max))
      (insert "(+ 1 2)\n")
      (emacs-ielm-input-handler)
      (insert "(* 3 4)\n")
      (emacs-ielm-input-handler)
      (emacs-ielm-previous-input)
      (should (equal "(* 3 4)" (emacs-ielm-test--current-input)))
      (emacs-ielm-previous-input)
      (should (equal "(+ 1 2)" (emacs-ielm-test--current-input))))))

(ert-deftest ielm-reset-clears-history ()
  (emacs-ielm-test--with-clean-ielm
    (with-current-buffer (emacs-ielm)
      (goto-char (point-max))
      (insert "(+ 1 2)\n")
      (emacs-ielm-input-handler)
      (should (equal '("(+ 1 2)") (emacs-ielm--history)))
      (emacs-ielm-clear-buffer)
      (should (equal emacs-ielm-prompt (emacs-ielm-test--buffer-string)))
      (should (null (emacs-ielm--history)))
      (emacs-ielm-previous-input)
      (should (equal "" (emacs-ielm-test--current-input))))))

(ert-deftest ielm-history-m-n-returns-to-empty-input ()
  (emacs-ielm-test--with-clean-ielm
    (with-current-buffer (emacs-ielm)
      (goto-char (point-max))
      (insert "(+ 1 2)\n")
      (emacs-ielm-input-handler)
      (emacs-ielm-previous-input)
      (should (equal "(+ 1 2)" (emacs-ielm-test--current-input)))
      (emacs-ielm-next-input)
      (should (equal "" (emacs-ielm-test--current-input))))))

(ert-deftest emacs-ielm-test/anonymous-key-commands-evaluate-history-and-clear ()
  (emacs-ielm-test--with-clean-ielm
    (with-current-buffer (emacs-ielm)
      (goto-char (point-max))
      (insert "(+ 2 3)")
      (call-interactively (lookup-key emacs-ielm-mode-map (kbd "RET")))
      (should (string-match-p (regexp-quote "5\n")
                              (emacs-ielm-test--buffer-string)))
      (insert "(* 4 5)")
      (call-interactively (lookup-key emacs-ielm-mode-map (kbd "M-p")))
      (should (equal "(+ 2 3)" (emacs-ielm-test--current-input)))
      (call-interactively (lookup-key emacs-ielm-mode-map (kbd "M-n")))
      (should (equal "" (emacs-ielm-test--current-input)))
      (call-interactively (lookup-key emacs-ielm-mode-map (kbd "C-c C-l")))
      (should (equal emacs-ielm-prompt (emacs-ielm-test--buffer-string)))
      (should-not (emacs-ielm--history)))))

(provide 'emacs-ielm-test)

;;; emacs-ielm-test.el ends here
