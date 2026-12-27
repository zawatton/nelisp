;;; format-message-buffer-test.el --- coverage -*- lexical-binding: t; -*-

(require 'ert)

(defun nelisp--message-quoting-style () 'straight)
(defun nelisp--message-quote-template (template _style) template)

(defun cxman1-format-find-definition (form name)
  (cond ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
        ((consp form) (or (cxman1-format-find-definition (car form) name)
                          (cxman1-format-find-definition (cdr form) name)))))

(let ((source (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                (file-name-directory (or load-file-name buffer-file-name)))))
  (with-temp-buffer
    (insert-file-contents source)
    (let (form found)
      (condition-case nil
          (while (not found)
            (setq form (read (current-buffer)))
            (setq found (cxman1-format-find-definition form 'format-message)))
        (end-of-file nil))
      (unless found (error "format-message definition not found"))
      (eval found))))

(ert-deftest format-message-buffer/%s-uses-buffer-name ()
  (let ((buffer (current-buffer)))
    (should (equal (format-message "buffer:%s" buffer)
                   (concat "buffer:" (buffer-name buffer))))))

(ert-deftest format-message-buffer/%S-keeps-prin1-and-percent-escape ()
  (let ((buffer (current-buffer)))
    (should (equal (format-message "%%/%S" buffer)
                   (format "%%/%S" buffer)))))

(ert-deftest format-message-buffer/empty-and-wrong-type ()
  (should (equal (format-message "") ""))
  (should-error (format-message 7) :type 'wrong-type-argument))

(provide 'format-message-buffer-test)
