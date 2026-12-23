;;; par-type1.el --- typing command parity -*- lexical-binding: t; -*-

(require 'abbrev)

(defvar par-type1-log nil)

(defun par-type1-note ()
  (push (list (point) last-command-event) par-type1-log))

(defun par-type1-suppress-insertion ()
  (push 'abbrev-hook par-type1-log)
  t)

(put 'par-type1-suppress-insertion 'no-self-insert t)

(defun par-type1-fill ()
  (push (list 'fill (point)) par-type1-log)
  nil)

(defun par-type1-advise (old &rest args)
  (push 'advice par-type1-log)
  (apply old args))

(defun par-type1-case (name setup run)
  (with-temp-buffer
    (buffer-enable-undo)
    (insert "abc")
    (goto-char 4)
    (setq buffer-undo-list nil)
    (let ((par-type1-log nil)
          (last-command-event ?x)
          (current-prefix-arg nil)
          (prefix-arg nil)
          (post-self-insert-hook nil)
          (undo-auto--this-command-amalgamating nil))
      (funcall setup)
      (string-match "\\(x\\)" "ax")
      (let* ((result (condition-case e (funcall run)
                       (error (list (car e) (cdr e)))))
             (matches (match-data)))
        (prin1 (list name result (buffer-string) (point)
                     last-command-event undo-auto--this-command-amalgamating
                     matches (reverse par-type1-log)))
        (terpri)))))

(par-type1-case 'interactive #'ignore
                (lambda () (call-interactively 'self-insert-command)))
(par-type1-case 'execute #'ignore
                (lambda () (command-execute 'self-insert-command)))
(par-type1-case 'explicit #'ignore
                (lambda () (self-insert-command 1 ?あ)))
(par-type1-case 'prefix (lambda () (setq current-prefix-arg 3 prefix-arg 3))
                (lambda () (call-interactively 'self-insert-command)))
(par-type1-case 'zero
                (lambda () (add-hook 'post-self-insert-hook #'par-type1-note nil t))
                (lambda () (self-insert-command 0)))
(par-type1-case 'negative #'ignore (lambda () (self-insert-command -1 ?q)))
(par-type1-case 'bad-count #'ignore (lambda () (self-insert-command "bad" ?q)))
(par-type1-case 'local-hook
                (lambda () (setq-local post-self-insert-hook '(par-type1-note)))
                (lambda () (self-insert-command 1)))
(par-type1-case 'local-and-default-hook
                (lambda ()
                  (setq-default post-self-insert-hook '(par-type1-note))
                  (setq-local post-self-insert-hook '(par-type1-note t)))
                (lambda ()
                  (unwind-protect (self-insert-command 1)
                    (set-default 'post-self-insert-hook nil))))
(par-type1-case 'abbrev
                (lambda ()
                  (setq-local local-abbrev-table (make-abbrev-table))
                  (define-abbrev local-abbrev-table "abc" "ABCD")
                  (setq-local abbrev-mode t))
                (lambda () (self-insert-command 1 ?\s)))
(par-type1-case 'abbrev-off
                (lambda ()
                  (setq-local local-abbrev-table (make-abbrev-table))
                  (define-abbrev local-abbrev-table "abc" "ABCD")
                  (setq-local abbrev-mode nil))
                (lambda () (self-insert-command 1 ?\s)))
(par-type1-case 'abbrev-suppresses-insertion
                (lambda ()
                  (setq-local local-abbrev-table (make-abbrev-table))
                  (define-abbrev local-abbrev-table "abc" "ABCD"
                    #'par-type1-suppress-insertion)
                  (setq-local abbrev-mode t))
                (lambda () (self-insert-command 1 ?\s)))
(defun par-type1-abbrev-property-only ()
  (put-text-property 1 2 'face 'bold)
  nil)

(par-type1-case 'abbrev-property-change
                (lambda () (setq-local abbrev-mode t))
                (lambda ()
                  (let ((old (symbol-function 'expand-abbrev)))
                    (unwind-protect
                        (progn
                          (fset 'expand-abbrev #'par-type1-abbrev-property-only)
                          (self-insert-command 1 ?\s))
                      (fset 'expand-abbrev old)))))
(par-type1-case 'auto-fill
                (lambda () (setq-local auto-fill-function #'par-type1-fill))
                (lambda () (self-insert-command 1 ?\s)))
(par-type1-case 'overwrite
                (lambda ()
                  (goto-char 2)
                  (setq-local overwrite-mode 'overwrite-mode-binary))
                (lambda () (self-insert-command 1)))
(par-type1-case 'overwrite-at-end
                (lambda () (setq-local overwrite-mode 'overwrite-mode-binary))
                (lambda () (self-insert-command 1)))
(par-type1-case 'insert-in-middle (lambda () (goto-char 2))
                (lambda () (self-insert-command 1)))
(par-type1-case 'auto-fill-nontrigger
                (lambda () (setq-local auto-fill-function #'par-type1-fill))
                (lambda () (self-insert-command 1)))
(par-type1-case 'read-only (lambda () (setq buffer-read-only t))
                (lambda ()
                  (condition-case e (self-insert-command 1)
                    (error (car e)))))
(par-type1-case 'advice #'ignore
                (lambda ()
                  ;; GNU with native compilation builds a trampoline here.
                  (save-match-data
                    (advice-add 'self-insert-command :around #'par-type1-advise))
                  (unwind-protect (command-execute 'self-insert-command)
                    (advice-remove 'self-insert-command #'par-type1-advise))))
(par-type1-case 'redefinition #'ignore
                (lambda ()
                  (let ((old (symbol-function 'self-insert-command)))
                    (unwind-protect
                        (progn
                          (fset 'self-insert-command
                                (lambda (n) (interactive "p") (insert (make-string n ?r))))
                          (call-interactively 'self-insert-command))
                      (fset 'self-insert-command old)))))
