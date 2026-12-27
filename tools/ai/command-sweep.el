;;; command-sweep.el --- bounded command observations -*- lexical-binding:t -*-
;; Run with --eval '(command-sweep-main)' after loading this file.
(require 'cl-lib)
(require 'subr-x)
(when (and (fboundp 'nelisp-ec-buffer-p) load-file-name)
  (load-file (expand-file-name "../../packages/emacs-lib-core/src/emacs-fns.el"
                               (file-name-directory load-file-name))))


(defvar command-sweep-time-limit 3)
(defvar command-sweep-text "alpha beta\ngamma delta\n")
(defvar command-sweep-mode 'text-mode)
(defvar command-sweep-prefix nil)
(defvar command-sweep-input nil)
(defvar command-sweep-minibuffer-answers nil)
(defvar command-sweep--answer-queue nil)
(defvar command-sweep--defer-prompts nil)
(defvar command-sweep--deferred-prompts nil)

(defun command-sweep--answer (default)
  (if command-sweep--answer-queue
      (prog1 (car command-sweep--answer-queue)
        (setq command-sweep--answer-queue (cdr command-sweep--answer-queue)))
    default))

(defun command-sweep--read-env (name default)
  (let ((raw (getenv name)))
    (if raw
        (condition-case nil
            (car (read-from-string raw))
          (error default))
      default)))

(defun command-sweep--eligible-p (sym)
  (and (commandp sym)
       (not (get sym 'command-sweep-skip))))

(defun command-sweep--symbols ()
  (let (out)
    (mapatoms (lambda (s) (when (command-sweep--eligible-p s) (push s out))))
    (sort out (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

(defun command-sweep--prompt-answer (args default &optional blank-line)
  (let ((prompt (car args)))
    (when (stringp prompt)
      (let ((output
             (concat prompt
                     (if (and (> (length prompt) 0)
                              (eq (aref prompt (1- (length prompt))) ?\n))
                         "\n" "")
                     (if blank-line "\n\n" ""))))
        (if command-sweep--defer-prompts
            (push output command-sweep--deferred-prompts)
          (princ output))))
    (command-sweep--answer default)))

(defun command-sweep--prepare-scratch ()
  "Prepare scratch and a valid buffer answer for interactive buffer reads."
  (when (get-buffer "*scratch*")
    (with-current-buffer "*scratch*"
      (when (and (eq major-mode 'fundamental-mode)
                 (fboundp 'lisp-interaction-mode))
        (lisp-interaction-mode))))
  ;; The harness's default prepared answer for `read-buffer' is "a".  Make it
  ;; a valid completion on both runtimes so this exercises the command itself.
  (get-buffer-create "a")
  ;; Batch GNU starts with its message log buffer, which can be the selected
  ;; alternate after a command kills the fixture buffer.
  (with-current-buffer (get-buffer-create "*Messages*")
    (unless (eq major-mode 'messages-buffer-mode)
      (setq major-mode 'messages-buffer-mode))))

(defun command-sweep--command-text (name default-text)
  "Return prepared text for NAME, preserving DEFAULT-TEXT otherwise."
  (if (string-prefix-p "ebnf-" name)
      "start = \"a\".\n"
    default-text))

(defun command-sweep--command-file-path (name)
  "Return a unique sandbox temporary path for NAME."
  (format "/tmp/cxcmd-file-%s" name))

(defun command-sweep--child (name)
  (let* ((sym (intern name))
         (initial-match-data nil)
         (command-sweep--defer-prompts nil)
         (command-sweep--deferred-prompts nil)
         (messages nil)
         (err nil)
         (directory-fixture nil)
         (buf (get-buffer-create "*command-sweep*"))
         (target (get-buffer-create "*command-sweep-target*"))
         (mode (getenv "COMMAND_SWEEP_MODE")))
    (when mode (setq command-sweep-mode (intern mode)))
    (let ((text (getenv "COMMAND_SWEEP_TEXT")))
      (when text (setq command-sweep-text text)))
    (when (equal name "eval-last-sexp")
      (setq command-sweep-mode 'emacs-lisp-mode
            command-sweep-text "(+ 1 2)\n")
      (setenv "COMMAND_SWEEP_POINT" "8"))
    (when (equal name "edebug-defun")
      (setq command-sweep-mode 'emacs-lisp-mode
            command-sweep-text "(defun cxcmd1-edebug-test () 1)\n")
      (setenv "COMMAND_SWEEP_POINT" "2"))
    (setq command-sweep-prefix
          (command-sweep--read-env "COMMAND_SWEEP_PREFIX" command-sweep-prefix)
          command-sweep-input
          (command-sweep--read-env "COMMAND_SWEEP_INPUT" command-sweep-input)
          command-sweep-minibuffer-answers
          (command-sweep--read-env "COMMAND_SWEEP_ANSWERS" command-sweep-minibuffer-answers))
    ;; `multi-occur' reads buffer names until an empty answer, then a regexp.
    (when (equal name "multi-occur")
      (setq command-sweep-mode 'text-mode
            command-sweep-minibuffer-answers
            '("*command-sweep-target*" "" "a")))
    (when (equal name "file-cache-add-directory-using-find")
      (setq directory-fixture (make-temp-file "cxcmd1-filecache-" t)
            command-sweep-minibuffer-answers (list directory-fixture)))
    (when (member name '("outlineify-sticky" "outlinify-sticky"
                         "allout-outlinify-sticky"))
      (setq command-sweep-text "* Topic\n"))
    (when (string-prefix-p "ebnf-" name)
      (setq command-sweep-text
            (command-sweep--command-text name command-sweep-text))
      (let ((gnu-source (getenv "GNU_SRC")))
        (when gnu-source
          (add-to-list 'load-path
                       (expand-file-name "lisp/progmodes" gnu-source))))
      (with-temp-file (command-sweep--command-file-path name)
        (insert command-sweep-text))
      (cond
       ((member name '("ebnf-apply-style" "ebnf-delete-style" "ebnf-find-style"
                       "ebnf-push-style" "ebnf-reset-style"))
        (setq command-sweep-input nil
              command-sweep-minibuffer-answers '("default")))
       ((equal name "ebnf-insert-style")
        (setq command-sweep-input nil
              command-sweep-minibuffer-answers
              (if (fboundp 'nelisp-ec-buffer-p)
                  '("cx-style" "default" "nil")
                '("nil"))))
       ((equal name "ebnf-merge-style")
        (setq command-sweep-input nil
              command-sweep-minibuffer-answers '("default" "nil")))))
    (with-current-buffer target (erase-buffer))
    (command-sweep--prepare-scratch)
    (with-current-buffer buf
      (erase-buffer)
      (insert command-sweep-text)
      (set-window-buffer (selected-window) buf)
      (if (string-prefix-p "isearch-" name)
          (progn
            (set-window-buffer (selected-window) buf)
            (goto-char (point-min))
            (isearch-mode t nil nil nil))
        (funcall (if (and (symbolp command-sweep-mode) (fboundp command-sweep-mode))
                     command-sweep-mode 'text-mode)) )
      (goto-char (min (point-max)
                      (command-sweep--read-env "COMMAND_SWEEP_POINT" (point-min))))
      (set-mark (min (point-max)
                     (command-sweep--read-env
                      "COMMAND_SWEEP_MARK" (+ (point-min) 5))))
      (setq mark-active t)
      (when (string-prefix-p "isearch-" name)
        (setq search-ring '("alpha" "beta")
              search-ring-update t
              isearch-string "alpha")
        (isearch-update)
        (setq initial-match-data (match-data t)))
      (setq unread-command-events (append command-sweep-input nil))
      (set-match-data nil)
      (let ((current-prefix-arg command-sweep-prefix)
            (prefix-arg command-sweep-prefix)
            (user-full-name "Command Sweep")
            (user-mail-address "command-sweep@example.invalid")
            (command-sweep--answer-queue
             (copy-sequence command-sweep-minibuffer-answers))
            (inhibit-message nil))
        (let ((message-buffer (get-buffer "*Messages*")))
          (when message-buffer
            (with-current-buffer message-buffer
              (let ((inhibit-read-only t)) (erase-buffer)))))
        (condition-case e
            (let ((message-log-max t)
                  (old-message (symbol-function 'message)))
              (cl-letf (((symbol-function 'message)
                         (lambda (fmt &rest args)
                           (save-match-data
                             (push (substring-no-properties
                                   (apply #'format-message fmt args)) messages)
                             (when old-message (apply old-message fmt args)))))
                        ((symbol-function 'save-buffers-kill-emacs)
                         (if (equal name "restart-emacs")
                             (lambda (&rest _args) nil)
                           (symbol-function 'save-buffers-kill-emacs)))
                        ((symbol-function 'read-face-name)
                         (lambda (&rest args)
                           (let ((value (command-sweep--prompt-answer args (cadr args))))
                             (if (and (stringp value) (not (string-empty-p value)))
                                 (intern value)
                               value))))
                        ((symbol-function 'read-face-attribute)
                         (lambda (face attribute &optional frame)
                           (face-attribute face attribute frame)))
                        ((symbol-function 'completing-read)
                         (lambda (prompt _collection &optional _predicate _require-match
                                        _initial-input _history default _inherit-input-method)
                           (let ((command-sweep--defer-prompts t))
                             (command-sweep--prompt-answer
                              (list prompt) (if (consp default) (car default) default)))))
                        ((symbol-function 'read-string)
                         (lambda (&rest args)
                           (let ((command-sweep--defer-prompts t))
                             (command-sweep--prompt-answer args "a"))))
                        ((symbol-function 'read-number)
                         (lambda (&rest args)
                           (command-sweep--prompt-answer args 1)))
                        ((symbol-function 'read-minibuffer)
                         (lambda (&rest args)
                           (car (read-from-string
                                 (command-sweep--prompt-answer args "a")))))
                        ((symbol-function 'read-from-minibuffer)
                         (lambda (&rest args)
                           (let ((command-sweep--defer-prompts t))
                             (command-sweep--prompt-answer
                              args "a"
                              (and (stringp (car args))
                                   (string-prefix-p "I-search" (car args)))))))
                        ((symbol-function 'read-file-name)
                         (lambda (&rest args)
                           (let ((path (command-sweep--command-file-path name)))
                             (if (and (string-prefix-p "ebnf-" name)
                                      (string-suffix-p "-file" name))
                                 (progn
                                        (command-sweep--answer path))
                               (command-sweep--prompt-answer args path)))))
                        ((symbol-function 'read-directory-name)
                         (lambda (&rest args)
                           (command-sweep--prompt-answer args "/tmp/")))
                        ((symbol-function 'read-buffer)
                         (lambda (&rest args)
                           (save-match-data
                             (let* ((prompt (car args))
                                  (default (cadr args))
                                  (default-name (cond ((bufferp default) (buffer-name default))
                                                      ((and (stringp default) (get-buffer default)) default)))
                                  (buffer-prompt
                                   (if (and (= (length args) 3)
                                            default-name
                                            (not
                                             (let ((suffix
                                                    (concat "(default " default-name "): ")))
                                               (and (>= (length prompt) (length suffix))
                                                    (equal suffix
                                                           (substring prompt
                                                                      (- (length prompt)
                                                                         (length suffix))))))))
                                       (concat (string-remove-suffix ": " prompt)
                                               " (default " default-name "): ")
                                     prompt)))
                             (let ((command-sweep--defer-prompts t))
                               (command-sweep--prompt-answer
                                (cons buffer-prompt (cdr args))
                                "*command-sweep-target*"))))))
                        ((symbol-function 'read-face-name)
                         (lambda (&rest _args) 'default))
                        ((symbol-function 'yes-or-no-p)
                         (lambda (&rest _args) (command-sweep--answer t)))
                        ((symbol-function 'y-or-n-p)
                         (lambda (&rest _args) (command-sweep--answer t)))
                        ((symbol-function 'completing-read)
                         (lambda (&rest args) (command-sweep--prompt-answer args "a")))
                        ((symbol-function 'read-command)
                         (lambda (&rest args)
                           (intern (command-sweep--prompt-answer args "ignore"))))
                        ((symbol-function 'read-variable)
                         (lambda (&rest args)
                           (intern (let ((command-sweep--defer-prompts t))
                                     (command-sweep--prompt-answer args "fill-column")))))
                        ((symbol-function 'read-function)
                         (lambda (&rest args)
                           (intern (command-sweep--prompt-answer args "ignore"))))
                        ((symbol-function 'read-symbol)
                         (lambda (&rest _args) (intern (command-sweep--answer "a"))))
                        ((symbol-function 'read-coding-system)
                         (lambda (&rest args) (intern (command-sweep--prompt-answer args "utf-8"))))
                        ((symbol-function 'read-key-sequence)
                         (lambda (&rest _args)
                           (if command-sweep-input (vconcat command-sweep-input) [?a])))
                        ((symbol-function 'read-key-sequence-vector)
                         (lambda (&rest _args)
                           (if command-sweep-input (vconcat command-sweep-input) [?a])))
                        ((symbol-function 'read-char)
                         (lambda (&rest args)
                           (let ((command-sweep--defer-prompts t))
                             (command-sweep--prompt-answer args ?a t))))
                        ((symbol-function 'read-char-choice)
                         (lambda (&rest args)
                           (let ((command-sweep--defer-prompts t))
                             (command-sweep--prompt-answer args ?a t))))
                        ((symbol-function 'read-event)
                         (lambda (&rest args)
                           (let ((command-sweep--defer-prompts t))
                             (command-sweep--prompt-answer args ?a t)))))
                (let* ((spec (cadr (interactive-form sym)))
                       (input command-sweep-input))
                  (when (and (stringp spec)
                             (string-match-p "\\`[*@^]*c" spec))
                    (setq unread-command-events
                          (list (cond
                                 ((and (stringp input) (> (length input) 0))
                                  (aref input 0))
                                 ((and (vectorp input) (> (length input) 0))
                                  (aref input 0))
                                 ((consp input) (car input))
                                 (t ?a))))))
                (let* ((spec (cadr (interactive-form sym)))
                       (input command-sweep-input))
                  (when (and (stringp spec)
                             (string-match-p "\\`[*@^]*[kK]" spec))
                    (setq unread-command-events
                          (or (append input nil) (list ?a)))))
                (let* ((interactive-spec (cadr (interactive-form sym)))
                       (interactive-lines (and (stringp interactive-spec)
                                               (split-string interactive-spec "\n")))
                       (first-line (car interactive-lines))
                       (has-key-code (and first-line (> (length first-line) 0)
                                          (memq (aref first-line 0) (list ?k ?K))))
                       (has-command-code
                        (cl-some (lambda (line)
                                   (and (> (length line) 0)
                                        (memq (aref line 0) (list ?C ?a))))
                                 interactive-lines)))
                  (when has-command-code
                    (setq unread-command-events
                          (append (if has-key-code
                                      (or (append command-sweep-input nil) (list ?a)))
                                  (append (string-to-list "ignore") (list ?\r))))))
                (command-sweep--prepare-interactive-input sym)
                (command-sweep--prepare-two-buffer-input sym)
                (command-sweep--prepare-character-string-input sym)
                (command-sweep--prepare-region-input sym)
                (command-sweep--prepare-timer-input sym)
                nil
                (command-sweep--prepare-cancel-function-timers sym)
                (when (eq sym 'self-insert-command)
                  (setq last-command-event ?a))
                (set-match-data initial-match-data)
                (command-sweep--call-interactively sym)
                (command-sweep--run-exit-hooks)
                (when (null messages)
                  (let ((message-buffer (get-buffer "*Messages*")))
                    (when message-buffer
                      (let ((logged (with-current-buffer message-buffer
                                      (buffer-string))))
                        (when (> (length logged) 0)
                          (push (substring-no-properties
                                 (if (eq (aref logged (1- (length logged))) ?\n)
                                     (substring logged 0 -1)
                                   logged))
                                messages))))))))
          (quit (setq err (error-message-string e)))
          (error (setq err (error-message-string e)))))
      (when (and directory-fixture (file-directory-p directory-fixture))
        (delete-directory directory-fixture t))
      (dolist (prompt (nreverse command-sweep--deferred-prompts))
        (princ prompt))
      (princ (format "NAME %s\nTEXT %S\nPOINT %S\nMARK %S\nKILL %S\nMESSAGES %S\nMATCH %S\nMODE %S\nVARS %S\nERROR %S\n"
                     name (buffer-substring-no-properties (point-min) (point-max))
                     (point) (mark t)
                     (and kill-ring (car kill-ring))
                     (nreverse messages) (match-data t)
                     major-mode
                     (list case-fold-search fill-column tab-width indent-tabs-mode
                           sentence-end-double-space comment-start comment-end
                           paragraph-start paragraph-separate)
                     err)))))

(defun command-sweep--prepare-two-buffer-input (sym)
  "Prepare interactive specs that read a base buffer and a new name."
  (let* ((spec (cadr (interactive-form sym)))
         (lines (and (stringp spec) (split-string spec "\n"))))
    (when (and (= (length lines) 2)
               (> (length (car lines)) 0)
               (> (length (cadr lines)) 0)
               (eq (aref (car lines) 0) ?b)
               (eq (aref (cadr lines) 0) ?B))
      (put sym 'interactive-form
           `(interactive
             (list (command-sweep--prepared-buffer-read
                    ,(substring (car lines) 1) (current-buffer))
                   (command-sweep--prepared-buffer-read
                    ,(substring (cadr lines) 1) (other-buffer (current-buffer)))))))))

(defun command-sweep--prepare-character-string-input (sym)
  "Prepare a character prompt followed by a prompt formatted with it."
  (let* ((spec (cadr (interactive-form sym)))
         (lines (and (stringp spec) (split-string spec "\n")))
         (first (car lines))
         (second (cadr lines)))
    (when (and (= (length lines) 2)
               (> (length first) 0)
               (> (length second) 0)
               (eq (aref first 0) ?c)
               (eq (aref second 0) ?s)
               (string-match-p "%s" (substring second 1)))
      (put sym 'interactive-form
           `(interactive
             (list (command-sweep--prompt-answer (list ,(substring first 1)) ?a)
                   (command-sweep--prompt-answer
                    (list ,(format (substring second 1) "a")) "a")))))))

(defun command-sweep--prepare-region-input (sym)
  "Prepare prefix plus active-region interactive specs."
  (let* ((spec (cadr (interactive-form sym)))
         (lines (and (stringp spec) (split-string spec "\n"))))
    (when (and (= (length lines) 2)
               (equal (car lines) "P")
               (equal (cadr lines) "R"))
      (put sym 'interactive-form
           `(interactive
             (list current-prefix-arg
                   (and (use-region-p) (copy-marker (region-beginning)))
                   (and (use-region-p) (copy-marker (region-end)))))))))

(defun command-sweep--prepare-timer-input (sym)
  "Prepare timer command prompts with a zero delay and harmless function."
  (when (memq sym '(run-at-time run-with-timer))
    (let* ((first (if (eq sym 'run-at-time)
                      "Run at time: "
                    "Run after delay (seconds): ")))
      (put sym 'interactive-form
           `(interactive
             (list (command-sweep--prompt-answer (list ,first) "0")
                   (command-sweep--prompt-answer '("Repeat interval: ") 1)
                   (intern (command-sweep--prompt-answer '("Function: ") "ignore"))))))))

(defun command-sweep--prepare-numeric-prefix-input (sym)
  "Prepare repeated numeric prefix arguments."
  (let* ((spec (cadr (interactive-form sym)))
         (lines (and (stringp spec) (split-string spec "\n"))))
    (when (and lines (cl-every (lambda (line) (equal line "p")) lines))
      (put sym 'interactive-form
           `(interactive
             (list ,@(mapcar (lambda (_line)
                               '(prefix-numeric-value current-prefix-arg))
                             lines)))))))

(defun command-sweep--prepare-cancel-function-timers (sym)
  "Use an inert callback when checking timer cancellation."
  (when (eq sym 'cancel-function-timers)
    (put sym 'interactive-form '(interactive (list 'ignore)))))

(defun command-sweep-main ()
  (if-let* ((name (getenv "COMMAND_SWEEP_CHILD")))
      (command-sweep--child name)
    (let ((commands (command-sweep--symbols)))
      (princ (format "commands=%d\n" (length commands)))
      (dolist (sym commands)
        (princ (format "%s\n" sym))))))


(defun command-sweep--prepared-buffer-read (prompt default)
  "Print a GNU-style buffer prompt and return its prepared answer."
  (let* ((name (cond ((bufferp default) (buffer-name default))
                     ((stringp default) default)))
         (shown (if (and name (stringp prompt))
                    (concat (string-remove-suffix ": " prompt)
                            " (default " name "): ")
                  prompt)))
    (command-sweep--prompt-answer (list shown) (or name "a"))))

(defun command-sweep--prepare-interactive-input (sym)
  "Install deterministic answers for simple string and buffer prompts."
  (let* ((form (interactive-form sym))
         (spec (cadr form))
         (lines (and (stringp spec) (split-string spec "\n")))
         (first (car lines))
         (rest (cdr lines))
         (code (and first (> (length first) 0) (aref first 0)))
         (prompt (and first (substring first 1)))
         (region-coding (and (eq code ?r) (= (length rest) 1)
                             (string-prefix-p "z" (car rest)))))
    (when (or (and (memq code '(?s ?M ?b ?B ?v ?z))
                   (cl-every (lambda (line) (equal line "P")) rest))
              region-coding)
      (let ((arguments
             (if region-coding
                 (list '(region-beginning) '(region-end)
                       `(command-sweep--prompt-answer
                         (list ,(substring (car rest) 1)) "utf-8"))
               (let ((answer-form
                      (cond ((memq code '(?s ?M))
                             `(command-sweep--prompt-answer (list ,prompt) "a"))
                            ((eq code ?v) `(read-variable ,prompt))
                            ((eq code ?z) `(read-coding-system ,prompt))
                            ((eq code ?b)
                             `(command-sweep--prepared-buffer-read ,prompt (current-buffer)))
                            ((eq code ?B)
                             `(command-sweep--prepared-buffer-read ,prompt
                                                                   (other-buffer (current-buffer)))))))
                 (cons answer-form
                       (mapcan (lambda (line)
                                 (when (equal line "P") (list 'current-prefix-arg)))
                               rest))))))
        (put sym 'interactive-form `(interactive (list ,@arguments)))))))

(provide 'command-sweep)
;;; command-sweep.el ends here


(defun command-sweep--run-exit-hooks ()
  "Run and clear exit hooks without changing the command's match data."
  (let ((hooks kill-emacs-hook))
    (setq kill-emacs-hook nil)
    (let ((kill-emacs-hook hooks))
      (save-match-data
        (run-hooks 'kill-emacs-hook)))))
(defun command-sweep--call-interactively (sym)
  "Call SYM with the prepared event for interactive `e` arguments."
  (let* ((spec (cadr (interactive-form sym)))
         (takes-event (or (equal spec "e") (eq spec 'e)
                          (and (stringp spec)
                               (string-match-p "e" spec))))
         (event (and takes-event (car-safe command-sweep-input))))
    (if event
        (call-interactively sym nil (vector event))
      (call-interactively sym))))
