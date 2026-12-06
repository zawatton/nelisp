;;; cmdloop-census.el --- Queued keyboard command census -*- lexical-binding: t; -*-

;; Compile this file with GNU Emacs 31.1. Load the same .elc in both
;; runtimes, pin each process to the same CPU and call cmdloop-census-run.
;; CMDLOOP_CENSUS_N controls iterations (default 1000).
;; CMDLOOP_CENSUS_TRACE runs three inserts for stderr tracing.  Set it to
;; no-pre to suppress pre-command-hook, or calls to instrument Lisp phases.
;; Set CMDLOOP_CENSUS_GRAPHICAL=1 to require a graphical frame.
;; Times are gross microseconds per row invocation.  Rows overlap.

(defvar emacs-command-loop--current-prefix-arg)
(defvar inhibit-message)
(defvar last-command-event)

(declare-function emacs-command-loop--read-keys-vec "emacs-command-loop" (prompt))
(declare-function emacs-command-loop--translate-keys "emacs-command-loop" (keys &optional position))
(declare-function emacs-command-loop--translate "emacs-command-loop"
                  (keys binding maps position prompt cursors))
(declare-function emacs-keymap-active-maps-at "emacs-keymap" (&optional position))
(declare-function emacs-command-loop--build-args "emacs-command-loop" (spec))
(declare-function emacs-command-loop--undo-before-command "emacs-command-loop" ())
(declare-function emacs-command-loop-set-this-command "emacs-command-loop" (command))
(declare-function emacs-command-loop-record-key "emacs-command-loop" (event))
(declare-function emacs-command-loop-mark-command-finished "emacs-command-loop" ())
(declare-function emacs-keymap-lookup-key "emacs-keymap" (map keys &optional defaults))
(declare-function emacs-cc-macros-1--finish-command "emacs-cc-macros-1" (buffer point))

(defun cmdloop-census-prefix (n)
  (interactive "p")
  n)

(defun cmdloop-census-noargs ()
  (interactive))

(defun cmdloop-census-row (shape name n action)
  (let ((start (float-time)))
    (dotimes (_ n) (funcall action))
    (princ (format "CENSUS %s %s %.3f\n" shape name
                   (/ (* 1e6 (- (float-time) start)) n)))))

(defun cmdloop-census-macro (shape keys n)
  (erase-buffer)
  (let ((macro (apply #'vconcat (make-list n keys)))
        (start (float-time)))
    (execute-kbd-macro macro)
    (let ((elapsed (- (float-time) start)))
      (unless (equal (buffer-string) (make-string n ?a))
        (error "Unexpected macro result for %s: size %s" shape (buffer-size)))
      (princ (format "CENSUS %s macro %.3f\n" shape (/ (* 1e6 elapsed) n))))))

(defun cmdloop-census-rows (shape keys n)
  (let ((events (append keys nil))
        (last-command-event ?a)
        (emacs-command-loop--current-prefix-arg nil))
    (cmdloop-census-row shape 'driver n #'ignore)
    (cmdloop-census-row shape 'read-event n
                       (lambda ()
                         (let ((unread-command-events events))
                           (read-event))))
    (cmdloop-census-row shape 'read-sequence n
                       (lambda ()
                         (let ((unread-command-events events))
                           (read-key-sequence-vector nil))))
    (cmdloop-census-row shape 'key-binding n (lambda () (key-binding keys)))
    (cmdloop-census-row shape 'active-maps n (lambda () (current-active-maps t)))
    (cmdloop-census-row shape 'command-execute-p n
                       (lambda () (command-execute 'cmdloop-census-prefix)))
    (cmdloop-census-row shape 'call-interactively-p n
                       (lambda () (call-interactively 'cmdloop-census-prefix)))
    (cmdloop-census-row shape 'call-interactively-noargs n
                       (lambda () (call-interactively 'cmdloop-census-noargs)))
    (cmdloop-census-row shape 'self-insert n (lambda () (self-insert-command 1)))
    (cmdloop-census-row shape 'command-execute-insert n
                       (lambda () (command-execute 'self-insert-command)))
    (cmdloop-census-row shape 'call-interactively-insert n
                       (lambda () (call-interactively 'self-insert-command)))
    (cmdloop-census-row shape 'undo-boundary n
                       (lambda () (insert "a") (undo-boundary)))
    (cmdloop-census-row shape 'insert-control n (lambda () (insert "a")))
    (cmdloop-census-row shape 'pre-command-hook n
                       (lambda () (run-hooks 'pre-command-hook)))
    (cmdloop-census-row shape 'post-command-hook n
                       (lambda () (run-hooks 'post-command-hook)))
    (let ((pre-command-hook '(ignore))
          (post-command-hook '(ignore)))
      (cmdloop-census-row shape 'pre-command-singleton n
                         (lambda () (run-hooks 'pre-command-hook)))
      (cmdloop-census-row shape 'post-command-singleton n
                         (lambda () (run-hooks 'post-command-hook))))
    (cmdloop-census-row shape 'command-variable-writes n
                       (lambda ()
                         (setq this-command 'self-insert-command
                               real-this-command 'self-insert-command
                               last-command-event ?a
                               last-command this-command)))
    (when (fboundp 'emacs-command-loop--translate)
      (let ((maps (emacs-keymap-active-maps-at))
            (binding (key-binding keys)))
        (cmdloop-census-row shape 'translate-with-binding n
                           (lambda ()
                             (emacs-command-loop--translate
                              keys binding maps nil nil (vector 0 0 0))))))
    (let ((previous-point (1- (point)))
          (buffer (current-buffer)))
      (dolist (entry
               (list
                (cons 'read-keys
                      (lambda ()
                        (let ((unread-command-events events))
                          (clear-this-command-keys)
                          (emacs-command-loop--read-keys-vec nil))))
                (cons 'translate
                      (lambda () (emacs-command-loop--translate-keys keys)))
                (cons 'key-translation-lookup
                      (lambda () (emacs-keymap-lookup-key key-translation-map keys)))
                (cons 'build-args-p
                      (lambda () (emacs-command-loop--build-args "p")))
                (cons 'set-this-command
                      (lambda () (emacs-command-loop-set-this-command 'self-insert-command)))
                (cons 'record-key
                      (lambda ()
                        (clear-this-command-keys)
                        (emacs-command-loop-record-key ?a)))
                (cons 'clear-keys (lambda () (clear-this-command-keys)))
                (cons 'undo-before-command #'emacs-command-loop--undo-before-command)
                (cons 'mark-finished #'emacs-command-loop-mark-command-finished)
                (cons 'finish-composition
                      (lambda ()
                        (emacs-cc-macros-1--finish-command buffer previous-point)))))
        (when (fboundp 'emacs-command-loop--translate-keys)
          (cmdloop-census-row shape (car entry) n (cdr entry)))))))

(defun cmdloop-census-trace (shape keys n)
  (let ((symbols '(emacs-command-loop-read-event
                   emacs-command-loop--read-keys-vec
                   emacs-command-loop--translate-keys emacs-command-loop--translate
                   emacs-command-loop--binding-in-maps
                   emacs-keymap-lookup-key emacs-keymap-key-binding
                   key-binding current-active-maps emacs-keymap-active-maps-at
                   emacs-command-loop-record-key
                   command-execute call-interactively emacs-command-loop-call-interactively
                   emacs-command-loop--interactive-form emacs-command-loop--build-args
                   undo-boundary undo-auto-amalgamate self-insert-command
                   emacs-cc-macros-1--finish-command
                   tooltip-hide message))
        entries)
    (unwind-protect
        (progn
          (dolist (symbol symbols)
            (when (fboundp symbol)
              (let* ((original (symbol-function symbol))
                     (property (get symbol 'interactive-form))
                     (form (interactive-form symbol))
                     (entry (vector symbol original 0 0.0 property)))
                (when form (put symbol 'interactive-form form))
                (push entry entries)
                (fset symbol
                      (lambda (&rest arguments)
                        (let* ((start (float-time))
                               (result (apply original arguments)))
                          (aset entry 2 (1+ (aref entry 2)))
                          (aset entry 3 (+ (aref entry 3) (- (float-time) start)))
                          result))))))
          (cmdloop-census-macro shape keys n))
      (dolist (entry entries)
        (fset (aref entry 0) (aref entry 1))
        (put (aref entry 0) 'interactive-form (aref entry 4))))
    (dolist (entry (nreverse entries))
      (princ (format "TRACE %s %s %d %.3f\n" shape (aref entry 0)
                     (aref entry 2) (/ (* 1e6 (aref entry 3)) n))))))

(defun cmdloop-census-run ()
  (when (and (getenv "CMDLOOP_CENSUS_GRAPHICAL") (not (display-graphic-p)))
    (error "The census requires a graphical frame"))
  (let* ((n (string-to-number (or (getenv "CMDLOOP_CENSUS_N") "1000")))
         (trace (getenv "CMDLOOP_CENSUS_TRACE"))
         (gc-cons-threshold most-positive-fixnum)
         (buffer (generate-new-buffer " *cmdloop-census*"))
         (map (make-sparse-keymap)))
    (define-key map [?a] 'self-insert-command)
    (define-key map [3] (make-sparse-keymap))
    (define-key map [3 ?a] 'self-insert-command)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (use-local-map map)
          (buffer-enable-undo)
          (if trace
              (progn
                (if (equal trace "calls")
                    (progn
                      (cmdloop-census-trace 'plain [?a] n)
                      (cmdloop-census-trace 'prefix [3 ?a] n))
                  (let ((pre-command-hook (unless (equal trace "no-pre") pre-command-hook)))
                    (cmdloop-census-macro 'plain [?a] 3)))
                (princ (format "HOOKS %S\n" pre-command-hook)))
            (cmdloop-census-macro 'plain-default-hooks [?a] n)
            (cmdloop-census-macro 'prefix-default-hooks [3 ?a] n)
            (let ((inhibit-message t)
                  (pre-command-hook nil)
                  (post-command-hook nil))
              (cmdloop-census-macro 'plain [?a] n)
              (cmdloop-census-macro 'prefix [3 ?a] n)
              (cmdloop-census-rows 'plain [?a] n)
              (cmdloop-census-rows 'prefix [3 ?a] n))))
      (kill-buffer buffer)))
  (princ "CENSUS DONE\n"))

;;; cmdloop-census.el ends here
