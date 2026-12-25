;;; par-ops1-kbd-macro.el --- Keyboard macros see live map changes -*- lexical-binding: t; -*-

(defvar ops1-kbm-trace nil)
(defvar ops1-kbm-toggle nil)
(defvar ops1-kbm-map2 nil)
(defvar ops1-kbm-filter-called nil)

(defun ops1-kbm-old () (interactive) (push 'old ops1-kbm-trace))
(defun ops1-kbm-new () (interactive) (push 'new ops1-kbm-trace))
(defun ops1-kbm-redefine-local ()
  (interactive)
  ;; OPS1_KBM_STALE_MUTATION is the runnable negative control: suppress the
  ;; live-map update and require the repeated b in the corpus to fail.
  (unless (getenv "OPS1_KBM_STALE_MUTATION")
    (define-key (current-local-map) "b" #'ops1-kbm-new)))
(defun ops1-kbm-switch-major-map ()
  (interactive)
  (setq major-mode 'ops1-kbm-mode-b)
  (use-local-map ops1-kbm-map2))
(defun ops1-kbm-enable-minor () (interactive) (setq ops1-kbm-toggle t))
(defun ops1-kbm-enable-override ()
  (interactive)
  (setq overriding-local-map ops1-kbm-map2))
(defun ops1-kbm-filter-trigger (binding)
  (setq ops1-kbm-filter-called t)
  (define-key (current-local-map) "b" #'ops1-kbm-new)
  binding)
(defun ops1-kbm-filter-command () (interactive))
(defun ops1-kbm-dynamic-command-old () (interactive) (push 'old ops1-kbm-trace))
(defun ops1-kbm-dynamic-command-new () (interactive) (push 'new ops1-kbm-trace))
(defun ops1-kbm-dynamic-command () (interactive) (push 'old ops1-kbm-trace))
(defun ops1-kbm-redefine-function ()
  (interactive)
  (fset 'ops1-kbm-dynamic-command
        (symbol-function 'ops1-kbm-dynamic-command-new)))

(let* ((map1 (make-sparse-keymap))
       (ops1-kbm-map2 (make-sparse-keymap))
       (buffer (get-buffer-create " *ops1-kbm-parity*"))
       (old-buffer (window-buffer (selected-window)))
       (ops1-kbm-trace nil)
       (ops1-kbm-toggle nil)
       (ops1-kbm-filter-called nil)
       (minor-mode-map-alist nil)
       (overriding-local-map nil)
       results)
  (define-key map1 "b" #'ops1-kbm-old)
  (define-key ops1-kbm-map2 "b" #'ops1-kbm-new)
  (unwind-protect
      (progn
        (set-window-buffer (selected-window) buffer)
        (with-current-buffer buffer
          (use-local-map map1)
          ;; Stale-result negative control: b before and after a must resolve
          ;; to the live map, with an identical event sequence around a.
          (let ((stale (key-binding "b")))
            (define-key map1 "a" #'ops1-kbm-redefine-local)
            (setq ops1-kbm-trace nil)
            (execute-kbd-macro "bab")
            (unless (equal (nreverse ops1-kbm-trace) '(old new))
              (error "Local-map redefinition left a stale macro binding"))
            (push (cons stale '(old new)) results))
          ;; The major-mode transition installs a different buffer-local map.
          (use-local-map map1)
          (define-key map1 "b" #'ops1-kbm-old)
          (define-key map1 "a" #'ops1-kbm-switch-major-map)
          (setq major-mode 'ops1-kbm-mode-a ops1-kbm-trace nil)
          (execute-kbd-macro "bab")
          (unless (equal (nreverse ops1-kbm-trace) '(old new))
            (error "Major-mode transition left a stale macro binding"))
          (push '(old new) results)
          ;; Enabling a minor mode changes the next key's active map chain.
          (use-local-map map1)
          (define-key map1 "b" #'ops1-kbm-old)
          (define-key map1 "a" #'ops1-kbm-enable-minor)
          (setq ops1-kbm-toggle nil ops1-kbm-trace nil
                minor-mode-map-alist (list (cons 'ops1-kbm-toggle ops1-kbm-map2)))
          (execute-kbd-macro "bab")
          (unless (equal (nreverse ops1-kbm-trace) '(old new))
            (error "Minor-mode transition left a stale macro binding"))
          (push '(old new) results)
          ;; The overriding map is changed while this macro is executing.
          (setq ops1-kbm-toggle nil overriding-local-map nil)
          (use-local-map map1)
          (define-key map1 "b" #'ops1-kbm-old)
          (define-key map1 "a" #'ops1-kbm-enable-override)
          (setq ops1-kbm-trace nil)
          (execute-kbd-macro "bab")
          (unless (equal (nreverse ops1-kbm-trace) '(old new))
            (error "Override transition left a stale macro binding"))
          (push '(old new) results)
          ;; A menu filter callback changes b during lookup of a.
          (setq overriding-local-map nil)
          (use-local-map map1)
          (define-key map1 "b" #'ops1-kbm-old)
          (define-key map1 "a"
            '(menu-item "filter" ops1-kbm-filter-command
                        :filter ops1-kbm-filter-trigger))
          (setq ops1-kbm-trace nil ops1-kbm-filter-called nil)
          (execute-kbd-macro "bab")
          (unless (and (equal (nreverse ops1-kbm-trace) '(old new))
                       ops1-kbm-filter-called)
            (error "Keymap filter callback or live binding was skipped"))
          (push '(filter (old new)) results)
          ;; Rebinding a symbol's function cell between repeated b events
          ;; must affect the second command execution.
          (define-key map1 "a" #'ops1-kbm-redefine-function)
          (define-key map1 "b" 'ops1-kbm-dynamic-command)
          (let ((old-function (symbol-function 'ops1-kbm-dynamic-command)))
            (unwind-protect
                (progn
                  (fset 'ops1-kbm-dynamic-command
                        (symbol-function 'ops1-kbm-dynamic-command-old))
                  (setq ops1-kbm-trace nil)
                  (execute-kbd-macro "bab")
                  (unless (equal (nreverse ops1-kbm-trace) '(old new))
                    (error "Function-cell redefinition left a stale macro command"))
                  (push '(function-cell (old new)) results))
              (fset 'ops1-kbm-dynamic-command old-function))))
        (prin1 (nreverse results))
        (terpri))
    (set-window-buffer (selected-window) old-buffer)
    (when (buffer-live-p buffer) (kill-buffer buffer))))
