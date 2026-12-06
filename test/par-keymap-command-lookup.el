;;; par-keymap-command-lookup.el --- Lookup and active maps -*- lexical-binding: t; -*-

(defvar embark-par-minor nil)
(defvar embark-par-evil nil)
(defvar embark-par-evil-maps nil)

(defun embark-par-lookup (map key &optional default)
  (if (fboundp 'emacs-keymap-lookup-key)
      (emacs-keymap-lookup-key map key default)
    (lookup-key map key default)))

(defun embark-par-row (name values)
  (prin1 (cons name values))
  (terpri))

(let* ((parent (define-keymap "C-c a" 'parent-command))
       (child (define-keymap :parent parent "C-c b" 'child-command))
       (component (define-keymap "<f2>" 'component-command))
       (composed (make-composed-keymap (list child component))))
  (embark-par-row 'composed
                  (list (embark-par-lookup composed [f2])
                        (embark-par-lookup composed [3 ?a])
                        (embark-par-lookup composed [3 ?b])
                        (keymapp (embark-par-lookup child [3]))
                        (embark-par-lookup composed [not-bound]))))

(let ((map (make-sparse-keymap)))
  (define-key map [t] 'default-command)
  (embark-par-row 'default
                  (list (embark-par-lookup map [not-bound])
                        (embark-par-lookup map [not-bound] t))))

(let ((function-key-map (make-sparse-keymap)))
  (define-key function-key-map [f1] [tab])
  (define-key function-key-map [tab] [?\t])
  (embark-par-row 'translation
                  (list (embark-par-lookup function-key-map [f1])
                        (embark-par-lookup function-key-map [tab])
                        (embark-par-lookup function-key-map [not-bound]))))

(let* ((minor (define-keymap "<f2>" 'minor-command))
       (evil (define-keymap "<f2>" 'evil-command))
       (terminal (define-keymap "<f2>" 'terminal-command))
       (clicked (define-keymap "<f2>" 'clicked-command))
       (minor-mode-map-alist (list (cons 'embark-par-minor minor)))
       (embark-par-evil-maps (list (cons 'embark-par-evil evil)))
       (emulation-mode-map-alists '(embark-par-evil-maps))
       (overriding-terminal-local-map nil)
       (position (list (selected-window) 'mode-line '(0 . 0) 0
                       (cons (propertize "Click" 'keymap clicked) 0) nil nil nil)))
  (embark-par-row
   'active
   (list (memq minor (current-active-maps))
         (let ((embark-par-minor t)) (eq (car (current-active-maps)) minor))
         (memq minor (current-active-maps))
         (let ((embark-par-minor t) (embark-par-evil t))
           (eq (car (current-active-maps)) evil))
         (eq (car (current-active-maps t position)) clicked)
         (let ((overriding-terminal-local-map terminal))
           (eq (car (current-active-maps t position)) terminal))))
  (let ((exit (set-transient-map terminal t)))
    (unwind-protect
        (embark-par-row 'transient
                        (list (eq (key-binding [f2]) 'terminal-command)))
      (funcall exit))))

(let ((map (make-sparse-keymap)))
  (define-key map [remap forward-char] 'backward-char)
  (embark-par-row 'remap (list (command-remapping 'forward-char nil (list map)))))
