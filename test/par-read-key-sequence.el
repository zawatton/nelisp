;;; par-read-key-sequence.el --- how a key sequence is put together  -*- lexical-binding: t; -*-

(require (quote cl-lib))
(defvar par-rks-shift nil)
(defun par-rks-p (x)
  (princ (format "%S\n" (par-rks-clean x))))
(defun par-rks-clean (x)
  "Return X with frames replaced by a name."
  (cond ((framep x) 'frame)
        ((consp x) (cons (par-rks-clean (car x)) (par-rks-clean (cdr x))))
        ((vectorp x) (apply #'vector (mapcar #'par-rks-clean x)))
        ((functionp x) (if (symbolp x) x 'function))
        (t x)))
(defun par-rks-read (map events &rest args)
  "Read EVENTS under MAP and print the sequence, keys and leftovers."
  (clear-this-command-keys)
  (let* ((this-command-keys-shift-translated nil)
         (overriding-terminal-local-map map)
         (unread-command-events events)
         (seq (condition-case err
                  (apply #'read-key-sequence-vector nil args)
                (error err))))
    (par-rks-p (list seq
                     (and (vectorp seq) (key-binding seq))
                     (this-command-keys-vector)
                     this-command-keys-shift-translated
                     unread-command-events))))
(defun par-rks-map (&rest bindings)
  (let ((map (make-sparse-keymap)))
    (while bindings (define-key map (pop bindings) (pop bindings)))
    map))

(let ((map (par-rks-map [?\C-c ?a] 'ignore [?\C-c ?b] 'undo [?\C-c ?\C-d ?x] 'next-line
                        [f2] 'forward-char [?\C-c f3] 'backward-char
                        [?\C-c ?u] 'undefined [mouse-1] 'mouse-set-point
                        [double-mouse-2] 'yank [mouse-3] 'kill-line)))
  (dolist (events '((?\C-c ?a) (?\C-c ?b ?c) (?\C-c ?z) (?q ?r) (?\C-c ?\C-d ?x)
                    (?\C-c ?\C-d ?y ?y) (?\C-c ?A) (?\C-c ?Z) (?\C-c ?\C-d ?X)
                    (f2) (S-f2) (?\C-c S-f3) (?\C-c S-f4) (C-S-f2) (?\C-c ?u)
                    (?\C-c 33554529) (?\C-c 134217793) (134217793 ?z) (?Q)))
    (par-rks-read map (copy-sequence events))
    (par-rks-read map (copy-sequence events) nil t))
  ;; Mouse events without a window.
  (dolist (type '(mouse-1 double-mouse-1 triple-mouse-1 drag-mouse-1 double-drag-mouse-1
                  double-mouse-2 triple-mouse-2 drag-mouse-2 S-mouse-1 double-mouse-3))
    (par-rks-read map (list (list type (list nil 1 '(0 . 0) 0)) ?q)))
  (dolist (type '(down-mouse-1 double-down-mouse-1 triple-down-mouse-1 up-mouse-1))
    (par-rks-read map (list (list type (list nil 1 '(0 . 0) 0)) ?\C-c ?a))
    (par-rks-read map (list ?\C-c (list type (list nil 1 '(0 . 0) 0)) ?a))))

;; The three translation maps.
(dolist (which '(input-decode-map local-function-key-map key-translation-map))
  (par-rks-p which)
  (let ((map (par-rks-map [?\C-c ?a] 'ignore [?\C-c ?b] 'undo [f9] 'next-line
                          [?\C-c f9] 'kill-line [?\C-c ?u] 'undefined [?m] 'yank))
        (trans (par-rks-map [?\C-c ?a] [?\C-c ?b] [?\C-c ?z] [f9] [?\C-c ?u] [f9]
                            [?\e ?O ?A] [f9] [?w] [] [?k ?k] "m"
                            [?t] (lambda (prompt)
                                   (par-rks-p (list 'called prompt current-key-remap-sequence))
                                   [f9])
                            [?n] (lambda (_) nil)
                            [?e] (lambda (_) 'bad))))
    (set-keymap-parent trans (symbol-value which))
    (cl-progv (list which) (list trans)
      (dolist (events '((?\C-c ?a) (?\C-c ?z) (?\C-c ?u) (?\C-c ?\e ?O ?A) (?\e ?O ?A)
                        (?\C-c ?\C-c ?z) (?k ?k) (?\C-c ?k ?k) (?t) (?n) (?e) (?\C-c ?t)
                        (?w ?m) (?\e ?O ?B ?q)))
        (par-rks-read map (copy-sequence events))))))

;; A frame switch waits for the end of the sequence.
(let ((map (par-rks-map [?\C-c ?b] 'ignore)) (switch (list 'switch-frame (selected-frame))))
  (par-rks-read map (list ?\C-c switch ?b))
  (let ((unread-command-events nil)) (par-rks-p (read-event nil nil 0.01)))
  (par-rks-read map (list switch ?\C-c ?b))
  (let ((unread-command-events nil)) (par-rks-p (read-event nil nil 0.01)))
  (par-rks-read map (list switch ?\C-c ?b) nil nil t))

;; Keyboard macros: an unfinished sequence, help after a prefix.
(let* ((log nil)
       (map (par-rks-map [?\C-c ?a] (lambda () (interactive) (push (this-command-keys) log))
                         [?\C-c ?b] (lambda () (interactive)
                                      (push (list 'b (read-key-sequence nil)) log))))
       (prefix-help-command (lambda () (interactive) (push (list 'help (this-command-keys)) log))))
  (dolist (macro (list "\C-ca" "\C-ca\C-c" "\C-cA\C-ca" "\C-c\C-h" "\C-c?" "\C-cbx" "\C-cb"
                       "\C-cb\C-c"))
    (setq log nil)
    (let ((overriding-terminal-local-map map))
      (par-rks-p (list macro (condition-case err (execute-kbd-macro macro) (error err)) log)))))

;; Timed reads without a terminal wait and run timers.
(let ((unread-command-events nil) (start (float-time)))
  (par-rks-p (read-event nil nil 0.2))
  (par-rks-p (<= 0.19 (- (float-time) start) 5))
  (run-with-timer 0.1 nil (lambda () (push '(t . ?\C-b) unread-command-events)))
  (par-rks-p (read-event nil nil 5))
  (par-rks-p (<= (- (float-time) start) 4))
  (par-rks-p (read-char nil nil 0.05))
  (setq unread-command-events '((no-record . ?a) (tool-bar . disabled) (t . f1)))
  (par-rks-p (list (read-event) (read-event) (read-event) unread-command-events)))

;;; par-read-key-sequence.el ends here
