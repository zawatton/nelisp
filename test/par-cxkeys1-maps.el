;;; par-cxkeys1-maps.el --- Canonical keymap compatibility snapshot -*- lexical-binding: t; -*-

(dolist (feature '(cc-mode python org))
  (condition-case nil (require feature) (error nil)))

(defun par-cxkeys1--stable (value)
  (cond
   ((or (null value) (eq value t) (symbolp value) (numberp value)) value)
   ((stringp value)
    (if (string-match-p "\\`\\*[^*]+\\*.*\\'" value)
        "<buffer-name>"
      value))
   ((bufferp value) '<buffer>)
   ((keymapp value) '<keymap>)
   ((functionp value) '<function>)
   ((consp value)
    (if (proper-list-p value)
        (mapcar #'par-cxkeys1--stable value)
      (cons (par-cxkeys1--stable (car value))
            (par-cxkeys1--stable (cdr value)))))
   ((vectorp value)
    (cons 'vector (mapcar #'par-cxkeys1--stable (append value nil))))
   (t (format "<%s>" (type-of value)))))

(defun par-cxkeys1--binding-name (binding)
  (cond ((keymapp binding) "<keymap>")
        ((symbolp binding) (symbol-name binding))
        (t (prin1-to-string (par-cxkeys1--stable binding)))))

(defun par-cxkeys1--walk (map prefix)
  (let (rows)
    (when (keymapp map)
      (map-keymap
       (lambda (event binding)
         (let* ((keys (vconcat prefix (vector event)))
                (desc (key-description keys)))
           (push (cons desc (par-cxkeys1--binding-name binding)) rows)
           (when (keymapp binding)
             (setq rows (append (par-cxkeys1--walk binding keys) rows)))))
       map))
    rows))

(defun par-cxkeys1--dump-map (name map)
  (princ (format "map %s parent=%s\n" name
                 (if (and (keymapp map) (keymap-parent map)) "yes" "nil")))
  (dolist (row (sort (par-cxkeys1--walk map [])
                     (lambda (a b) (string< (car a) (car b)))))
    (princ (format "  %s => %s\n" (car row) (cdr row)))))

(dolist (entry
         `((global-map ,global-map) (esc-map ,esc-map) (ctl-x-map ,ctl-x-map)
           (help-map ,help-map) (minibuffer-local-map ,minibuffer-local-map)
           (minibuffer-local-ns-map ,minibuffer-local-ns-map)
           (minibuffer-local-completion-map ,minibuffer-local-completion-map)
           (minibuffer-local-must-match-map ,minibuffer-local-must-match-map)
           (minibuffer-local-isearch-map ,minibuffer-local-isearch-map)
           (isearch-mode-map ,isearch-mode-map) (query-replace-map ,query-replace-map)
           (text-mode-map ,text-mode-map) (prog-mode-map ,prog-mode-map)
           (emacs-lisp-mode-map ,emacs-lisp-mode-map)
           (lisp-interaction-mode-map ,lisp-interaction-mode-map)
           (c-mode-map ,c-mode-map) (python-mode-map ,python-mode-map)
           (org-mode-map ,org-mode-map)))
  (par-cxkeys1--dump-map (car entry) (cadr entry)))

(princ (format "where-is %s\n" (mapcar (lambda (key) (key-description key))
                                         (where-is-internal 'find-file global-map))))
(princ (format "lookup-remap %s\n" (lookup-key global-map [remap self-insert-command])))
(dolist (map-name '(text-mode-map prog-mode-map emacs-lisp-mode-map
                        lisp-interaction-mode-map c-mode-map python-mode-map org-mode-map))
  (let ((map (symbol-value map-name)))
    (princ (format "map-query %s self-insert=%S remap=%S\n" map-name
                   (mapcar (lambda (key) (key-description key))
                           (where-is-internal 'self-insert-command map))
                   (lookup-key map [remap self-insert-command])))))
(princ (format "key-binding-C-x-C-f %s\n" (key-binding (kbd "C-x C-f"))))
