;;; par-cxkeys1-maps.el --- Canonical keymap compatibility snapshot -*- lexical-binding: t; -*-

(dolist (feature '(cc-mode python org calc add-log compile bytecomp diff-mode dired
                  ielm emacs-lisp-mode eshell shell term so-long tab-line
                  json-mode rect vc vc-dir vc-git vc-hg vc-bzr vc-cvs vc-rcs
                  vc-sccs vc-svn xref log-view log-edit auth-source bibtex dig
                  doc-view epa eww grep image-mode mail-mode message mml smime
                  url-cookie vtable))
  (condition-case nil (require feature) (error nil)))

(when (fboundp (intern "emacs-parity-misc--remove-headless-gui-bindings"))
  (emacs-parity-misc--remove-headless-gui-bindings)
)

(defun par-cxkeys1--stable-list (items)
  (let (rows)
    (dolist (item items)
      (setq rows
            (append rows
                    (if (and (consp item)
                             (eq (car item) :emacs-keymap-parent))
                        (cons 'keymap
                              (par-cxkeys1--stable-list (cddr item)))
                      (list (par-cxkeys1--stable item))))))
    rows))

(defun par-cxkeys1--separator-p (binding)
  (let ((label (cond ((stringp binding) binding)
                     ((and (consp binding) (stringp (car binding))) (car binding)))))
    (and label (string-match-p "^-+$" label))))

(defun par-cxkeys1--stable-plist (plist)
  (let (pairs)
    (while (consp plist)
      (let ((key (car plist)) (value (cadr plist)))
        (push (cons key
                    (if (eq key :filter)
                        (par-cxkeys1--stable-filter value)
                      (par-cxkeys1--stable value)))
              pairs))
      (setq plist (cddr plist)))
    (mapcar (lambda (pair) (cons (car pair) (let ((d (cdr pair))) (if (and (eq (car pair) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d))))
            (sort pairs (lambda (a b)
                          (string< (symbol-name (car a))
                                   (symbol-name (car b))))))))

(defun par-cxkeys1--stable-menu-item (value)
  (list (intern "menu-item")
        (par-cxkeys1--stable (cadr value))
        (par-cxkeys1--stable (caddr value))
        (par-cxkeys1--stable-plist (cdddr value))))

(defun par-cxkeys1--stable (value)
  (cond
   ((or (null value) (eq value t) (symbolp value) (numberp value)) value)
   ((stringp value)
    (if (string-match-p "\\`\\*[^*]+\\*.*\\'" value)
        "<buffer-name>"
      value))
   ((bufferp value) '<buffer>)
   ((and (consp value) (stringp (car value)) (keymapp (cdr value)))
    (list 'menu (car value)
          (sort (par-cxkeys1--walk (cdr value) [])
                (lambda (a b) (string< (car a) (car b))))))
   ((keymapp value) '<keymap>)
   ((functionp value)
    (let* ((constants (and (fboundp 'byte-code-function-p)
                           (byte-code-function-p value)
                           (> (length value) 2)
                           (aref value 2)))
           (index 0)
           named)
      (when (and (vectorp constants)
                 (memq 'easy-menu-filter-return (append constants nil)))
        (while (and (< index (length constants)) (not named))
          (let ((constant (aref constants index)))
            (when (and (symbolp constant) (not (eq constant 'easy-menu-filter-return))
                       (fboundp constant))
              (setq named constant)))
          (setq index (1+ index))))
      (or named '<function>)))
   ((and (consp value) (eq (car value) (intern "menu-item")))
    (par-cxkeys1--stable-menu-item value))
   ((and (consp value) (stringp (car value)) (keymapp (cdr value)))
    (list (intern "menu") (car value)
          (or (keymap-prompt (cdr value)) (car value))
          (par-cxkeys1--walk (cdr value) [])))
   ((and (consp value) (eq (car value) :emacs-keymap-parent))
    (cons 'keymap (par-cxkeys1--stable-list (cddr value))))
   ((consp value)
    (if (proper-list-p value)
        (par-cxkeys1--stable-list value)
      (cons (par-cxkeys1--stable (car value))
            (par-cxkeys1--stable (cdr value)))))
   ((vectorp value)
    (cons 'vector (mapcar #'par-cxkeys1--stable (append value nil))))
   (t (format "<%s>" (type-of value)))))

(defun par-cxkeys1--stable-filter (value)
  "Canonicalize a menu filter implementation while preserving its presence."
  (if (functionp value) '<function> (par-cxkeys1--stable value)))
(defun par-cxkeys1--key-description (keys)
  (mapconcat (lambda (event)
               (if (and (consp event) (integerp (car event))
                        (integerp (cdr event)))
                   (format "<char-range:%d-%d>" (car event) (let ((d (cdr event))) (if (and (eq (car event) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))
                 (key-description (vector event))))
             (append keys nil) " "))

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
                (desc (if (par-cxkeys1--separator-p binding)
                          (concat (if (and (vectorp prefix) (> (length prefix) 0))
                                      (concat (par-cxkeys1--key-description prefix) " ")
                                    "")
                                  "<menu-separator>")
                        (par-cxkeys1--key-description keys))))
           (push (cons desc (par-cxkeys1--binding-name binding)) rows)
           (when (keymapp binding)
             (setq rows (append (par-cxkeys1--walk binding keys) rows)))))
       map)
      (when (and (consp map) (eq (car map) (intern "keymap")))
        (dolist (entry (cdr map))
          (when (and (consp entry) (null (car entry))
                     (stringp (cdr entry))
                     (string-match-p "^-+$" (cdr entry)))
            (push (cons (concat (if (and (vectorp prefix) (> (length prefix) 0))
                                    (concat (par-cxkeys1--key-description prefix) " ")
                                  "")
                                "<menu-separator>")
                        (cdr entry))
                  rows)))))
    rows))

(defun par-cxkeys1--bound-map (symbol)
  (and (boundp symbol) (symbol-value symbol)))

(defun par-cxkeys1--map-parent-name (map)
  (let ((parent (and (keymapp map) (keymap-parent map))) names)
    (when parent
      (mapatoms (lambda (symbol)
                  (when (and (string-suffix-p "-map" (symbol-name symbol))
                             (boundp symbol)
                             (eq parent (symbol-value symbol)))
                    (push (symbol-name symbol) names))))
      (or (car (sort names #'string<)) "<anonymous>"))))

(defun par-cxkeys1--dump-map (name map)
  (princ (format "map %s parent=%s\n" name
                 (par-cxkeys1--map-parent-name map)))
  (dolist (row (sort (par-cxkeys1--walk map [])
                     (lambda (a b) (string< (car a) (car b)))))
    (princ (format "  %s => %s\n" (car row) (let ((d (cdr row))) (if (and (eq (car row) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d))))))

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
           (org-mode-map ,org-mode-map)
           (special-mode-map ,(par-cxkeys1--bound-map 'special-mode-map))
           (button-buffer-map ,(par-cxkeys1--bound-map 'button-buffer-map))
           (calc-mode-map ,(par-cxkeys1--bound-map 'calc-mode-map))
           (change-log-mode-map ,(par-cxkeys1--bound-map 'change-log-mode-map))
           (compilation-mode-map ,(par-cxkeys1--bound-map 'compilation-mode-map))
           (compilation-minor-mode-map ,(par-cxkeys1--bound-map 'compilation-minor-mode-map))
           (diff-mode-map ,(par-cxkeys1--bound-map 'diff-mode-map))
           (dired-mode-map ,(par-cxkeys1--bound-map 'dired-mode-map))
           (help-mode-map ,(par-cxkeys1--bound-map 'help-mode-map))
           
           (emacs-lisp-compilation-mode-map ,(par-cxkeys1--bound-map 'emacs-lisp-compilation-mode-map))
           (shell-mode-map ,(par-cxkeys1--bound-map 'shell-mode-map))
           (term-mode-map ,(par-cxkeys1--bound-map 'term-mode-map))
           (eshell-command-map ,(par-cxkeys1--bound-map 'eshell-command-map))
           
           (log-edit-mode-map ,(par-cxkeys1--bound-map 'log-edit-mode-map))
           (log-view-mode-map ,(par-cxkeys1--bound-map 'log-view-mode-map))
           (so-long-mode-map ,(par-cxkeys1--bound-map 'so-long-mode-map))
           (tab-line-mode-map ,(par-cxkeys1--bound-map 'tab-line-mode-map))
           (rectangle-mark-mode-map ,(par-cxkeys1--bound-map 'rectangle-mark-mode-map))
           (vc-dir-mode-map ,(par-cxkeys1--bound-map 'vc-dir-mode-map))
           (vc-git-log-view-mode-map ,(par-cxkeys1--bound-map 'vc-git-log-view-mode-map))
           (vc-hg-log-view-mode-map ,(par-cxkeys1--bound-map 'vc-hg-log-view-mode-map))))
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

;; Query reverse lookup, remapping, and active key binding for every map.
(dolist (map-name (split-string "global-map esc-map ctl-x-map help-map minibuffer-local-map minibuffer-local-ns-map minibuffer-local-completion-map minibuffer-local-must-match-map minibuffer-local-isearch-map isearch-mode-map query-replace-map text-mode-map prog-mode-map emacs-lisp-mode-map lisp-interaction-mode-map c-mode-map python-mode-map org-mode-map special-mode-map button-buffer-map calc-mode-map change-log-mode-map compilation-mode-map compilation-minor-mode-map diff-mode-map dired-mode-map help-mode-map emacs-lisp-compilation-mode-map shell-mode-map term-mode-map eshell-command-map log-edit-mode-map log-view-mode-map so-long-mode-map tab-line-mode-map rectangle-mark-mode-map vc-dir-mode-map vc-git-log-view-mode-map vc-hg-log-view-mode-map Buffer-menu-mode-map awk-mode-map bash-ts-mode-map c++-mode-map calc-trail-mode-map calendar-mode-map clean-mode-map comint-mode-map compilation-shell-minor-mode-map completion-in-region-mode-map completion-list-mode-map context-menu-mode-map diff-minor-mode-map edit-abbrevs-mode-map elisp-byte-code-mode-map eshell-arg-mode-map eshell-command-mode-map eshell-proc-mode-map find-function-mode-map idl-mode-map inferior-emacs-lisp-mode-map inferior-python-mode-map java-mode-map lisp-data-mode-map lisp-mode-map messages-buffer-mode-map minibuffer-inactive-mode-map minibuffer-mode-map mode-line-column-line-number-mode-map mouse-shift-adjust-mode-map objc-mode-map occur-edit-mode-map occur-mode-map org-cdlatex-mode-map org-src-mode-map orgtbl-mode-map outline-minor-mode-map outline-mode-map paragraph-indent-text-mode-map pike-mode-map process-menu-mode-map python-base-mode-map python-ts-mode-map read-extended-command-mode-map sh-base-mode-map sh-mode-map shell-command-mode-map tab-bar-history-mode-map tab-bar-mode-map tab-switcher-mode-map tabulated-list-mode-map treesit--explorer-tree-mode-map treesit-explore-mode-map vc-bzr-log-view-mode-map vc-cvs-log-view-mode-map vc-dir-git-mode-map vc-git-log-edit-mode-map vc-git-region-history-mode-map vc-hg-log-edit-mode-map vc-hg-region-history-mode-map vc-log-mode-map vc-rcs-log-view-mode-map vc-sccs-log-view-mode-map vc-svn-log-view-mode-map visual-line-mode-map xref--transient-buffer-mode-map xref--xref-buffer-mode-map xref-edit-mode-map xref-mouse-mode-map authinfo-mode-map bibtex-mode-map dig-mode-map doc-view--text-view-mode-map doc-view-minor-mode-map doc-view-mode-map doc-view-presentation-mode-map epa-info-mode-map epa-key-list-mode-map epa-key-mode-map eshell-cmpl-mode-map eshell-hist-mode-map eshell-mode-map eshell-pred-mode-map eshell-prompt-mode-map eshell-var-mode-map eww-bookmark-mode-map eww-buffers-mode-map eww-history-mode-map eww-mode-map grep-edit-mode-map grep-mode-map image-minor-mode-map image-mode-map mail-mode-map message-mode-map mml-mode-map smime-mode-map url-cookie-mode-map vtable-header-mode-map"))  (let ((map (par-cxkeys1--bound-map (intern map-name))))
    (princ (format "map-query %s where-find=%S where-self=%S remap=%S key-binding-tab=%S\n"
                   map-name
                   (mapcar (lambda (key) (key-description key))
                           (where-is-internal (intern "find-file") map))
                   (mapcar (lambda (key) (key-description key))
                           (where-is-internal (intern "self-insert-command") map))
                   (lookup-key map [remap self-insert-command])
                   (with-temp-buffer
                     (use-local-map map)
                     (key-binding (kbd "TAB")))))))

;; Dump every batch-loaded GNU mode map from the current source matrix.
(dolist (map-name '(
  Buffer-menu-mode-map awk-mode-map bash-ts-mode-map c++-mode-map calc-trail-mode-map
  calendar-mode-map clean-mode-map comint-mode-map compilation-shell-minor-mode-map completion-in-region-mode-map
  completion-list-mode-map context-menu-mode-map diff-minor-mode-map edit-abbrevs-mode-map elisp-byte-code-mode-map
  eshell-arg-mode-map eshell-command-mode-map eshell-proc-mode-map find-function-mode-map idl-mode-map
  inferior-emacs-lisp-mode-map inferior-python-mode-map isearch-mode-map java-mode-map lisp-data-mode-map
  lisp-mode-map messages-buffer-mode-map minibuffer-inactive-mode-map minibuffer-mode-map mode-line-column-line-number-mode-map
  mouse-shift-adjust-mode-map objc-mode-map occur-edit-mode-map occur-mode-map org-cdlatex-mode-map
  org-src-mode-map orgtbl-mode-map outline-minor-mode-map outline-mode-map paragraph-indent-text-mode-map
  pike-mode-map process-menu-mode-map python-base-mode-map python-ts-mode-map read-extended-command-mode-map
  sh-base-mode-map sh-mode-map shell-command-mode-map tab-bar-history-mode-map tab-bar-mode-map
  tab-switcher-mode-map tabulated-list-mode-map treesit--explorer-tree-mode-map treesit-explore-mode-map vc-bzr-log-view-mode-map
  vc-cvs-log-view-mode-map vc-dir-git-mode-map vc-git-log-edit-mode-map vc-git-region-history-mode-map vc-hg-log-edit-mode-map
  vc-hg-region-history-mode-map vc-log-mode-map vc-rcs-log-view-mode-map vc-sccs-log-view-mode-map vc-svn-log-view-mode-map
  visual-line-mode-map xref--transient-buffer-mode-map xref--xref-buffer-mode-map xref-edit-mode-map xref-mouse-mode-map authinfo-mode-map bibtex-mode-map dig-mode-map doc-view--text-view-mode-map doc-view-minor-mode-map doc-view-mode-map doc-view-presentation-mode-map epa-info-mode-map epa-key-list-mode-map epa-key-mode-map eshell-cmpl-mode-map eshell-hist-mode-map eshell-mode-map eshell-pred-mode-map eshell-prompt-mode-map eshell-var-mode-map eww-bookmark-mode-map eww-buffers-mode-map eww-history-mode-map eww-mode-map grep-edit-mode-map grep-mode-map image-minor-mode-map image-mode-map mail-mode-map message-mode-map mml-mode-map smime-mode-map url-cookie-mode-map vtable-header-mode-map))
  (when (and (eq map-name 'lisp-data-mode-map) (fboundp 'lisp-data-mode))
    (with-temp-buffer (lisp-data-mode)))
  (par-cxkeys1--dump-map map-name
                         (par-cxkeys1--bound-map map-name)))
