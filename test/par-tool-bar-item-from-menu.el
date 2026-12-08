;;; par-tool-bar-item-from-menu.el --- Toolbar items copied from menus -*- lexical-binding: t; -*-

(require 'tool-bar)

(let ((toolbar (make-sparse-keymap)))
  (tool-bar-local-item-from-menu 'find-file "new" toolbar global-map)
  (prin1 toolbar)
  (terpri))

(defvar par-tbi-file-menu nil)
(let* ((from (make-sparse-keymap))
       (bar (make-sparse-keymap))
       (parent (make-sparse-keymap))
       (toolbar (make-sparse-keymap))
       (par-tbi-file-menu (make-sparse-keymap))
       (original '(menu-item "Visit fixture" par-tbi-open
                            :enable (buffer-file-name)
                            :help "Open the fixture")))
  (fset 'par-tbi-file-menu par-tbi-file-menu)
  (unwind-protect
      (progn
        (define-key from [menu-bar] bar)
        (set-keymap-parent bar parent)
        (define-key parent [file] '(menu-item "File" par-tbi-file-menu))
        (define-key par-tbi-file-menu [visit] original)
        (define-key par-tbi-file-menu [save]
                    '(menu-item "Save fixture" par-tbi-save
                                :enable (buffer-modified-p)
                                :help "Save the fixture"))
        (tool-bar-local-item-from-menu 'par-tbi-open "open" toolbar from
                                      :visible '(buffer-live-p (current-buffer)))
        (tool-bar-local-item-from-menu 'par-tbi-save "save" toolbar from)
        (prin1 toolbar)
        (terpri)
        (prin1 (list 'source-preserved (equal (cdr (assq 'visit (cdr par-tbi-file-menu))) original)))
        (terpri))
    (fmakunbound 'par-tbi-file-menu)))
