;;; par-frame-initial-terminal.el --- frame-initial-p of terminals -*- lexical-binding: t -*-

;;; Code:

(dolist (object (append (list nil t (current-buffer) (selected-window) "initial_terminal")
                        (frame-list) (terminal-list)))
  (prin1 (and (frame-initial-p object) t))
  (terpri))

;;; par-frame-initial-terminal.el ends here
