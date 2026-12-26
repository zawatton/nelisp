;;; emacs-cc-toolbar-width-1.el --- Batch frame toolbar width -*- lexical-binding: t; -*-

(unless (fboundp 'tool-bar-pixel-width)
  (defun tool-bar-pixel-width (&optional _frame)
    "Return FRAME's side toolbar width in pixels."
    ;; The batch frame has no left or right toolbar, and GNU does not look
    ;; at FRAME there.
    0))

(provide 'emacs-cc-toolbar-width-1)
;;; emacs-cc-toolbar-width-1.el ends here
