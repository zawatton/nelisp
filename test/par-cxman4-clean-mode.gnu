(fundamental-mode "abc" nil 0 t)
(fundamental-mode 1 1 0)
(wrong-number-of-arguments (#[nil ((delay-mode-hooks (kill-all-local-variables) (setq major-mode 'clean-mode) (setq mode-name "Clean") nil (use-local-map clean-mode-map) (set-syntax-table clean-mode-syntax-table) (setq local-abbrev-table clean-mode-abbrev-table) (kill-all-local-variables t) (let ((inhibit-read-only t)) (dolist (overlay (overlays-in (point-min) (point-max))) (delete-overlay overlay)) (set-text-properties (point-min) (point-max) nil) (setq-local yank-excluded-properties t))) (run-mode-hooks 'clean-mode-hook)) nil nil "A mode that removes all overlays and text properties.

This mode runs the hook `clean-mode-hook', as the final or penultimate
step during initialization.

\\{clean-mode-map}" nil] 1))
