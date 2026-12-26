(load "/opt/emacs-test/src/keyboard-tests.el" nil t t)
(setq local-function-key-map (make-sparse-keymap))
(set-keymap-parent local-function-key-map function-key-map)
(ert-run-tests-batch "keyboard")
