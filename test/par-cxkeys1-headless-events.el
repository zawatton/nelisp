;;; par-cxkeys1-headless-events.el --- Batch GUI event bindings -*- lexical-binding: t; -*-

(when (fboundp (intern "emacs-parity-misc--remove-headless-gui-bindings"))
  (emacs-parity-misc--remove-headless-gui-bindings))
(dolist (keys '([wheel-down] [wheel-up] [C-wheel-down] [M-wheel-up]
                  [S-wheel-left] [header-line wheel-up] [mode-line mouse-4]
                  [left-fringe wheel-down] [horizontal-scroll-bar wheel-up]
                  [vertical-scroll-bar mouse-1] [touchscreen-pinch]))
  (princ (format "%s => %S\n" (key-description keys)
                 (lookup-key global-map keys))))
