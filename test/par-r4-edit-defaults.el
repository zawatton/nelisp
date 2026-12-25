;;; par-r4-edit-defaults.el --- Defaults shared with simple.el -*- lexical-binding: t; -*-

(dolist (option '(kill-ring-max line-move-ignore-invisible auto-fill-inhibit-regexp
                  kill-whole-line kill-do-not-save-duplicates kill-read-only-ok
                  kill-transform-function kill-append-merge-undo
                  yank-excluded-properties yank-pop-change-selection
                  copy-region-blink-delay))
  (prin1 (list option (default-value option)))
  (terpri))
