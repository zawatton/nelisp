;;; par-cxkeys1-global-events.el --- Batch global GUI event keys -*- lexical-binding: t; -*-

(require 'tab-line)

(dolist (key '([tool-bar]
               [tab-line down-mouse-3] [tab-line drag-mouse-1]
               [tab-line mouse-4] [tab-line mouse-5]
               [tab-line wheel-up] [tab-line wheel-down]
               [tab-line wheel-left] [tab-line wheel-right]
               [tab-line S-mouse-4] [tab-line S-mouse-5]
               [tab-line S-wheel-up] [tab-line S-wheel-down]
               [tab-line S-wheel-left] [tab-line S-wheel-right]))
  (princ (format "%s => %S\n" (key-description key)
                 (lookup-key global-map key))))
