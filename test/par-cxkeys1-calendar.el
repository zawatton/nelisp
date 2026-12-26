;;; par-cxkeys1-calendar.el --- Calendar scrollbar bindings -*- lexical-binding: t; -*-

(require 'calendar)
(dolist (key '([vertical-scroll-bar mouse-1]
               [vertical-scroll-bar drag-mouse-1]
               [vertical-scroll-bar mouse-3]
               [vertical-scroll-bar drag-mouse-3]))
  (princ (format "%s => %S\n" (key-description key)
                 (lookup-key calendar-mode-map key))))
