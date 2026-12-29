;;; par-cxkeys1-wheel.el --- Headless wheel map state -*- lexical-binding: t; -*-
(princ (format "wheel-mode=%S installed=%S global-wheel=%S header-wheel=%S scroll-wheel=%S\n"
               (and (boundp 'mouse-wheel-mode) mouse-wheel-mode)
               (and (boundp 'mouse-wheel--installed-bindings-alist)
                    (and mouse-wheel--installed-bindings-alist t))
               (lookup-key global-map [wheel-up])
               (lookup-key global-map [header-line wheel-up])
               (lookup-key global-map [vertical-scroll-bar wheel-up])))
