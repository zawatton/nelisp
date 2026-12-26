;;; par-cxkeys1-menu.el --- Menu condition and filter forms -*- lexical-binding: t; -*-
(princ (format "vc-menu=%S\n" (lookup-key menu-bar-tools-menu [vc])))
(princ (format "rmail-menu=%S\n" (lookup-key menu-bar-tools-menu [rmail])))
(princ (format "compose-menu=%S\n" (lookup-key menu-bar-tools-menu [compose-mail])))
(princ (format "vc-bound=%S vc-root=%S tool-vc=%S\n"
               (boundp 'vc-menu-map)
               (and (boundp 'vc-menu-map) (lookup-key vc-menu-map [vc-dir-root]))
               (and (boundp 'menu-bar-tools-menu)
                    (lookup-key menu-bar-tools-menu [vc]))))
