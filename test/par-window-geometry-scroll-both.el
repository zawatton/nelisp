;;; par-window-geometry-scroll-both.el --- Scroll geometry (both) -*- lexical-binding: t; -*-

(load (expand-file-name "window-geometry-scroll-fixture.el"
                        (file-name-directory load-file-name)) nil t)
(par-window-geometry-scroll t t)
