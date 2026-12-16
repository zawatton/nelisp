;;; par-window-geometry-scroll-neither.el --- Scroll geometry (neither) -*- lexical-binding: t; -*-

(load (expand-file-name "window-geometry-scroll-fixture.el"
                        (file-name-directory load-file-name)) nil t)
(par-window-geometry-scroll nil nil)
