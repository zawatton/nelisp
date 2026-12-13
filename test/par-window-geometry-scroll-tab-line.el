;;; par-window-geometry-scroll-tab-line.el --- Scroll geometry (tab-line) -*- lexical-binding: t; -*-

(load (expand-file-name "window-geometry-scroll-fixture.el"
                        (file-name-directory load-file-name)) nil t)
(par-window-geometry-scroll nil t)
