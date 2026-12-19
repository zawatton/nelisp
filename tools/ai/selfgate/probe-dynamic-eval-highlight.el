;;; probe-dynamic-eval-highlight.el --- One 500-string callee probe -*- lexical-binding: t; -*-
(when (fboundp 'nemacs-runtime-dump-reinit) (nemacs-runtime-dump-reinit))
(defvar selfgate-sink nil)
(load (expand-file-name "ir-dynamic-eval-highlight-row.el"
                        (file-name-directory load-file-name)) nil t t)
(selfgate-dynamic-eval-highlight 1)
