;;; par-cxpkg2-major-mode-suspended-local.el --- permanent mode state -*- lexical-binding: t; -*-
(prin1 (and (local-variable-if-set-p 'major-mode--suspended)
            (get 'major-mode--suspended 'permanent-local)))
(terpri)
