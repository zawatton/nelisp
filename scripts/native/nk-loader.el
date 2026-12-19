;;; nk-loader.el --- Fixed-order native kit loader -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(defconst nk-loader-directory
  (file-name-directory (or load-file-name buffer-file-name)))
(load (expand-file-name "nk-registry.el" nk-loader-directory) nil t)
(load (expand-file-name "nk-layout.el" nk-loader-directory) nil t)
(load (expand-file-name "nk-mem.el" nk-loader-directory) nil t)
(load (expand-file-name "nk-value.el" nk-loader-directory) nil t)
(load (expand-file-name "nk-hash.el" nk-loader-directory) nil t)
(load (expand-file-name "nk-search.el" nk-loader-directory) nil t)
(load (expand-file-name "nk-chars.el" nk-loader-directory) nil t t)
(load (expand-file-name "nk-text.el" nk-loader-directory) nil t t)
;; Future modules register providers here in dependency order. Loading never
;; appends target definitions: each old insertion site requests its own family.
(provide 'nk-loader)
