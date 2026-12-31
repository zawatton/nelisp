;;; par-plain-network-stream.el --- network-stream loads by itself  -*- lexical-binding: t; -*-
;; A plain start stopped at the abbrev table of a mode which network-stream loads (2026-12-31).
(princ (format "%S\n" (require 'network-stream)))
(princ (format "%S\n" (fboundp 'open-network-stream)))
