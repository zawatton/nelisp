;;; nelisp-regexp-native-layout.el --- Native character context ABI -*- lexical-binding: t; -*-
;; Capture vector roots, shared by the compiler/context helpers and host builder.
;; Slots 0..459 retain the existing capture/ASCII-map layout; 460..464 retain
;; buffer/category context. No additional raw scratch region is allocated.
(require 'nelisp-native-char-layout)
(defconst nelisp-rx-context-map-slot 204)
(defconst nelisp-rx-context-syntax-slot 465)
(defconst nelisp-rx-context-scripts-slot 466)
(defconst nelisp-rx-context-categories-slot 467)
(defconst nelisp-rx-context-combining-slot 468)
(defconst nelisp-rx-context-separating-slot 469)
(defconst nelisp-rx-context-case-owner-slot 470)
(defconst nelisp-rx-context-length 471)
(defconst nelisp-rx-posix-words 35)
;; Live category owner descriptor: explicit table map and buffer symbol.
(defconst nelisp-rx-category-default-slot 0)
(defconst nelisp-rx-category-buffers-slot 1)
(defconst nelisp-rx-category-current-slot 2)
(defconst nelisp-rx-category-context-length 3)
(provide 'nelisp-regexp-native-layout)
