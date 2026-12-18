;;; nelisp-regexp-native-layout.el --- Native character context ABI -*- lexical-binding: t; -*-
;; Capture vector roots, shared by the compiler/context helpers and host builder.
;; Slots 0..459 retain the existing capture/ASCII-map layout; 460..464 retain
;; buffer/category context. No additional raw scratch region is allocated.
(defconst nelisp-rx-context-map-slot 204)
(defconst nelisp-rx-context-syntax-slot 465)
(defconst nelisp-rx-context-scripts-slot 466)
(defconst nelisp-rx-context-categories-slot 467)
(defconst nelisp-rx-context-combining-slot 468)
(defconst nelisp-rx-context-separating-slot 469)
(defconst nelisp-rx-context-length 470)
(provide 'nelisp-regexp-native-layout)
