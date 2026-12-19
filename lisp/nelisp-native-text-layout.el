;;; nelisp-native-text-layout.el --- Shared gap descriptor ABI -*- lexical-binding: t; -*-
;; Negative text addresses name this descriptor. All fields are raw u64s.
(defconst nelisp-nk-text-base-offset 0)
(defconst nelisp-nk-text-gap-byte-offset 8)
(defconst nelisp-nk-text-gap-size-offset 16)
(defconst nelisp-nk-text-descriptor-bytes 24)
(provide 'nelisp-native-text-layout)
