;;; nelisp-native-value-abi.el --- Prepared native value ABI  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defconst nelisp-value-layout-version 1
  "Version of NeLisp's Lisp value tags and object layouts.
Increment this version when a Doc 252 stage changes a tag or object
layout, and at stage 7.  Native compilation uses it as an input to the
NeLisp .eln ABI hash.")

(defconst nelisp-native-value-abi--preparation-id
  "nelisp-native-value-word-v3-preparation"
  "Artifact ID for opt-in fixtures using the current WORD encoding.")

(defconst nelisp-native-value-abi--activation-id
  "nelisp-native-value-word-v3"
  "Artifact ID reserved for the coordinated value-layout activation.")

(defconst nelisp-native-value-abi--exports
  '(("nc_run_words_v3" text 6)
    ("nl_native_call_word_v3" text 6))
  "Value-bearing entry points in the new native row ABI.
This inventory describes the planned contract, including the WORD provider
introduced during preparation.  Root registration and machine-specific
imports are described by their separate contracts.")

(defun nelisp-native-value-abi-preparation-contract ()
  "Return an independent copy of the dormant native value contract."
  (list :id (copy-sequence nelisp-native-value-abi--preparation-id)
        :word-bytes 8
        :exports (mapcar (lambda (entry)
                           (list (copy-sequence (car entry))
                                 (nth 1 entry) (nth 2 entry)))
                         nelisp-native-value-abi--exports)))

(defun nelisp-native-value-abi-preparation-id-matches-p (id)
  "Return non-nil if ID identifies the opt-in preparation contract."
  (equal id nelisp-native-value-abi--preparation-id))

(provide 'nelisp-native-value-abi)

;;; nelisp-native-value-abi.el ends here
