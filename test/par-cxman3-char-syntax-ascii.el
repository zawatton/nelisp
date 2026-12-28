;; -*- lexical-binding: t; -*-
(set-syntax-table (if (fboundp 'emacs-syntax-table-standard)
                      (emacs-syntax-table-standard)
                    (standard-syntax-table)))
(prin1 (mapcar #'char-syntax (number-sequence 0 127)))
(terpri)
