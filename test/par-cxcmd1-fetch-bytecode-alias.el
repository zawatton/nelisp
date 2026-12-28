;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-match-data))
  (defalias (quote fetch-bytecode) (function ignore)))
(call-interactively (quote fetch-bytecode))
(princ (format "command=%S result=%S\\n"
               (commandp (quote fetch-bytecode))
               (fetch-bytecode)))
