;;; par-loadup-names.el --- the names GNU keeps from loadup.el  -*- lexical-binding: t; -*-
(princ (format "%S\n" (list (boundp 'load--bin-dest-dir) load--bin-dest-dir
                            (boundp 'load--eln-dest-dir) load--eln-dest-dir
                            (fboundp 'load--fixup-all-elns)
                            (func-arity 'load--fixup-all-elns)
                            (load--fixup-all-elns))))
