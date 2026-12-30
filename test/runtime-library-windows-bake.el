;;; Bake the cold image of the captured Windows reader. -*- lexical-binding: t; -*-
;; Run with NELISP_STANDALONE_TARGET=windows-x86_64,
;; NELISP_STANDALONE_NATIVE_COMPILER_COLD=0, NELISP_STANDALONE_COLD_RUNNER=wine
;; and a WINEPREFIX; NELISP_BAKE_EXE names the reader linked by the capture.
;; The image is written to EXE.cold.  The reader imports winsqlite3.dll, which
;; Wine does not provide; a stand-in must be next to it.
(require 'nelisp-standalone-build)

(nelisp-standalone--build-cold-image
 (or (getenv "NELISP_BAKE_EXE") (error "Missing NELISP_BAKE_EXE")))
(princ "BAKE-DONE\n")
