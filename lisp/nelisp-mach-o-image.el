;;; nelisp-mach-o-image.el --- Mach-O programs and dylibs for dyld  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `nelisp-mach-o-write-executable' writes one fixed program shape: no
;; imports, no relocated pointers, one exported symbol.  This file writes
;; the general arm64 images dyld loads:
;;
;;   MH_EXECUTE  with LC_MAIN, imports from any dylib, pointers in data
;;   MH_DYLIB    with an install name, versions and an exports trie
;;   MH_BUNDLE   a module for dlopen, without an install name
;;
;; Layout (16 KiB pages; no page is ever writable and executable):
;;
;;   __PAGEZERO    MH_EXECUTE only, 4 GiB
;;   __TEXT        r-x  header, load commands, __text, __stubs, __const
;;   __DATA_CONST  rw-  __got, __const with pointers; dyld makes it r--
;;   __DATA        rw-  __data, __bss
;;   __LINKEDIT    r--  chained fixups, exports trie, function starts,
;;                      symbols, code signature
;;
;; Imports are bound through LC_DYLD_CHAINED_FIXUPS (DYLD_CHAINED_PTR_64),
;; not through the older LC_DYLD_INFO opcodes: every arm64 macOS reads
;; them, and one table serves binds and rebases.  Each import gets a
;; __got slot, and each imported function also a __stubs entry, so a plain
;; `bl' reaches it.  All binding is done at load time; there is no lazy
;; binding.
;;
;; `nelisp-mach-o-image-link' is the entry point for linker units; it plays the
;; part of `nelisp-link-units-dynamic' for ELF.  Symbol names follow the
;; rule of the object writer: a name without a leading underscore gets
;; one.  C's `_exit' must therefore be spelled `__exit'.
;;
;; What was checked, and that nothing here ran on a Mac, is recorded in
;; docs/design/151-arm64-targets.org.

;;; Code:

(require 'cl-lib)
(require 'nelisp-mach-o-write)
(require 'nelisp-mach-o-codesign)
(require 'nelisp-static-linker)

(defconst nelisp-mach-o-image--mh-dylib 6 "MH_DYLIB.")
(defconst nelisp-mach-o-image--mh-bundle 8 "MH_BUNDLE.")
(defconst nelisp-mach-o-image--flags #x85
  "MH_NOUNDEFS | MH_DYLDLINK | MH_TWOLEVEL.")
(defconst nelisp-mach-o-image--flag-pie #x200000 "MH_PIE.")
(defconst nelisp-mach-o-image--flag-no-reexports #x100000
  "MH_NO_REEXPORTED_DYLIBS.")
(defconst nelisp-mach-o-image--lc-id-dylib #x0D "LC_ID_DYLIB.")
(defconst nelisp-mach-o-image--lc-load-weak-dylib #x80000018
  "LC_LOAD_WEAK_DYLIB.")
(defconst nelisp-mach-o-image--lc-rpath #x8000001C "LC_RPATH.")
(defconst nelisp-mach-o-image--section-stubs-flags #x80000408
  "S_SYMBOL_STUBS | S_ATTR_PURE_INSTRUCTIONS | S_ATTR_SOME_INSTRUCTIONS.")
(defconst nelisp-mach-o-image--section-got-flags 6
  "S_NON_LAZY_SYMBOL_POINTERS.")
(defconst nelisp-mach-o-image--segment-read-only #x10 "SG_READ_ONLY.")
(defconst nelisp-mach-o-image--page #x4000
  "Page size of macOS on Apple silicon.")
(defconst nelisp-mach-o-image--stub-size 12
  "Bytes of one import stub: ADRP, LDR, BR.")
(defconst nelisp-mach-o-image--header-pad 32
  "Free bytes kept after the load commands.
Enough for LC_CODE_SIGNATURE when an unsigned image is signed later.")
(defconst nelisp-mach-o-image--minos "12.0"
  "Default minimum macOS version.")
(defconst nelisp-mach-o-image--libsystem
  '(:path "/usr/lib/libSystem.B.dylib" :current "1.0" :compatibility "1.0")
  "The dylib every image loads when the caller names none.")

;;;; Small encoders

(defmacro nelisp-mach-o-image--bytes (&rest body)
  "Run BODY in a unibyte buffer and return what it inserted.
BODY appends with `nelisp-mach-o-image--u8' and its siblings."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (set-buffer-multibyte nil)
     ,@body
     (buffer-string)))

(defun nelisp-mach-o-image--u32 (&rest values)
  "Append VALUES to the current buffer as 32-bit words."
  (dolist (v values)
    (nelisp-mach-o--write-le32 (current-buffer) v)))

(defun nelisp-mach-o-image--u64 (&rest values)
  "Append VALUES to the current buffer as 64-bit words."
  (dolist (v values)
    (nelisp-mach-o--write-le64 (current-buffer) v)))

(defun nelisp-mach-o-image--pad-to (bytes size)
  "Return BYTES followed by zeros up to SIZE bytes."
  (concat bytes (make-string (- size (length bytes)) 0)))

(defun nelisp-mach-o-image--aligned (bytes align)
  "Return BYTES followed by zeros up to a multiple of ALIGN."
  (nelisp-mach-o-image--pad-to
   bytes (nelisp-mach-o--align-up (length bytes) align)))

(defun nelisp-mach-o-image--name (name)
  "Return symbol NAME as the unibyte bytes the file holds."
  (encode-coding-string (nelisp-mach-o--normalize-symbol-name name) 'utf-8 t))

;;;; Exports trie

(defun nelisp-mach-o-image--common-prefix (a b)
  "Return the length of the common prefix of the strings A and B."
  (let ((i 0) (n (min (length a) (length b))))
    (while (and (< i n) (= (aref a i) (aref b i)))
      (setq i (1+ i)))
    i))

(defun nelisp-mach-o-image--trie-node (entries skip)
  "Return the trie node for ENTRIES, whose names share SKIP leading bytes.
ENTRIES is a sorted list of (NAME . ADDRESS).  A node is a vector of its
terminal bytes, its children as (EDGE . NODE), and its file offset."
  (let ((terminal "") (children nil))
    (when (and entries (= (length (caar entries)) skip))
      ;; Flags 0: a regular symbol at an offset from the image base.
      (setq terminal (concat (unibyte-string 0)
                             (nelisp-mach-o--uleb128 (cdar entries)))
            entries (cdr entries)))
    (while entries
      (let* ((first (car entries))
             (byte (aref (car first) skip))
             (group (list first)))
        (setq entries (cdr entries))
        (while (and entries (= byte (aref (caar entries) skip)))
          (push (car entries) group)
          (setq entries (cdr entries)))
        ;; GROUP is reversed: its first and last names are the extremes, so
        ;; what these two share, the whole group shares.
        (let ((end (nelisp-mach-o-image--common-prefix
                    (car first) (car (car group)))))
          (push (cons (substring (car first) skip end)
                      (nelisp-mach-o-image--trie-node (nreverse group) end))
                children))))
    (vector terminal (nreverse children) 0)))

(defun nelisp-mach-o-image--trie-nodes (node)
  "Return NODE and everything below it, parents first."
  (let ((out nil) (work (list node)))
    (while work
      (let ((n (pop work)))
        (push n out)
        (setq work (append (mapcar #'cdr (aref n 1)) work))))
    (nreverse out)))

(defun nelisp-mach-o-image--trie-bytes (node)
  "Return the bytes of the trie NODE, using the offsets of its children."
  (let ((terminal (aref node 0)))
    (concat (nelisp-mach-o--uleb128 (length terminal))
            terminal
            (unibyte-string (length (aref node 1)))
            (mapconcat (lambda (child)
                         (concat (car child) (unibyte-string 0)
                                 (nelisp-mach-o--uleb128 (aref (cdr child) 2))))
                       (aref node 1) ""))))

(defun nelisp-mach-o-image-exports-trie (exports)
  "Return the LC_DYLD_EXPORTS_TRIE payload for EXPORTS.
EXPORTS is a list of (NAME . OFFSET), the offset counted from the image
base.  Names are written as they are.  No exports give no bytes."
  (if (null exports)
      ""
    (let* ((sorted (sort (copy-sequence exports)
                         (lambda (a b) (string< (car a) (car b)))))
           (tail sorted))
      (while (cdr tail)
        (when (equal (caar tail) (car (cadr tail)))
          (signal 'error (list :mach-o-duplicate-export (caar tail))))
        (setq tail (cdr tail)))
      (let ((nodes (nelisp-mach-o-image--trie-nodes
                    (nelisp-mach-o-image--trie-node sorted 0)))
            (moved t))
        ;; The size of a node depends on the offsets of its children.
        ;; Offsets only grow, so repeating the placement ends.
        (while moved
          (setq moved nil)
          (let ((offset 0))
            (dolist (node nodes)
              (unless (= offset (aref node 2))
                (aset node 2 offset)
                (setq moved t))
              (setq offset (+ offset
                              (length (nelisp-mach-o-image--trie-bytes
                                       node)))))))
        (mapconcat #'nelisp-mach-o-image--trie-bytes nodes "")))))

;;;; Description of an image

(defun nelisp-mach-o-image--size (section)
  "Return the size of SECTION, a string, a byte count or nil."
  (cond ((null section) 0)
        ((integerp section) section)
        (t (length section))))

(defun nelisp-mach-o-image--dylibs (spec)
  "Return the dylibs SPEC loads as a list of plists."
  (mapcar (lambda (dylib)
            (if (stringp dylib)
                (list :path dylib :current "1.0" :compatibility "1.0")
              dylib))
          (or (plist-get spec :dylibs)
              (list nelisp-mach-o-image--libsystem))))

(defun nelisp-mach-o-image--ordinal (import dylibs)
  "Return the library ordinal of IMPORT among DYLIBS.
The `:dylib' of an import is the path of one of DYLIBS, nil for the first,
`flat' for a search of all loaded images, or `main' for the main program."
  (let ((dylib (plist-get import :dylib)))
    (cond
     ((null dylib) 1)
     ((eq dylib 'flat) #xFE)
     ((eq dylib 'main) #xFF)
     (t (or (let ((i 1) found)
              (dolist (d dylibs found)
                (when (and (null found) (equal dylib (plist-get d :path)))
                  (setq found i))
                (setq i (1+ i))))
            (signal 'error (list :mach-o-import-from-unlisted-dylib
                                 (plist-get import :name) dylib)))))))

(defun nelisp-mach-o-image--plan (spec)
  "Return the segments of SPEC, a list of plists, without addresses.
Each segment has `:name', `:prot', `:flags' and `:sections'; a section has
`:key', `:name', `:size', `:align' (log2), `:flags', `:reserved1',
`:reserved2' and `:zerofill'."
  (let* ((imports (plist-get spec :imports))
         (functions (cl-count-if-not (lambda (i) (plist-get i :data)) imports))
         (rodata (nelisp-mach-o-image--size (plist-get spec :rodata)))
         (data (nelisp-mach-o-image--size (plist-get spec :data)))
         (bss (or (plist-get spec :bss-size) 0))
         (rodata-section
          (and (> rodata 0)
               (list :key 'rodata :name "__const" :size rodata :align 3
                     :flags 0)))
         (relocated (plist-get spec :rodata-pointers))
         (const (delq nil
                      (list (and imports
                                 (list :key 'got :name "__got"
                                       :size (* 8 (length imports)) :align 3
                                       :flags
                                       nelisp-mach-o-image--section-got-flags
                                       ;; Stubs own the first entries of
                                       ;; the indirect symbol table.
                                       :reserved1 functions))
                            (and relocated rodata-section))))
         (writable (delq nil
                         (list (and (> data 0)
                                    (list :key 'data :name "__data" :size data
                                          :align 3 :flags 0))
                               (and (> bss 0)
                                    (list :key 'bss :name "__bss" :size bss
                                          :align 4 :zerofill t
                                          :flags
                                          nelisp-mach-o--s-zerofill))))))
    (delq
     nil
     (list
      (and (eq (plist-get spec :filetype) 'execute)
           (list :name "__PAGEZERO" :prot 0 :flags 0))
      (list :name "__TEXT" :prot nelisp-mach-o--vm-prot-rx :flags 0
            :sections
            (delq nil
                  (list
                   (list :key 'text :name "__text" :align 4
                         :size (nelisp-mach-o-image--size
                                (plist-get spec :text))
                         :flags nelisp-mach-o--section-text-flags)
                   (and (> functions 0)
                        (list :key 'stubs :name "__stubs" :align 2
                              :size (* nelisp-mach-o-image--stub-size
                                       functions)
                              :flags
                              nelisp-mach-o-image--section-stubs-flags
                              :reserved1 0
                              :reserved2 nelisp-mach-o-image--stub-size))
                   (and (not relocated) rodata-section))))
      (and const
           (list :name "__DATA_CONST" :prot nelisp-mach-o--vm-prot-rw
                 :flags nelisp-mach-o-image--segment-read-only
                 :sections const))
      (and writable
           (list :name "__DATA" :prot nelisp-mach-o--vm-prot-rw :flags 0
                 :sections writable))
      (list :name "__LINKEDIT" :prot nelisp-mach-o--vm-prot-r :flags 0)))))

(defun nelisp-mach-o-image--string-command-size (offset string)
  "Return the size of a load command with STRING at OFFSET."
  (nelisp-mach-o--align-up (+ offset (string-bytes string) 1) 8))

(defun nelisp-mach-o-image--dylib-command (cmd path timestamp current compat)
  "Append the dylib_command CMD for PATH.
TIMESTAMP, CURRENT and COMPAT fill the remaining fields."
  (let ((size (nelisp-mach-o-image--string-command-size 24 path)))
    (nelisp-mach-o-image--u32 cmd size 24 timestamp
                              (nelisp-mach-o--version current)
                              (nelisp-mach-o--version compat))
    (nelisp-mach-o--write-fixed-string (current-buffer) path (- size 24))))

(defun nelisp-mach-o-image--commands (spec segments linkedit)
  "Return the load commands of SPEC as (COUNT . BYTES).
SEGMENTS is the plan, with addresses once it has been placed.  LINKEDIT
is a plist of the offsets and sizes in __LINKEDIT; anything missing
counts as 0, so that the size is known before the values are."
  (let* ((count 0)
         (filetype (plist-get spec :filetype))
         (minos (nelisp-mach-o--version
                 (or (plist-get spec :minos) nelisp-mach-o-image--minos)))
         (sdk (if (plist-get spec :sdk)
                  (nelisp-mach-o--version (plist-get spec :sdk))
                minos))
         (link (lambda (key) (or (plist-get linkedit key) 0)))
         (data-command
          (lambda (cmd offset size)
            (nelisp-mach-o--lc-linkedit-data
             (current-buffer) cmd (funcall link offset) (funcall link size))
            (setq count (1+ count))))
         (bytes
          (nelisp-mach-o-image--bytes
            (dolist (segment segments)
              (let ((sections (plist-get segment :sections)))
                (nelisp-mach-o-image--u32
                 nelisp-mach-o--lc-segment-64
                 (+ nelisp-mach-o--segment-command-size
                    (* nelisp-mach-o--section-size (length sections))))
                (nelisp-mach-o--write-fixed-string
                 (current-buffer) (plist-get segment :name) 16)
                (nelisp-mach-o-image--u64
                 (or (plist-get segment :address) 0)
                 (or (plist-get segment :vmsize) 0)
                 (or (plist-get segment :offset) 0)
                 (or (plist-get segment :filesize) 0))
                (nelisp-mach-o-image--u32
                 (plist-get segment :prot) (plist-get segment :prot)
                 (length sections) (plist-get segment :flags))
                (dolist (section sections)
                  (nelisp-mach-o--write-fixed-string
                   (current-buffer) (plist-get section :name) 16)
                  (nelisp-mach-o--write-fixed-string
                   (current-buffer) (plist-get segment :name) 16)
                  (nelisp-mach-o-image--u64
                   (or (plist-get section :address) 0)
                   (plist-get section :size))
                  (nelisp-mach-o-image--u32
                   (if (plist-get section :zerofill) 0
                     (or (plist-get section :offset) 0))
                   (plist-get section :align)
                   0 0                  ; no relocations in an image
                   (plist-get section :flags)
                   (or (plist-get section :reserved1) 0)
                   (or (plist-get section :reserved2) 0)
                   0))
                (setq count (1+ count))))
            (when (eq filetype 'dylib)
              (nelisp-mach-o-image--dylib-command
               nelisp-mach-o-image--lc-id-dylib
               (plist-get spec :install-name) 1
               (or (plist-get spec :current-version) "1.0")
               (or (plist-get spec :compatibility-version) "1.0"))
              (setq count (1+ count)))
            (funcall data-command nelisp-mach-o--lc-dyld-chained-fixups
                     :fixups-offset :fixups-size)
            (funcall data-command nelisp-mach-o--lc-dyld-exports-trie
                     :trie-offset :trie-size)
            (nelisp-mach-o-image--u32
             nelisp-mach-o--lc-symtab nelisp-mach-o--symtab-command-size
             (funcall link :symbols-offset) (funcall link :symbols-count)
             (funcall link :strings-offset) (funcall link :strings-size))
            (let ((locals (funcall link :locals))
                  (externals (funcall link :externals)))
              (nelisp-mach-o-image--u32
               nelisp-mach-o--lc-dysymtab 80
               0 locals locals externals
               (+ locals externals) (funcall link :undefined)
               0 0 0 0 0 0
               (funcall link :indirect-offset) (funcall link :indirect-count)
               0 0 0 0))
            (setq count (+ 2 count))
            (when (eq filetype 'execute)
              (nelisp-mach-o-image--u32 nelisp-mach-o--lc-load-dylinker 32 12)
              (nelisp-mach-o--write-fixed-string
               (current-buffer) "/usr/lib/dyld" 20)
              (setq count (1+ count)))
            (nelisp-mach-o-image--u32 nelisp-mach-o--lc-uuid 24)
            (nelisp-mach-o--write-bytes
             (current-buffer)
             (or (plist-get linkedit :uuid) (make-string 16 0)))
            (nelisp-mach-o-image--u32
             nelisp-mach-o--lc-build-version 24 1 minos sdk 0
             nelisp-mach-o--lc-source-version 16 0 0)
            (setq count (+ 3 count))
            (when (eq filetype 'execute)
              (nelisp-mach-o-image--u32 nelisp-mach-o--lc-main 24)
              (nelisp-mach-o-image--u64 (funcall link :entry)
                                        (or (plist-get spec :stack-size) 0))
              (setq count (1+ count)))
            (dolist (dylib (nelisp-mach-o-image--dylibs spec))
              (nelisp-mach-o-image--dylib-command
               (if (plist-get dylib :weak)
                   nelisp-mach-o-image--lc-load-weak-dylib
                 nelisp-mach-o--lc-load-dylib)
               (plist-get dylib :path) 2
               (or (plist-get dylib :current) "1.0")
               (or (plist-get dylib :compatibility) "1.0"))
              (setq count (1+ count)))
            (dolist (rpath (plist-get spec :rpaths))
              (let ((size (nelisp-mach-o-image--string-command-size 12 rpath)))
                (nelisp-mach-o-image--u32 nelisp-mach-o-image--lc-rpath size 12)
                (nelisp-mach-o--write-fixed-string
                 (current-buffer) rpath (- size 12))
                (setq count (1+ count))))
            (funcall data-command nelisp-mach-o--lc-function-starts
                     :starts-offset :starts-size)
            (funcall data-command nelisp-mach-o--lc-data-in-code
                     :symbols-offset :none))))
    (cons count bytes)))

(defun nelisp-mach-o-image--place (spec)
  "Return the segments of SPEC with every address and file offset set.
The size of __LINKEDIT stays open; it depends on the contents."
  (let* ((segments (nelisp-mach-o-image--plan spec))
         (page nelisp-mach-o-image--page)
         (commands (length (cdr (nelisp-mach-o-image--commands
                                 spec segments nil))))
         (base (if (eq (plist-get spec :filetype) 'execute)
                   nelisp-mach-o--exe-text-vmaddr
                 0))
         (address base)
         (offset 0)
         (out nil))
    (dolist (segment segments (nreverse out))
      (if (equal (plist-get segment :name) "__PAGEZERO")
          (push (append segment (list :address 0 :vmsize base)) out)
        (let ((memory (if (equal (plist-get segment :name) "__TEXT")
                          (+ nelisp-mach-o--header-size commands
                             nelisp-mach-o-image--header-pad)
                        0))
              (file 0)
              (sections nil))
          (dolist (section (plist-get segment :sections))
            (setq memory (nelisp-mach-o--align-up
                          memory (ash 1 (plist-get section :align))))
            (push (append section (list :address (+ address memory)
                                        :offset (+ offset memory)))
                  sections)
            (setq memory (+ memory (plist-get section :size)))
            (unless (plist-get section :zerofill)
              (setq file memory)))
          (setq memory (nelisp-mach-o--align-up memory page)
                file (nelisp-mach-o--align-up file page))
          (push (append (list :name (plist-get segment :name)
                              :prot (plist-get segment :prot)
                              :flags (plist-get segment :flags)
                              :sections (nreverse sections))
                        (list :address address :vmsize memory
                              :offset offset :filesize file))
                out)
          (setq address (+ address memory)
                offset (+ offset file)))))))

(defun nelisp-mach-o-image--section (segments key)
  "Return the section KEY of SEGMENTS, or nil."
  (let (found)
    (dolist (segment segments found)
      (dolist (section (plist-get segment :sections))
        (when (eq key (plist-get section :key))
          (setq found section))))))

(defun nelisp-mach-o-image-layout (spec)
  "Return where the sections of SPEC will be loaded.
The value is an alist from section keys (`text', `rodata', `data', `bss')
to addresses, plus `got' and `stubs', each an alist from import names to
addresses, and `base', the address of the Mach-O header.  The contents
of SPEC may be byte counts instead of strings; see
`nelisp-mach-o-image-build' for the rest of SPEC."
  (let* ((segments (nelisp-mach-o-image--place spec))
         (address (lambda (key)
                    (plist-get (nelisp-mach-o-image--section segments key)
                               :address)))
         (got (funcall address 'got))
         (stub (funcall address 'stubs))
         gots stubs)
    (dolist (import (plist-get spec :imports))
      (push (cons (plist-get import :name) got) gots)
      (setq got (+ got 8))
      (unless (plist-get import :data)
        (push (cons (plist-get import :name) stub) stubs)
        (setq stub (+ stub nelisp-mach-o-image--stub-size))))
    (list (cons 'base (if (eq (plist-get spec :filetype) 'execute)
                          nelisp-mach-o--exe-text-vmaddr
                        0))
          (cons 'text (funcall address 'text))
          (cons 'rodata (funcall address 'rodata))
          (cons 'data (funcall address 'data))
          (cons 'bss (funcall address 'bss))
          (cons 'got (nreverse gots))
          (cons 'stubs (nreverse stubs)))))

;;;; Contents

(defun nelisp-mach-o-image--stub (stub got)
  "Return the code of an import stub at STUB that jumps through GOT."
  (let* ((pages (- (ash got -12) (ash stub -12)))
         (imm (logand pages #x1FFFFF)))
    (unless (<= (- (ash 1 20)) pages (1- (ash 1 20)))
      (signal 'error (list :mach-o-stub-out-of-range stub got)))
    (nelisp-mach-o-image--bytes
      (nelisp-mach-o-image--u32
       ;; adrp x16, got@page; ldr x16, [x16, got@pageoff]; br x16
       (logior #x90000010 (ash (logand imm 3) 29) (ash (ash imm -2) 5))
       (logior #xF9400210 (ash (ash (logand got #xFFF) -3) 10))
       #xD61F0200))))

(defun nelisp-mach-o-image--fixups (spec segments)
  "Return the fixups of SPEC placed in SEGMENTS.
The result is a list of (ADDRESS TARGET ADDEND) sorted by address.  TARGET
is an address for a rebase or a string, the import name, for a bind."
  (let ((slot (plist-get (nelisp-mach-o-image--section segments 'got)
                         :address))
        (out nil))
    (dolist (import (plist-get spec :imports))
      (push (list slot (plist-get import :name) 0) out)
      (setq slot (+ slot 8)))
    (dolist (pointer (plist-get spec :pointers))
      (let* ((key (plist-get pointer :section))
             (section (and (memq key '(rodata data))
                           (nelisp-mach-o-image--section segments key)))
             (offset (plist-get pointer :offset)))
        (unless (and section (<= 0 offset (- (plist-get section :size) 8)))
          (signal 'error (list :mach-o-pointer-outside-data pointer)))
        ;; dyld accepts no fixup that crosses a page.
        (unless (zerop (% offset 8))
          (signal 'error (list :mach-o-pointer-not-aligned pointer)))
        (push (list (+ (plist-get section :address) offset)
                    (or (plist-get pointer :import)
                        (plist-get pointer :address))
                    (or (plist-get pointer :addend) 0))
              out)))
    (let* ((sorted (sort out (lambda (a b) (< (car a) (car b)))))
           (tail sorted))
      (while (cdr tail)
        (when (= (car (car tail)) (car (cadr tail)))
          (signal 'error (list :mach-o-two-fixups-at-one-address
                               (car (car tail)))))
        (setq tail (cdr tail)))
      sorted)))

(defun nelisp-mach-o-image--chain-word (fixup next names)
  "Return the DYLD_CHAINED_PTR_64 value of FIXUP.
NEXT is the distance to the next fixup in 4-byte units, or 0.  NAMES are
the imported names in order."
  (let ((target (nth 1 fixup)) (addend (nth 2 fixup)))
    (if (stringp target)
        (let ((ordinal (cl-position target names :test #'equal)))
          (unless ordinal
            (signal 'error (list :mach-o-pointer-to-unknown-import target)))
          (unless (<= 0 addend 255)
            (signal 'error (list :mach-o-bind-addend-range target addend)))
          (logior ordinal (ash addend 24) (ash next 51) (ash 1 63)))
      (let ((value (+ target addend)))
        (unless (<= 0 value (1- (ash 1 36)))
          (signal 'error (list :mach-o-rebase-target-range value)))
        (logior value (ash next 51))))))

(defun nelisp-mach-o-image--chains (segments fixups names)
  "Turn FIXUPS into chained pointers over SEGMENTS.
Return (STARTS . WORDS).  STARTS holds one entry per segment: nil or the
unibyte dyld_chained_starts_in_segment.  WORDS is a list of (ADDRESS .
VALUE).  NAMES are the imported names in order."
  (let ((page-size nelisp-mach-o-image--page)
        (base (plist-get (cl-find "__TEXT" segments :test #'equal
                                  :key (lambda (s) (plist-get s :name)))
                         :address))
        starts words)
    (dolist (segment segments)
      (let* ((address (or (plist-get segment :address) 0))
             (end (+ address (or (plist-get segment :vmsize) 0)))
             (pages nil)
             (last-page -1))
        (while (and fixups (< (car (car fixups)) end))
          (let* ((fixup (pop fixups))
                 (where (- (car fixup) address))
                 (page (/ where page-size))
                 (next (and fixups (< (car (car fixups)) end)
                            (= page (/ (- (car (car fixups)) address)
                                       page-size))
                            (/ (- (car (car fixups)) (car fixup)) 4))))
            (unless (= page last-page)
              (while (< (1+ last-page) page)
                (push #xFFFF pages)     ; DYLD_CHAINED_PTR_START_NONE
                (setq last-page (1+ last-page)))
              (push (% where page-size) pages)
              (setq last-page page))
            (push (cons (car fixup)
                        (nelisp-mach-o-image--chain-word
                         fixup (or next 0) names))
                  words)))
        (push (and pages
                   (nelisp-mach-o-image--bytes
                     (nelisp-mach-o-image--u32 (+ 22 (* 2 (length pages))))
                     (nelisp-mach-o--write-le16 (current-buffer) page-size)
                     (nelisp-mach-o--write-le16 (current-buffer) 2)
                     (nelisp-mach-o-image--u64 (- address base))
                     (nelisp-mach-o-image--u32 0)
                     (nelisp-mach-o--write-le16 (current-buffer)
                                                (length pages))
                     (dolist (start (nreverse pages))
                       (nelisp-mach-o--write-le16 (current-buffer) start))))
              starts)))
    (when fixups
      (signal 'error (list :mach-o-fixup-outside-segments (car fixups))))
    (cons (nreverse starts) (nreverse words))))

(defun nelisp-mach-o-image--fixups-payload (starts imports dylibs)
  "Return the LC_DYLD_CHAINED_FIXUPS payload.
STARTS comes from `nelisp-mach-o-image--chains'.  IMPORTS and DYLIBS are
those of the image description."
  (let* ((offset (nelisp-mach-o--align-up (+ 4 (* 4 (length starts))) 8))
         (tables nil)
         (offsets nil))
    (dolist (start starts)
      (push (if start offset 0) offsets)
      (when start
        (let ((aligned (nelisp-mach-o-image--aligned start 8)))
          (push aligned tables)
          (setq offset (+ offset (length aligned))))))
    (let* ((image (concat (nelisp-mach-o-image--aligned
                           (nelisp-mach-o-image--bytes
                             (nelisp-mach-o-image--u32 (length starts))
                             (apply #'nelisp-mach-o-image--u32
                                    (nreverse offsets)))
                           8)
                          (apply #'concat (nreverse tables))))
           (strings (list (unibyte-string 0)))
           (string-offset 1)
           (table
            (nelisp-mach-o-image--bytes
              (dolist (import imports)
                (let ((name (concat (nelisp-mach-o-image--name
                                     (plist-get import :name))
                                    (unibyte-string 0))))
                  (unless (< string-offset (ash 1 23))
                    (signal 'error (list :mach-o-too-many-import-names)))
                  ;; DYLD_CHAINED_IMPORT: ordinal 8, weak 1, name 23 bits.
                  (nelisp-mach-o-image--u32
                   (logior (nelisp-mach-o-image--ordinal import dylibs)
                           (if (plist-get import :weak) #x100 0)
                           (ash string-offset 9)))
                  (push name strings)
                  (setq string-offset (+ string-offset (length name)))))))
           (imports-offset (+ 32 (length image))))
      (concat (nelisp-mach-o-image--bytes
                (nelisp-mach-o-image--u32
                 0 32 imports-offset (+ imports-offset (length table))
                 (length imports) 1 0 0))
              image table
              (apply #'concat (nreverse strings))))))

(defun nelisp-mach-o-image--symbols (spec segments)
  "Return the symbols SPEC puts into the symbol table.
The value is (LOCALS EXTERNALS), each a list of (NAME ADDRESS ORDINAL
DESC) sorted by name; ORDINAL is the number of the section."
  (let ((ordinals nil) (n 0))
    (dolist (segment segments)
      (dolist (section (plist-get segment :sections))
        (setq n (1+ n))
        (push (cons (plist-get section :key)
                    (cons n (plist-get section :address)))
              ordinals)))
    (let ((entry
           (lambda (symbol)
             (let ((where (cdr (assq (or (plist-get symbol :section) 'text)
                                     ordinals))))
               (unless where
                 (signal 'error (list :mach-o-symbol-section-missing symbol)))
               (list (nelisp-mach-o-image--name (plist-get symbol :name))
                     (+ (cdr where) (or (plist-get symbol :value) 0))
                     (car where) 0))))
          (by-name (lambda (a b) (string< (car a) (car b)))))
      (list (sort (mapcar entry (plist-get spec :locals)) by-name)
            (sort (append (and (eq (plist-get spec :filetype) 'execute)
                               ;; REFERENCED_DYNAMICALLY: strip keeps it.
                               (list (list "__mh_execute_header"
                                           nelisp-mach-o--exe-text-vmaddr
                                           1 #x10)))
                          (mapcar entry (plist-get spec :exports)))
                  by-name)))))

(defun nelisp-mach-o-image--function-starts (spec segments)
  "Return the LC_FUNCTION_STARTS payload of SPEC placed in SEGMENTS."
  (let ((text (plist-get (nelisp-mach-o-image--section segments 'text)
                         :offset))
        (starts nil)
        (last 0)
        (out nil))
    (dolist (symbol (append (plist-get spec :locals)
                            (plist-get spec :exports)))
      (when (eq 'text (or (plist-get symbol :section) 'text))
        (push (+ text (or (plist-get symbol :value) 0)) starts)))
    (when (plist-get spec :entry)
      (push (+ text (plist-get spec :entry)) starts))
    (dolist (start (sort (delete-dups starts) #'<))
      (push (nelisp-mach-o--uleb128 (- start last)) out)
      (setq last start))
    (nelisp-mach-o-image--aligned
     (concat (apply #'concat (nreverse out)) (unibyte-string 0)) 8)))

(defun nelisp-mach-o-image--linkedit (spec segments offset starts)
  "Build __LINKEDIT of SPEC at file OFFSET.
SEGMENTS is the placed plan and STARTS the chain starts.  Return (FIELDS
. BYTES), FIELDS being the plist `nelisp-mach-o-image--commands' reads."
  (let* ((imports (plist-get spec :imports))
         (dylibs (nelisp-mach-o-image--dylibs spec))
         (base (if (eq (plist-get spec :filetype) 'execute)
                   nelisp-mach-o--exe-text-vmaddr
                 0))
         (symbols (nelisp-mach-o-image--symbols spec segments))
         (locals (car symbols))
         (externals (cadr symbols))
         (undefined (sort (mapcar
                           (lambda (import)
                             (list (nelisp-mach-o-image--name
                                    (plist-get import :name))
                                   (logior
                                    (ash (nelisp-mach-o-image--ordinal
                                          import dylibs)
                                         8)
                                    (if (plist-get import :weak) #x40 0))
                                   (plist-get import :name)))
                           imports)
                          (lambda (a b) (string< (car a) (car b)))))
         (first-undefined (+ (length locals) (length externals)))
         (strings (list " \0"))
         (string-offset 2)
         (intern-string
          (lambda (name)
            (prog1 string-offset
              (push (concat name (unibyte-string 0)) strings)
              (setq string-offset (+ string-offset (length name) 1)))))
         (fixups (nelisp-mach-o-image--fixups-payload starts imports dylibs))
         (trie (nelisp-mach-o-image-exports-trie
                (mapcar (lambda (s) (cons (car s) (- (nth 1 s) base)))
                        externals)))
         (function-starts
          (nelisp-mach-o-image--function-starts spec segments))
         (table
          (nelisp-mach-o-image--bytes
            (dolist (group (list (cons #x0E locals) (cons #x0F externals)))
              (dolist (symbol (cdr group))
                (nelisp-mach-o-image--u32
                 (funcall intern-string (car symbol)))
                (insert (unibyte-string (car group) (nth 2 symbol)))
                (nelisp-mach-o--write-le16 (current-buffer) (nth 3 symbol))
                (nelisp-mach-o-image--u64 (nth 1 symbol))))
            (dolist (symbol undefined)
              (nelisp-mach-o-image--u32
               (funcall intern-string (car symbol)))
              (insert (unibyte-string nelisp-mach-o--n-ext 0))
              (nelisp-mach-o--write-le16 (current-buffer) (nth 1 symbol))
              (nelisp-mach-o-image--u64 0))))
         (index (lambda (import)
                  (+ first-undefined
                     (cl-position (plist-get import :name) undefined
                                  :test #'equal
                                  :key (lambda (u) (nth 2 u))))))
         (indirect
          (append (mapcar index
                          (cl-remove-if (lambda (i) (plist-get i :data))
                                        imports))
                  (mapcar index imports)))
         (indirect-bytes
          (nelisp-mach-o-image--bytes
            (apply #'nelisp-mach-o-image--u32 indirect)))
         (fields (list :locals (length locals) :externals (length externals)
                       :undefined (length undefined)
                       :symbols-count (+ first-undefined (length undefined))
                       :indirect-count (length indirect)))
         (parts nil))
    (dolist (part (list (list fixups :fixups-offset :fixups-size)
                        (list trie :trie-offset :trie-size)
                        (list function-starts :starts-offset :starts-size)
                        (list table :symbols-offset :symbols-size)
                        (list indirect-bytes :indirect-offset :indirect-size)
                        (list (apply #'concat (nreverse strings))
                              :strings-offset :strings-size)))
      (let ((bytes (nelisp-mach-o-image--aligned (car part) 8)))
        ;; `strip' wants the offset of an empty table to be 0.
        (setq fields (append
                      (list (nth 1 part)
                            (if (and (string-empty-p bytes)
                                     (not (eq (nth 1 part) :symbols-offset)))
                                0
                              offset)
                            (nth 2 part) (length bytes))
                      fields)
              offset (+ offset (length bytes)))
        (push bytes parts)))
    (cons fields (apply #'concat (nreverse parts)))))

(defun nelisp-mach-o-image--check (spec)
  "Signal an error when SPEC does not describe an image this file can write."
  (let ((filetype (plist-get spec :filetype))
        (seen (make-hash-table :test 'equal)))
    (unless (memq filetype '(execute dylib bundle))
      (signal 'error (list :mach-o-unsupported-filetype filetype)))
    (unless (memq (plist-get spec :machine) '(nil aarch64))
      (signal 'error (list :mach-o-image-only-aarch64
                           (plist-get spec :machine))))
    (when (and (eq filetype 'execute) (not (plist-get spec :entry)))
      (signal 'error (list :mach-o-executable-without-entry)))
    (when (and (eq filetype 'dylib) (not (plist-get spec :install-name)))
      (signal 'error (list :mach-o-dylib-without-install-name)))
    ;; Two-level names have 8 bits for the ordinal; the top ones are taken.
    (when (> (length (plist-get spec :dylibs)) 253)
      (signal 'error (list :mach-o-too-many-dylibs)))
    (dolist (symbol (append (plist-get spec :exports)
                            (plist-get spec :imports)))
      (let ((name (nelisp-mach-o-image--name (plist-get symbol :name))))
        (when (gethash name seen)
          (signal 'error (list :mach-o-duplicate-symbol name)))
        (puthash name t seen)))))

;;;###autoload
(defun nelisp-mach-o-image-build (spec)
  "Return the bytes of the arm64 Mach-O image described by SPEC.
SPEC is a plist:

  :filetype     `execute', `dylib' or `bundle'
  :text         unibyte code
  :rodata :data unibyte bytes, optional
  :bss-size     zero-filled bytes, optional
  :entry        offset of the entry point in :text (`execute')
  :stack-size   main thread stack, 0 for the default (`execute')
  :install-name :current-version :compatibility-version  (`dylib')
  :dylibs       paths, or plists (:path :current :compatibility :weak);
                libSystem alone when omitted
  :rpaths       list of directories
  :imports      plists (:name :dylib :weak :data); see
                `nelisp-mach-o-image--ordinal' for :dylib.  An import
                with :data gets a __got slot but no stub
  :exports      plists (:name :section :value), value section-relative
  :locals       the same, for symbols that only debuggers see
  :pointers     plists (:section :offset) of 8-byte pointers in `data' or
                `rodata', with either :address, or :import, and :addend
  :rodata-pointers  non-nil when :rodata holds pointers; it then moves
                to __DATA_CONST.  Must be set for such :pointers
  :minos :sdk   versions as strings; 12.0 when omitted
  :sign         identifier for an ad-hoc signature, or nil for none

Get the addresses from `nelisp-mach-o-image-layout' with the same SPEC."
  (nelisp-mach-o-image--check spec)
  (let* ((segments (nelisp-mach-o-image--place spec))
         (linkedit (car (last segments)))
         (linkedit-offset (plist-get linkedit :offset))
         (names (mapcar (lambda (i) (plist-get i :name))
                        (plist-get spec :imports)))
         (chains (nelisp-mach-o-image--chains
                  segments (nelisp-mach-o-image--fixups spec segments) names))
         (built (nelisp-mach-o-image--linkedit
                 spec segments linkedit-offset (car chains)))
         (contents nil)
         (words (cdr chains)))
    (dolist (pointer (plist-get spec :pointers))
      (when (and (eq (plist-get pointer :section) 'rodata)
                 (not (plist-get spec :rodata-pointers)))
        (signal 'error (list :mach-o-pointer-in-text-segment pointer))))
    ;; The contents of all segments, without the header.
    (dolist (segment segments)
      (dolist (section (plist-get segment :sections))
        (unless (plist-get section :zerofill)
          (let* ((key (plist-get section :key))
                 (address (plist-get section :address))
                 (end (+ address (plist-get section :size)))
                 (bytes
                  (pcase key
                    ('got (make-string (plist-get section :size) 0))
                    ('stubs
                     (let* ((layout (nelisp-mach-o-image-layout spec))
                            (gots (cdr (assq 'got layout))))
                       (mapconcat (lambda (stub)
                                    (nelisp-mach-o-image--stub
                                     (cdr stub)
                                     (cdr (assoc (car stub) gots))))
                                  (cdr (assq 'stubs layout)) "")))
                    (_ (nelisp-mach-o--coerce-unibyte
                        (plist-get spec (intern (format ":%s" key))))))))
            (when (and words (<= address (car (car words))) (< (car (car words)) end))
              (let ((pieces nil) (at 0))
                (while (and words (< (car (car words)) end))
                  (let ((where (- (car (car words)) address)))
                    (push (substring bytes at where) pieces)
                    (push (nelisp-mach-o-codesign--le-string
                           (cdr (car words)) 8)
                          pieces)
                    (setq at (+ where 8) words (cdr words))))
                (push (substring bytes at) pieces)
                (setq bytes (apply #'concat (nreverse pieces)))))
            (push (cons (plist-get section :offset) bytes) contents)))))
    (setq contents (nreverse contents))
    (let* ((payload (cdr built))
           (uuid (nelisp-mach-o--exe-uuid
                  (concat (mapconcat #'cdr contents "") payload)))
           (final (mapcar (lambda (segment)
                            (if (eq segment linkedit)
                                (append
                                 (list :name "__LINKEDIT"
                                       :vmsize (nelisp-mach-o--align-up
                                                (length payload)
                                                nelisp-mach-o-image--page)
                                       :filesize (length payload))
                                 segment)
                              segment))
                          segments))
           (text (nelisp-mach-o-image--section segments 'text))
           (commands
            (nelisp-mach-o-image--commands
             spec final
             (append (list :uuid uuid
                           :entry (+ (plist-get text :offset)
                                     (or (plist-get spec :entry) 0)))
                     (car built))))
           (filetype (plist-get spec :filetype))
           (at 0)
           (pieces nil)
           (header
            (nelisp-mach-o-image--bytes
              (nelisp-mach-o-image--u32
               nelisp-mach-o--mh-magic-64
               nelisp-mach-o--cpu-type-arm64
               nelisp-mach-o--cpu-subtype-arm64-all
               (pcase filetype
                 ('execute nelisp-mach-o--mh-execute)
                 ('dylib nelisp-mach-o-image--mh-dylib)
                 (_ nelisp-mach-o-image--mh-bundle))
               (car commands) (length (cdr commands))
               (logior nelisp-mach-o-image--flags
                       (pcase filetype
                         ('execute nelisp-mach-o-image--flag-pie)
                         ('dylib nelisp-mach-o-image--flag-no-reexports)
                         (_ 0)))
               0))))
      (dolist (piece (append (list (cons 0 (concat header (cdr commands))))
                             contents
                             (list (cons linkedit-offset payload))))
        (push (make-string (- (car piece) at) 0) pieces)
        (push (cdr piece) pieces)
        (setq at (+ (car piece) (length (cdr piece)))))
      (let ((image (apply #'concat (nreverse pieces))))
        (if (plist-get spec :sign)
            (nelisp-mach-o-codesign-bytes image (plist-get spec :sign))
          image)))))

;;;###autoload
(defun nelisp-mach-o-image-write (file spec)
  "Write the Mach-O image described by SPEC to FILE and return FILE.
SPEC is as for `nelisp-mach-o-image-build', but the image is signed with
the base name of FILE unless SPEC has a `:sign' entry."
  (let ((bytes (nelisp-mach-o-image-build
                (if (plist-member spec :sign)
                    spec
                  (append (list :sign (file-name-nondirectory file)) spec))))
        (coding-system-for-write 'no-conversion))
    ;; Never rewrite a signed file in place; see
    ;; `nelisp-mach-o-codesign-file'.
    (when (file-exists-p file)
      (delete-file file))
    (write-region bytes nil file nil 'silent)
    (set-file-modes file #o755)
    file))

;;;; Linking units

(defun nelisp-mach-o-image--pad-unit (unit)
  "Return UNIT with every section a multiple of 8 bytes long.
The linker joins data sections without alignment, but a pointer dyld has
to relocate must be aligned."
  (let ((copy (copy-sequence unit)))
    (plist-put
     copy :sections
     (mapcar (lambda (cell)
               (let ((contents (cdr cell)))
                 (cons (car cell)
                       (cond
                        ((null contents) nil)
                        ((integerp contents)
                         (nelisp-mach-o--align-up contents 8))
                        ;; Code units keep their length.
                        ((eq (car cell) 'text) contents)
                        (t (nelisp-mach-o-image--aligned
                            (if (stringp contents) contents
                              (apply #'unibyte-string
                                     (append contents nil)))
                            8))))))
             (plist-get unit :sections)))))

(defun nelisp-mach-o-image--pointer-p (reloc)
  "Return non-nil when RELOC stores an absolute address.
An absolute address in code can not be relocated: the page would have to
be writable."
  (when (eq (plist-get reloc :type) 'abs64)
    (when (eq 'text (or (plist-get reloc :section) 'text))
      (signal 'nelisp-link-error (list :mach-o-absolute-address-in-text reloc)))
    t))

;;;###autoload
(cl-defun nelisp-mach-o-image-link (file units &rest spec
                                   &key (filetype 'execute) (entry "_main")
                                   exports imports &allow-other-keys)
  "Link UNITS into the signed arm64 Mach-O image FILE and return FILE.
UNITS are linker units as for `nelisp-link-units'.  SPEC holds keys of
`nelisp-mach-o-image-build', with these differences: `:entry' names the
entry symbol, `:exports' is a list of symbol names, and the contents come
from UNITS.  FILETYPE is `execute' (the default), `dylib' or `bundle'.

A unit reaches an import NAME by calling NAME, or by loading the pointer
at `__got_NAME'.  Absolute addresses in data are relocated by dyld."
  (let* ((units (mapcar #'nelisp-mach-o-image--pad-unit units))
         (pointers nil)
         (stripped
          (mapcar
           (lambda (unit)
             (let ((kept nil) (copy (copy-sequence unit)))
               (dolist (reloc (plist-get unit :relocs))
                 (if (nelisp-mach-o-image--pointer-p reloc)
                     (push (cons unit reloc) pointers)
                   (push reloc kept)))
               (plist-put copy :relocs (nreverse kept))))
           units))
         (combined (nelisp-link-combine-sections stripped 'aarch64))
         (size (lambda (key) (nelisp-link--section-len combined key)))
         (sizes (append
                 (list :filetype filetype :imports imports
                       :entry (and (eq filetype 'execute) 0)
                       :rodata-pointers
                       (and (cl-find 'rodata pointers
                                     :key (lambda (p)
                                            (plist-get (cdr p) :section)))
                            t)
                       :text (funcall size 'text)
                       :rodata (funcall size 'rodata)
                       :data (funcall size 'data)
                       :bss-size (funcall size 'bss))
                 (cl-loop for (key value) on spec by #'cddr
                          unless (memq key '(:entry :exports))
                          append (list key value))))
         (layout (nelisp-mach-o-image-layout sizes))
         ;; An absent section still needs an address: a unit may define a
         ;; symbol at the end of an empty one.
         (sections (mapcar (lambda (key)
                             (cons key (or (cdr (assq key layout)) 0)))
                           '(text rodata data bss)))
         (symtab (nelisp-link--collect-defined-symbols
                  stripped combined sections))
         (lookup (lambda (name)
                   (or (nelisp-link-symtab-lookup symtab name)
                       (signal 'nelisp-link--unresolved-symbol
                               (list name file)))))
         (describe
          (lambda (name)
            (let* ((record (funcall lookup name))
                   (section (plist-get record :section)))
              (list :name name :section section
                    :value (- (plist-get record :value)
                              (cdr (assq section sections))))))))
    (dolist (stub (cdr (assq 'stubs layout)))
      (nelisp-link-symtab-add
       symtab (nelisp-link-symbol (car stub) (cdr stub))))
    (dolist (slot (cdr (assq 'got layout)))
      (nelisp-link-symtab-add
       symtab (nelisp-link-symbol (concat "__got_" (car slot)) (cdr slot))))
    (let* ((bytes (nelisp-link--resolve-relocs
                   stripped combined sections symtab))
           (names (mapcar (lambda (i) (plist-get i :name)) imports))
           (image
            (append
             (list
              :text (nelisp-link--bytes-or-empty bytes 'text)
              :rodata (nelisp-link--bytes-or-empty bytes 'rodata)
              :data (nelisp-link--bytes-or-empty bytes 'data)
              :entry (and (eq filetype 'execute)
                          (let ((record (funcall describe entry)))
                            (unless (eq 'text (plist-get record :section))
                              (signal 'nelisp-link-error
                                      (list :mach-o-entry-not-code entry)))
                            (plist-get record :value)))
              :exports (mapcar describe exports)
              :pointers
              (mapcar
               (lambda (pointer)
                 (let* ((reloc (cdr pointer))
                        (section (plist-get reloc :section))
                        (name (nelisp-link--reloc-symbol-name reloc))
                        (where (+ (plist-get reloc :offset)
                                  (nelisp-link--combined-offset
                                   combined section
                                   (plist-get (car pointer) :name))))
                        (addend (or (plist-get reloc :addend) 0)))
                   (append (list :section section :offset where
                                 :addend addend)
                           (if (member name names)
                               (list :import name)
                             (list :address
                                   (plist-get (funcall lookup name)
                                              :value))))))
               pointers))
             sizes)))
      (nelisp-mach-o-image-write file image))))

(provide 'nelisp-mach-o-image)

;;; nelisp-mach-o-image.el ends here
