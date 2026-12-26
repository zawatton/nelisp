;;; -*- lexical-binding: t -*-
;; Generated: every derived watcher-safe GNU builtin, called from byte code.
;; Left out:
;;   alloc-bytes: outside effects or private
;;   atomic-fetch-add: outside effects or private
;;   char-table-extra-slot: no valid arguments found
;;   char-table-parent: no valid arguments found
;;   char-table-range: no valid arguments found
;;   char-table-subtype: no valid arguments found
;;   compare-strings: no valid arguments found
;;   error: no valid arguments found
;;   exit: outside effects or private
;;   fetch-bytecode: not a GNU builtin
;;   fork-spawn: not a GNU builtin
;;   make-closure: no valid arguments found
;;   nelisp--alloc-check-report: outside effects or private
;;   nelisp--aot-cache-invalidate: outside effects or private
;;   nelisp--arena-dump-copy-verify: outside effects or private
;;   nelisp--arena-force-grow-smoke: outside effects or private
;;   nelisp--arena-image-root-verify: outside effects or private
;;   nelisp--arena-load-relocate-verify: outside effects or private
;;   nelisp--arena-mark-reach-verify: outside effects or private
;;   nelisp--arena-stats: outside effects or private
;;   nelisp--arena-swizzle-verify: outside effects or private
;;   nelisp--arena-walk-verify: outside effects or private
;;   nelisp--ascii-downcase: outside effects or private
;;   nelisp--assoc-raw: outside effects or private
;;   nelisp--base64-decode: outside effects or private
;;   nelisp--base64-encode: outside effects or private
;;   nelisp--boot-phase-ns: outside effects or private
;;   nelisp--build-digest: outside effects or private
;;   nelisp--bv-binop: outside effects or private
;;   nelisp--bv-count: outside effects or private
;;   nelisp--byte-code-prepared-p: outside effects or private
;;   nelisp--byte-code-verify: outside effects or private
;;   nelisp--byte-code-verify-n: outside effects or private
;;   nelisp--byte-code-wrap-test: outside effects or private
;;   nelisp--casify-fast: outside effects or private
;;   nelisp--cell-value: outside effects or private
;;   nelisp--char-table-epoch: outside effects or private
;;   nelisp--char-table-set-slots: outside effects or private
;;   nelisp--char-table-slots: outside effects or private
;;   nelisp--char-table-vector-bridge-p: outside effects or private
;;   nelisp--closure-cons: outside effects or private
;;   nelisp--closure-make: outside effects or private
;;   nelisp--closure-p: outside effects or private
;;   nelisp--copy-reversed-string: outside effects or private
;;   nelisp--env-capture-roots: outside effects or private
;;   nelisp--equal-leaf: outside effects or private
;;   nelisp--expand-clean-file-name: outside effects or private
;;   nelisp--file-name-slice: outside effects or private
;;   nelisp--float-word-half: outside effects or private
;;   nelisp--fmt-float: outside effects or private
;;   nelisp--format-simple: outside effects or private
;;   nelisp--function-epoch: outside effects or private
;;   nelisp--gb-delete-interval: outside effects or private
;;   nelisp--gb-edit: outside effects or private
;;   nelisp--gb-excursion: outside effects or private
;;   nelisp--gb-find-nonascii: outside effects or private
;;   nelisp--gb-insert-node: outside effects or private
;;   nelisp--gb-motion: outside effects or private
;;   nelisp--gb-replace-plain: outside effects or private
;;   nelisp--hash-index: outside effects or private
;;   nelisp--hash-make: outside effects or private
;;   nelisp--hash-meta: outside effects or private
;;   nelisp--hash-set-index: outside effects or private
;;   nelisp--hash-table-make-raw: outside effects or private
;;   nelisp--hash-table-p: outside effects or private
;;   nelisp--intern-lookup: outside effects or private
;;   nelisp--json-encode: outside effects or private
;;   nelisp--json-insert-bytes: outside effects or private
;;   nelisp--lisp-primitive-name: outside effects or private
;;   nelisp--lisp-primitive-p: outside effects or private
;;   nelisp--load-external-utf8-p: outside effects or private
;;   nelisp--local-file-test: outside effects or private
;;   nelisp--logcount-fixnum: outside effects or private
;;   nelisp--make-lisp-primitive: outside effects or private
;;   nelisp--make-native-sub-char-table: outside effects or private
;;   nelisp--md5-bytes: outside effects or private
;;   nelisp--monotonic-ns: outside effects or private
;;   nelisp--native-env: outside effects or private
;;   nelisp--native-format: outside effects or private
;;   nelisp--native-pin-copy: outside effects or private
;;   nelisp--native-pin-copy-v2: outside effects or private
;;   nelisp--native-pin-eq-slots: outside effects or private
;;   nelisp--native-runtime-contract-word: outside effects or private
;;   nelisp--native-sub-char-table-p: outside effects or private
;;   nelisp--native-sub-char-table-slot: outside effects or private
;;   nelisp--native-subr-arity: outside effects or private
;;   nelisp--native-subr-create: outside effects or private
;;   nelisp--native-subr-live-count: outside effects or private
;;   nelisp--native-substring: outside effects or private
;;   nelisp--native-symbol-addr: outside effects or private
;;   nelisp--native-unbox-reference: outside effects or private
;;   nelisp--nconc-tail: outside effects or private
;;   nelisp--pbkdf2-sha256: outside effects or private
;;   nelisp--plist-get-eq: outside effects or private
;;   nelisp--plist-member-eq: outside effects or private
;;   nelisp--pool-root-coverage: outside effects or private
;;   nelisp--pow: outside effects or private
;;   nelisp--raw-aref: outside effects or private
;;   nelisp--raw-aset: outside effects or private
;;   nelisp--readdir-scan-raw: outside effects or private
;;   nelisp--readdir-sort: outside effects or private
;;   nelisp--record-expand: outside effects or private
;;   nelisp--region-close: outside effects or private
;;   nelisp--region-i64-ref: outside effects or private
;;   nelisp--region-i64-set: outside effects or private
;;   nelisp--region-live-p: outside effects or private
;;   nelisp--region-move: outside effects or private
;;   nelisp--region-open: outside effects or private
;;   nelisp--region-size: outside effects or private
;;   nelisp--region-stats: outside effects or private
;;   nelisp--region-u8-ref: outside effects or private
;;   nelisp--region-u8-set: outside effects or private
;;   nelisp--replace-match-same-capture: outside effects or private
;;   nelisp--repr: outside effects or private
;;   nelisp--run-hook-until-failure: outside effects or private
;;   nelisp--run-hook-until-success: outside effects or private
;;   nelisp--run-hook-with-args: outside effects or private
;;   nelisp--run-hooks: outside effects or private
;;   nelisp--sha256: outside effects or private
;;   nelisp--sha256-bytes: outside effects or private
;;   nelisp--sha256-raw: outside effects or private
;;   nelisp--size-census: outside effects or private
;;   nelisp--string-mark-intervals: outside effects or private
;;   nelisp--string-search: outside effects or private
;;   nelisp--string-search-chars: outside effects or private
;;   nelisp--string-width-fast: outside effects or private
;;   nelisp--symbol-global-cell-p: outside effects or private
;;   nelisp--symbol-position-op: outside effects or private
;;   nelisp--syntax-parse-run: outside effects or private
;;   nelisp--syntax-plain-subject: outside effects or private
;;   nelisp--syntax-scan-run: outside effects or private
;;   nelisp--syscall-lstat-buf: outside effects or private
;;   nelisp--syscall-mount: outside effects or private
;;   nelisp--syscall-path-int: outside effects or private
;;   nelisp--syscall-pivot-root: outside effects or private
;;   nelisp--syscall-stat-buf: outside effects or private
;;   nelisp--syscall-stat-field: outside effects or private
;;   nelisp--syscall-unshare: outside effects or private
;;   nelisp--tp-attach: outside effects or private
;;   nelisp--tp-find: outside effects or private
;;   nelisp--tp-seek: outside effects or private
;;   nelisp--unicode-property-ref: outside effects or private
;;   nelisp--var-probe: outside effects or private
;;   nelisp--vmproto-mode: outside effects or private
;;   nelisp-process-async-ready-p: outside effects or private
;;   nelisp-process-exit-status: outside effects or private
;;   nelisp-process-object-p: outside effects or private
;;   nelisp-process-pid: outside effects or private
;;   nelisp-process-status: outside effects or private
;;   nelisp-process-wait: outside effects or private
;;   nelisp-spin-until: outside effects or private
;;   nl--int-token-p: outside effects or private
;;   nl--nthcdr: outside effects or private
;;   nl--read-float-token: outside effects or private
;;   nl--read-int: outside effects or private
;;   nl-ffi-call: outside effects or private
;;   not: not a GNU builtin
;;   ptr-read-bytes: outside effects or private
;;   ptr-read-u32: outside effects or private
;;   ptr-read-u64: outside effects or private
;;   ptr-read-u8: outside effects or private
;;   ptr-write-bytes: outside effects or private
;;   ptr-write-u32: outside effects or private
;;   ptr-write-u64: outside effects or private
;;   ptr-write-u8: outside effects or private
;;   set-char-table-extra-slot: no valid arguments found
;;   set-char-table-parent: no valid arguments found
;;   set-char-table-range: no valid arguments found
;;   slen: not a GNU builtin
;;   str-count-nl: outside effects or private
;;   str-filter-prefix-lines: outside effects or private
;;   str-kv-line: outside effects or private
;;   str-line-start: outside effects or private
;;   string-byte: not a GNU builtin
;;   string<: not a GNU builtin
;;   string=: not a GNU builtin
;;   sxhash-eq: outside effects or private
;;   sxhash-eql: outside effects or private
;;   sxhash-equal: outside effects or private
;;   unibyte-string-p: not a GNU builtin
;; Only what is comparable is printed: the data of an arity error names the
;; function differently (known-defects.md), so keep the symbol and the count.
(defun ws-show (value)
  (cond ((char-table-p value) 'char-table)
        ((eq (car-safe value) 'wrong-number-of-arguments)
         (list (car value) (car (last value))))
        ((eq (car-safe value) 'wrong-type-argument)
         (if (memq (nth 1 value) '(fixnump number-or-marker-p))
             (list (car value) (nth 2 value))
           value))
        (t value)))
(defun ws (name kind f)
  (with-temp-buffer
    (insert "abc def") (goto-char 3)
    ;; The match rows must not see whatever matched last.
    (string-match "b\\(c\\)" "abcd")
    (princ (format "%S %S %S\n" name kind
                   (ws-show (condition-case e (funcall f) (error e)))))))
(ws '% 'ok (byte-compile '(lambda nil (% '1 '1))))
(ws '% 'few (byte-compile '(lambda nil (% '1))))
(ws '% 'many (byte-compile '(lambda nil (% '1 '1 'nil))))
(ws '% 'type (byte-compile '(lambda nil (% '"zz" '1))))
(ws '* 'ok (byte-compile '(lambda nil (*))))
(ws '+ 'ok (byte-compile '(lambda nil (+))))
(ws '- 'ok (byte-compile '(lambda nil (-))))
(ws '/ 'ok (byte-compile '(lambda nil (/ '1))))
(ws '/ 'few (byte-compile '(lambda nil (/))))
(ws '/ 'type (byte-compile '(lambda nil (/ '"zz"))))
(ws '/= 'ok (byte-compile '(lambda nil (/= '1 '1))))
(ws '/= 'few (byte-compile '(lambda nil (/= '1))))
(ws '/= 'many (byte-compile '(lambda nil (/= '1 '1 'nil))))
(ws '/= 'type (byte-compile '(lambda nil (/= '"zz" '1))))
(ws '1+ 'ok (byte-compile '(lambda nil (1+ '1))))
(ws '1+ 'few (byte-compile '(lambda nil (1+))))
(ws '1+ 'many (byte-compile '(lambda nil (1+ '1 'nil))))
(ws '1+ 'type (byte-compile '(lambda nil (1+ '"zz"))))
(ws '1- 'ok (byte-compile '(lambda nil (1- '1))))
(ws '1- 'few (byte-compile '(lambda nil (1-))))
(ws '1- 'many (byte-compile '(lambda nil (1- '1 'nil))))
(ws '1- 'type (byte-compile '(lambda nil (1- '"zz"))))
(ws '< 'ok (byte-compile '(lambda nil (< '1))))
(ws '< 'few (byte-compile '(lambda nil (<))))
(ws '< 'type (byte-compile '(lambda nil (< '"zz"))))
(ws '<= 'ok (byte-compile '(lambda nil (<= '1))))
(ws '<= 'few (byte-compile '(lambda nil (<=))))
(ws '<= 'type (byte-compile '(lambda nil (<= '"zz"))))
(ws '= 'ok (byte-compile '(lambda nil (= '1))))
(ws '= 'few (byte-compile '(lambda nil (=))))
(ws '= 'type (byte-compile '(lambda nil (= '"zz"))))
(ws '> 'ok (byte-compile '(lambda nil (> '1))))
(ws '> 'few (byte-compile '(lambda nil (>))))
(ws '> 'type (byte-compile '(lambda nil (> '"zz"))))
(ws '>= 'ok (byte-compile '(lambda nil (>= '1))))
(ws '>= 'few (byte-compile '(lambda nil (>=))))
(ws '>= 'type (byte-compile '(lambda nil (>= '"zz"))))
(ws 'acos 'ok (byte-compile '(lambda nil (acos '1))))
(ws 'acos 'few (byte-compile '(lambda nil (acos))))
(ws 'acos 'many (byte-compile '(lambda nil (acos '1 'nil))))
(ws 'acos 'type (byte-compile '(lambda nil (acos '"zz"))))
(ws 'alist-get 'ok (byte-compile '(lambda nil (alist-get '1 '(1 2)))))
(ws 'alist-get 'few (byte-compile '(lambda nil (alist-get '1))))
(ws 'alist-get 'many (byte-compile '(lambda nil (alist-get '1 '(1 2) 'nil 'nil 'nil 'nil))))
(ws 'alist-get 'type (byte-compile '(lambda nil (alist-get '"zz" '(1 2)))))
(ws 'all-completions 'ok (byte-compile '(lambda nil (all-completions '"a" '(1 2)))))
(ws 'all-completions 'few (byte-compile '(lambda nil (all-completions '"a"))))
(ws 'all-completions 'many (byte-compile '(lambda nil (all-completions '"a" '(1 2) 'nil 'nil))))
(ws 'all-completions 'type (byte-compile '(lambda nil (all-completions '7 '(1 2)))))
(ws 'append 'ok (byte-compile '(lambda nil (append))))
(ws 'aref 'ok (byte-compile '(lambda nil (aref '"a" '1))))
(ws 'aref 'few (byte-compile '(lambda nil (aref '"a"))))
(ws 'aref 'many (byte-compile '(lambda nil (aref '"a" '1 'nil))))
(ws 'aref 'type (byte-compile '(lambda nil (aref '7 '1))))
(ws 'arrayp 'ok (byte-compile '(lambda nil (arrayp '1))))
(ws 'arrayp 'few (byte-compile '(lambda nil (arrayp))))
(ws 'arrayp 'many (byte-compile '(lambda nil (arrayp '1 'nil))))
(ws 'arrayp 'type (byte-compile '(lambda nil (arrayp '"zz"))))
(ws 'aset 'ok (byte-compile '(lambda nil (aset '"a" '1 '1))))
(ws 'aset 'few (byte-compile '(lambda nil (aset '"a" '1))))
(ws 'aset 'many (byte-compile '(lambda nil (aset '"a" '1 '1 'nil))))
(ws 'aset 'type (byte-compile '(lambda nil (aset '7 '1 '1))))
(ws 'ash 'ok (byte-compile '(lambda nil (ash '1 '1))))
(ws 'ash 'few (byte-compile '(lambda nil (ash '1))))
(ws 'ash 'many (byte-compile '(lambda nil (ash '1 '1 'nil))))
(ws 'ash 'type (byte-compile '(lambda nil (ash '"zz" '1))))
(ws 'asin 'ok (byte-compile '(lambda nil (asin '1))))
(ws 'asin 'few (byte-compile '(lambda nil (asin))))
(ws 'asin 'many (byte-compile '(lambda nil (asin '1 'nil))))
(ws 'asin 'type (byte-compile '(lambda nil (asin '"zz"))))
(ws 'assoc-string 'ok (byte-compile '(lambda nil (assoc-string '1 '1))))
(ws 'assoc-string 'few (byte-compile '(lambda nil (assoc-string '1))))
(ws 'assoc-string 'many (byte-compile '(lambda nil (assoc-string '1 '1 'nil 'nil))))
(ws 'assoc-string 'type (byte-compile '(lambda nil (assoc-string '"zz" '1))))
(ws 'assq 'ok (byte-compile '(lambda nil (assq '1 '(1 2)))))
(ws 'assq 'few (byte-compile '(lambda nil (assq '1))))
(ws 'assq 'many (byte-compile '(lambda nil (assq '1 '(1 2) 'nil))))
(ws 'assq 'type (byte-compile '(lambda nil (assq '"zz" '(1 2)))))
(ws 'atan 'ok (byte-compile '(lambda nil (atan '1))))
(ws 'atan 'few (byte-compile '(lambda nil (atan))))
(ws 'atan 'many (byte-compile '(lambda nil (atan '1 'nil 'nil))))
(ws 'atan 'type (byte-compile '(lambda nil (atan '"zz"))))
(ws 'atom 'ok (byte-compile '(lambda nil (atom '1))))
(ws 'atom 'few (byte-compile '(lambda nil (atom))))
(ws 'atom 'many (byte-compile '(lambda nil (atom '1 'nil))))
(ws 'atom 'type (byte-compile '(lambda nil (atom '"zz"))))
(ws 'bare-symbol 'ok (byte-compile '(lambda nil (bare-symbol 'car))))
(ws 'bare-symbol 'few (byte-compile '(lambda nil (bare-symbol))))
(ws 'bare-symbol 'many (byte-compile '(lambda nil (bare-symbol 'car 'nil))))
(ws 'bare-symbol 'type (byte-compile '(lambda nil (bare-symbol '"zz"))))
(ws 'bool-vector 'ok (byte-compile '(lambda nil (bool-vector))))
(ws 'bool-vector-p 'ok (byte-compile '(lambda nil (bool-vector-p '1))))
(ws 'bool-vector-p 'few (byte-compile '(lambda nil (bool-vector-p))))
(ws 'bool-vector-p 'many (byte-compile '(lambda nil (bool-vector-p '1 'nil))))
(ws 'bool-vector-p 'type (byte-compile '(lambda nil (bool-vector-p '"zz"))))
(ws 'boundp 'ok (byte-compile '(lambda nil (boundp 'car))))
(ws 'boundp 'few (byte-compile '(lambda nil (boundp))))
(ws 'boundp 'many (byte-compile '(lambda nil (boundp 'car 'nil))))
(ws 'boundp 'type (byte-compile '(lambda nil (boundp '"zz"))))
(ws 'buffer-substring 'ok (byte-compile '(lambda nil (buffer-substring '1 '1))))
(ws 'buffer-substring 'few (byte-compile '(lambda nil (buffer-substring '1))))
(ws 'buffer-substring 'many (byte-compile '(lambda nil (buffer-substring '1 '1 'nil))))
(ws 'buffer-substring 'type (byte-compile '(lambda nil (buffer-substring '"zz" '1))))
(ws 'buffer-substring-no-properties 'ok (byte-compile '(lambda nil (buffer-substring-no-properties '1 '1))))
(ws 'buffer-substring-no-properties 'few (byte-compile '(lambda nil (buffer-substring-no-properties '1))))
(ws 'buffer-substring-no-properties 'many (byte-compile '(lambda nil (buffer-substring-no-properties '1 '1 'nil))))
(ws 'buffer-substring-no-properties 'type (byte-compile '(lambda nil (buffer-substring-no-properties '"zz" '1))))
(ws 'bufferp 'ok (byte-compile '(lambda nil (bufferp '1))))
(ws 'bufferp 'few (byte-compile '(lambda nil (bufferp))))
(ws 'bufferp 'many (byte-compile '(lambda nil (bufferp '1 'nil))))
(ws 'bufferp 'type (byte-compile '(lambda nil (bufferp '"zz"))))
(ws 'butlast 'ok (byte-compile '(lambda nil (butlast '(1 2)))))
(ws 'butlast 'few (byte-compile '(lambda nil (butlast))))
(ws 'butlast 'many (byte-compile '(lambda nil (butlast '(1 2) 'nil 'nil))))
(ws 'butlast 'type (byte-compile '(lambda nil (butlast '"zz"))))
(ws 'byte-code-function-p 'ok (byte-compile '(lambda nil (byte-code-function-p '1))))
(ws 'byte-code-function-p 'few (byte-compile '(lambda nil (byte-code-function-p))))
(ws 'byte-code-function-p 'many (byte-compile '(lambda nil (byte-code-function-p '1 'nil))))
(ws 'byte-code-function-p 'type (byte-compile '(lambda nil (byte-code-function-p '"zz"))))
(ws 'car 'ok (byte-compile '(lambda nil (car '(1 2)))))
(ws 'car 'few (byte-compile '(lambda nil (car))))
(ws 'car 'many (byte-compile '(lambda nil (car '(1 2) 'nil))))
(ws 'car 'type (byte-compile '(lambda nil (car '"zz"))))
(ws 'cdr 'ok (byte-compile '(lambda nil (cdr '(1 2)))))
(ws 'cdr 'few (byte-compile '(lambda nil (cdr))))
(ws 'cdr 'many (byte-compile '(lambda nil (cdr '(1 2) 'nil))))
(ws 'cdr 'type (byte-compile '(lambda nil (cdr '"zz"))))
(ws 'ceiling 'ok (byte-compile '(lambda nil (ceiling '1))))
(ws 'ceiling 'few (byte-compile '(lambda nil (ceiling))))
(ws 'ceiling 'many (byte-compile '(lambda nil (ceiling '1 'nil 'nil))))
(ws 'ceiling 'type (byte-compile '(lambda nil (ceiling '"zz"))))
(ws 'char-table-p 'ok (byte-compile '(lambda nil (char-table-p '1))))
(ws 'char-table-p 'few (byte-compile '(lambda nil (char-table-p))))
(ws 'char-table-p 'many (byte-compile '(lambda nil (char-table-p '1 'nil))))
(ws 'char-table-p 'type (byte-compile '(lambda nil (char-table-p '"zz"))))
(ws 'char-to-string 'ok (byte-compile '(lambda nil (char-to-string '1))))
(ws 'char-to-string 'few (byte-compile '(lambda nil (char-to-string))))
(ws 'char-to-string 'many (byte-compile '(lambda nil (char-to-string '1 'nil))))
(ws 'char-to-string 'type (byte-compile '(lambda nil (char-to-string '"zz"))))
(ws 'concat 'ok (byte-compile '(lambda nil (concat))))
(ws 'cons 'ok (byte-compile '(lambda nil (cons '1 '1))))
(ws 'cons 'few (byte-compile '(lambda nil (cons '1))))
(ws 'cons 'many (byte-compile '(lambda nil (cons '1 '1 'nil))))
(ws 'cons 'type (byte-compile '(lambda nil (cons '"zz" '1))))
(ws 'consp 'ok (byte-compile '(lambda nil (consp '1))))
(ws 'consp 'few (byte-compile '(lambda nil (consp))))
(ws 'consp 'many (byte-compile '(lambda nil (consp '1 'nil))))
(ws 'consp 'type (byte-compile '(lambda nil (consp '"zz"))))
(ws 'copy-sequence 'ok (byte-compile '(lambda nil (copy-sequence '"a"))))
(ws 'copy-sequence 'few (byte-compile '(lambda nil (copy-sequence))))
(ws 'copy-sequence 'many (byte-compile '(lambda nil (copy-sequence '"a" 'nil))))
(ws 'copy-sequence 'type (byte-compile '(lambda nil (copy-sequence '7))))
(ws 'cos 'ok (byte-compile '(lambda nil (cos '1))))
(ws 'cos 'few (byte-compile '(lambda nil (cos))))
(ws 'cos 'many (byte-compile '(lambda nil (cos '1 'nil))))
(ws 'cos 'type (byte-compile '(lambda nil (cos '"zz"))))
(ws 'elt 'ok (byte-compile '(lambda nil (elt '"a" '1))))
(ws 'elt 'few (byte-compile '(lambda nil (elt '"a"))))
(ws 'elt 'many (byte-compile '(lambda nil (elt '"a" '1 'nil))))
(ws 'elt 'type (byte-compile '(lambda nil (elt '7 '1))))
(ws 'eq 'ok (byte-compile '(lambda nil (eq '1 '1))))
(ws 'eq 'few (byte-compile '(lambda nil (eq '1))))
(ws 'eq 'many (byte-compile '(lambda nil (eq '1 '1 'nil))))
(ws 'eq 'type (byte-compile '(lambda nil (eq '"zz" '1))))
(ws 'equal 'ok (byte-compile '(lambda nil (equal '1 '1))))
(ws 'equal 'few (byte-compile '(lambda nil (equal '1))))
(ws 'equal 'many (byte-compile '(lambda nil (equal '1 '1 'nil))))
(ws 'equal 'type (byte-compile '(lambda nil (equal '"zz" '1))))
(ws 'exp 'ok (byte-compile '(lambda nil (exp '1))))
(ws 'exp 'few (byte-compile '(lambda nil (exp))))
(ws 'exp 'many (byte-compile '(lambda nil (exp '1 'nil))))
(ws 'exp 'type (byte-compile '(lambda nil (exp '"zz"))))
(ws 'fboundp 'ok (byte-compile '(lambda nil (fboundp 'car))))
(ws 'fboundp 'few (byte-compile '(lambda nil (fboundp))))
(ws 'fboundp 'many (byte-compile '(lambda nil (fboundp 'car 'nil))))
(ws 'fboundp 'type (byte-compile '(lambda nil (fboundp '"zz"))))
(ws 'fceiling 'ok (byte-compile '(lambda nil (fceiling '1.5))))
(ws 'fceiling 'few (byte-compile '(lambda nil (fceiling))))
(ws 'fceiling 'many (byte-compile '(lambda nil (fceiling '1.5 'nil))))
(ws 'fceiling 'type (byte-compile '(lambda nil (fceiling '"zz"))))
(ws 'ffloor 'ok (byte-compile '(lambda nil (ffloor '1.5))))
(ws 'ffloor 'few (byte-compile '(lambda nil (ffloor))))
(ws 'ffloor 'many (byte-compile '(lambda nil (ffloor '1.5 'nil))))
(ws 'ffloor 'type (byte-compile '(lambda nil (ffloor '"zz"))))
(ws 'file-name-directory 'ok (byte-compile '(lambda nil (file-name-directory '"a"))))
(ws 'file-name-directory 'few (byte-compile '(lambda nil (file-name-directory))))
(ws 'file-name-directory 'many (byte-compile '(lambda nil (file-name-directory '"a" 'nil))))
(ws 'file-name-directory 'type (byte-compile '(lambda nil (file-name-directory '7))))
(ws 'file-name-nondirectory 'ok (byte-compile '(lambda nil (file-name-nondirectory '"a"))))
(ws 'file-name-nondirectory 'few (byte-compile '(lambda nil (file-name-nondirectory))))
(ws 'file-name-nondirectory 'many (byte-compile '(lambda nil (file-name-nondirectory '"a" 'nil))))
(ws 'file-name-nondirectory 'type (byte-compile '(lambda nil (file-name-nondirectory '7))))
(ws 'float 'ok (byte-compile '(lambda nil (float '1))))
(ws 'float 'few (byte-compile '(lambda nil (float))))
(ws 'float 'many (byte-compile '(lambda nil (float '1 'nil))))
(ws 'float 'type (byte-compile '(lambda nil (float '"zz"))))
(ws 'floatp 'ok (byte-compile '(lambda nil (floatp '1))))
(ws 'floatp 'few (byte-compile '(lambda nil (floatp))))
(ws 'floatp 'many (byte-compile '(lambda nil (floatp '1 'nil))))
(ws 'floatp 'type (byte-compile '(lambda nil (floatp '"zz"))))
(ws 'floor 'ok (byte-compile '(lambda nil (floor '1))))
(ws 'floor 'few (byte-compile '(lambda nil (floor))))
(ws 'floor 'many (byte-compile '(lambda nil (floor '1 'nil 'nil))))
(ws 'floor 'type (byte-compile '(lambda nil (floor '"zz"))))
(ws 'format 'ok (byte-compile '(lambda nil (format '"a"))))
(ws 'format 'few (byte-compile '(lambda nil (format))))
(ws 'format 'type (byte-compile '(lambda nil (format '7))))
(ws 'forward-word 'ok (byte-compile '(lambda nil (forward-word))))
(ws 'forward-word 'many (byte-compile '(lambda nil (forward-word 'nil 'nil))))
(ws 'fround 'ok (byte-compile '(lambda nil (fround '1.5))))
(ws 'fround 'few (byte-compile '(lambda nil (fround))))
(ws 'fround 'many (byte-compile '(lambda nil (fround '1.5 'nil))))
(ws 'fround 'type (byte-compile '(lambda nil (fround '"zz"))))
(ws 'ftruncate 'ok (byte-compile '(lambda nil (ftruncate '1.5))))
(ws 'ftruncate 'few (byte-compile '(lambda nil (ftruncate))))
(ws 'ftruncate 'many (byte-compile '(lambda nil (ftruncate '1.5 'nil))))
(ws 'ftruncate 'type (byte-compile '(lambda nil (ftruncate '"zz"))))
(ws 'functionp 'ok (byte-compile '(lambda nil (functionp '1))))
(ws 'functionp 'few (byte-compile '(lambda nil (functionp))))
(ws 'functionp 'many (byte-compile '(lambda nil (functionp '1 'nil))))
(ws 'functionp 'type (byte-compile '(lambda nil (functionp '"zz"))))
(ws 'gethash 'ok (byte-compile '(lambda nil (gethash '1 (make-hash-table)))))
(ws 'gethash 'few (byte-compile '(lambda nil (gethash '1))))
(ws 'gethash 'many (byte-compile '(lambda nil (gethash '1 (make-hash-table) 'nil 'nil))))
(ws 'gethash 'type (byte-compile '(lambda nil (gethash '"zz" (make-hash-table)))))
(ws 'hash-table-count 'ok (byte-compile '(lambda nil (hash-table-count (make-hash-table)))))
(ws 'hash-table-count 'few (byte-compile '(lambda nil (hash-table-count))))
(ws 'hash-table-count 'many (byte-compile '(lambda nil (hash-table-count (make-hash-table) 'nil))))
(ws 'hash-table-count 'type (byte-compile '(lambda nil (hash-table-count '"zz"))))
(ws 'hash-table-p 'ok (byte-compile '(lambda nil (hash-table-p '1))))
(ws 'hash-table-p 'few (byte-compile '(lambda nil (hash-table-p))))
(ws 'hash-table-p 'many (byte-compile '(lambda nil (hash-table-p '1 'nil))))
(ws 'hash-table-p 'type (byte-compile '(lambda nil (hash-table-p '"zz"))))
(ws 'integerp 'ok (byte-compile '(lambda nil (integerp '1))))
(ws 'integerp 'few (byte-compile '(lambda nil (integerp))))
(ws 'integerp 'many (byte-compile '(lambda nil (integerp '1 'nil))))
(ws 'integerp 'type (byte-compile '(lambda nil (integerp '"zz"))))
(ws 'last 'ok (byte-compile '(lambda nil (last '1))))
(ws 'last 'few (byte-compile '(lambda nil (last))))
(ws 'last 'many (byte-compile '(lambda nil (last '1 'nil 'nil))))
(ws 'last 'type (byte-compile '(lambda nil (last '"zz"))))
(ws 'length 'ok (byte-compile '(lambda nil (length '"a"))))
(ws 'length 'few (byte-compile '(lambda nil (length))))
(ws 'length 'many (byte-compile '(lambda nil (length '"a" 'nil))))
(ws 'length 'type (byte-compile '(lambda nil (length '7))))
(ws 'listp 'ok (byte-compile '(lambda nil (listp '1))))
(ws 'listp 'few (byte-compile '(lambda nil (listp))))
(ws 'listp 'many (byte-compile '(lambda nil (listp '1 'nil))))
(ws 'listp 'type (byte-compile '(lambda nil (listp '"zz"))))
(ws 'log 'ok (byte-compile '(lambda nil (log '1))))
(ws 'log 'few (byte-compile '(lambda nil (log))))
(ws 'log 'many (byte-compile '(lambda nil (log '1 'nil 'nil))))
(ws 'log 'type (byte-compile '(lambda nil (log '"zz"))))
(ws 'logand 'ok (byte-compile '(lambda nil (logand))))
(ws 'logb 'ok (byte-compile '(lambda nil (logb '1))))
(ws 'logb 'few (byte-compile '(lambda nil (logb))))
(ws 'logb 'many (byte-compile '(lambda nil (logb '1 'nil))))
(ws 'logb 'type (byte-compile '(lambda nil (logb '"zz"))))
(ws 'logior 'ok (byte-compile '(lambda nil (logior))))
(ws 'lognot 'ok (byte-compile '(lambda nil (lognot '1))))
(ws 'lognot 'few (byte-compile '(lambda nil (lognot))))
(ws 'lognot 'many (byte-compile '(lambda nil (lognot '1 'nil))))
(ws 'lognot 'type (byte-compile '(lambda nil (lognot '"zz"))))
(ws 'logxor 'ok (byte-compile '(lambda nil (logxor))))
(ws 'make-bool-vector 'ok (byte-compile '(lambda nil (make-bool-vector '1 '1))))
(ws 'make-bool-vector 'few (byte-compile '(lambda nil (make-bool-vector '1))))
(ws 'make-bool-vector 'many (byte-compile '(lambda nil (make-bool-vector '1 '1 'nil))))
(ws 'make-bool-vector 'type (byte-compile '(lambda nil (make-bool-vector '"zz" '1))))
(ws 'make-byte-code 'ok (byte-compile '(lambda nil (make-byte-code '1 '"a" '[1 2] '1))))
(ws 'make-byte-code 'few (byte-compile '(lambda nil (make-byte-code '1 '"a" '[1 2]))))
(ws 'make-char-table 'ok (byte-compile '(lambda nil (make-char-table 'car))))
(ws 'make-char-table 'few (byte-compile '(lambda nil (make-char-table))))
(ws 'make-char-table 'many (byte-compile '(lambda nil (make-char-table 'car 'nil 'nil))))
(ws 'make-char-table 'type (byte-compile '(lambda nil (make-char-table '"zz"))))
(ws 'make-hash-table 'ok (byte-compile '(lambda nil (make-hash-table))))
(ws 'make-record 'ok (byte-compile '(lambda nil (make-record '1 '1 '1))))
(ws 'make-record 'few (byte-compile '(lambda nil (make-record '1 '1))))
(ws 'make-record 'many (byte-compile '(lambda nil (make-record '1 '1 '1 'nil))))
(ws 'make-record 'type (byte-compile '(lambda nil (make-record '"zz" '1 '1))))
(ws 'make-string 'ok (byte-compile '(lambda nil (make-string '1 '1))))
(ws 'make-string 'few (byte-compile '(lambda nil (make-string '1))))
(ws 'make-string 'many (byte-compile '(lambda nil (make-string '1 '1 'nil 'nil))))
(ws 'make-string 'type (byte-compile '(lambda nil (make-string '"zz" '1))))
(ws 'make-symbol 'ok (byte-compile '(lambda nil (make-symbol '"a"))))
(ws 'make-symbol 'few (byte-compile '(lambda nil (make-symbol))))
(ws 'make-symbol 'many (byte-compile '(lambda nil (make-symbol '"a" 'nil))))
(ws 'make-symbol 'type (byte-compile '(lambda nil (make-symbol '7))))
(ws 'make-vector 'ok (byte-compile '(lambda nil (make-vector '1 '1))))
(ws 'make-vector 'few (byte-compile '(lambda nil (make-vector '1))))
(ws 'make-vector 'many (byte-compile '(lambda nil (make-vector '1 '1 'nil))))
(ws 'make-vector 'type (byte-compile '(lambda nil (make-vector '"zz" '1))))
(ws 'markerp 'ok (byte-compile '(lambda nil (markerp '1))))
(ws 'markerp 'few (byte-compile '(lambda nil (markerp))))
(ws 'markerp 'many (byte-compile '(lambda nil (markerp '1 'nil))))
(ws 'markerp 'type (byte-compile '(lambda nil (markerp '"zz"))))
(ws 'match-beginning 'ok (byte-compile '(lambda nil (match-beginning '1))))
(ws 'match-beginning 'few (byte-compile '(lambda nil (match-beginning))))
(ws 'match-beginning 'many (byte-compile '(lambda nil (match-beginning '1 'nil))))
(ws 'match-beginning 'type (byte-compile '(lambda nil (match-beginning '"zz"))))
(ws 'match-end 'ok (byte-compile '(lambda nil (match-end '1))))
(ws 'match-end 'few (byte-compile '(lambda nil (match-end))))
(ws 'match-end 'many (byte-compile '(lambda nil (match-end '1 'nil))))
(ws 'match-end 'type (byte-compile '(lambda nil (match-end '"zz"))))
(ws 'max 'ok (byte-compile '(lambda nil (max '1))))
(ws 'max 'few (byte-compile '(lambda nil (max))))
(ws 'max 'type (byte-compile '(lambda nil (max '"zz"))))
(ws 'member 'ok (byte-compile '(lambda nil (member '1 '(1 2)))))
(ws 'member 'few (byte-compile '(lambda nil (member '1))))
(ws 'member 'many (byte-compile '(lambda nil (member '1 '(1 2) 'nil))))
(ws 'member 'type (byte-compile '(lambda nil (member '"zz" '(1 2)))))
(ws 'memq 'ok (byte-compile '(lambda nil (memq '1 '(1 2)))))
(ws 'memq 'few (byte-compile '(lambda nil (memq '1))))
(ws 'memq 'many (byte-compile '(lambda nil (memq '1 '(1 2) 'nil))))
(ws 'memq 'type (byte-compile '(lambda nil (memq '"zz" '(1 2)))))
(ws 'min 'ok (byte-compile '(lambda nil (min '1))))
(ws 'min 'few (byte-compile '(lambda nil (min))))
(ws 'min 'type (byte-compile '(lambda nil (min '"zz"))))
(ws 'mod 'ok (byte-compile '(lambda nil (mod '1 '1))))
(ws 'mod 'few (byte-compile '(lambda nil (mod '1))))
(ws 'mod 'many (byte-compile '(lambda nil (mod '1 '1 'nil))))
(ws 'mod 'type (byte-compile '(lambda nil (mod '"zz" '1))))
(ws 'multibyte-string-p 'ok (byte-compile '(lambda nil (multibyte-string-p '1))))
(ws 'multibyte-string-p 'few (byte-compile '(lambda nil (multibyte-string-p))))
(ws 'multibyte-string-p 'many (byte-compile '(lambda nil (multibyte-string-p '1 'nil))))
(ws 'multibyte-string-p 'type (byte-compile '(lambda nil (multibyte-string-p '"zz"))))
(ws 'natnump 'ok (byte-compile '(lambda nil (natnump '1))))
(ws 'natnump 'few (byte-compile '(lambda nil (natnump))))
(ws 'natnump 'many (byte-compile '(lambda nil (natnump '1 'nil))))
(ws 'natnump 'type (byte-compile '(lambda nil (natnump '"zz"))))
(ws 'nlistp 'ok (byte-compile '(lambda nil (nlistp '1))))
(ws 'nlistp 'few (byte-compile '(lambda nil (nlistp))))
(ws 'nlistp 'many (byte-compile '(lambda nil (nlistp '1 'nil))))
(ws 'nlistp 'type (byte-compile '(lambda nil (nlistp '"zz"))))
(ws 'nth 'ok (byte-compile '(lambda nil (nth '1 '(1 2)))))
(ws 'nth 'few (byte-compile '(lambda nil (nth '1))))
(ws 'nth 'many (byte-compile '(lambda nil (nth '1 '(1 2) 'nil))))
(ws 'nth 'type (byte-compile '(lambda nil (nth '"zz" '(1 2)))))
(ws 'nthcdr 'ok (byte-compile '(lambda nil (nthcdr '1 '(1 2)))))
(ws 'nthcdr 'few (byte-compile '(lambda nil (nthcdr '1))))
(ws 'nthcdr 'many (byte-compile '(lambda nil (nthcdr '1 '(1 2) 'nil))))
(ws 'nthcdr 'type (byte-compile '(lambda nil (nthcdr '"zz" '(1 2)))))
(ws 'null 'ok (byte-compile '(lambda nil (null '1))))
(ws 'null 'few (byte-compile '(lambda nil (null))))
(ws 'null 'many (byte-compile '(lambda nil (null '1 'nil))))
(ws 'null 'type (byte-compile '(lambda nil (null '"zz"))))
(ws 'number-to-string 'ok (byte-compile '(lambda nil (number-to-string '1))))
(ws 'number-to-string 'few (byte-compile '(lambda nil (number-to-string))))
(ws 'number-to-string 'many (byte-compile '(lambda nil (number-to-string '1 'nil))))
(ws 'number-to-string 'type (byte-compile '(lambda nil (number-to-string '"zz"))))
(ws 'numberp 'ok (byte-compile '(lambda nil (numberp '1))))
(ws 'numberp 'few (byte-compile '(lambda nil (numberp))))
(ws 'numberp 'many (byte-compile '(lambda nil (numberp '1 'nil))))
(ws 'numberp 'type (byte-compile '(lambda nil (numberp '"zz"))))
(ws 'obarrayp 'ok (byte-compile '(lambda nil (obarrayp '1))))
(ws 'obarrayp 'few (byte-compile '(lambda nil (obarrayp))))
(ws 'obarrayp 'many (byte-compile '(lambda nil (obarrayp '1 'nil))))
(ws 'obarrayp 'type (byte-compile '(lambda nil (obarrayp '"zz"))))
(ws 'plist-get 'ok (byte-compile '(lambda nil (plist-get '1 '1))))
(ws 'plist-get 'few (byte-compile '(lambda nil (plist-get '1))))
(ws 'plist-get 'many (byte-compile '(lambda nil (plist-get '1 '1 'nil 'nil))))
(ws 'plist-get 'type (byte-compile '(lambda nil (plist-get '"zz" '1))))
(ws 'puthash 'ok (byte-compile '(lambda nil (puthash '1 '1 (make-hash-table)))))
(ws 'puthash 'few (byte-compile '(lambda nil (puthash '1 '1))))
(ws 'puthash 'many (byte-compile '(lambda nil (puthash '1 '1 (make-hash-table) 'nil))))
(ws 'puthash 'type (byte-compile '(lambda nil (puthash '"zz" '1 (make-hash-table)))))
(ws 'rassoc 'ok (byte-compile '(lambda nil (rassoc '1 '(1 2)))))
(ws 'rassoc 'few (byte-compile '(lambda nil (rassoc '1))))
(ws 'rassoc 'many (byte-compile '(lambda nil (rassoc '1 '(1 2) 'nil))))
(ws 'rassoc 'type (byte-compile '(lambda nil (rassoc '"zz" '(1 2)))))
(ws 'rassq 'ok (byte-compile '(lambda nil (rassq '1 '(1 2)))))
(ws 'rassq 'few (byte-compile '(lambda nil (rassq '1))))
(ws 'rassq 'many (byte-compile '(lambda nil (rassq '1 '(1 2) 'nil))))
(ws 'rassq 'type (byte-compile '(lambda nil (rassq '"zz" '(1 2)))))
(ws 'record 'ok (byte-compile '(lambda nil (record '1))))
(ws 'record 'few (byte-compile '(lambda nil (record))))
(ws 'record 'type (byte-compile '(lambda nil (record '"zz"))))
(ws 'recordp 'ok (byte-compile '(lambda nil (recordp '1))))
(ws 'recordp 'few (byte-compile '(lambda nil (recordp))))
(ws 'recordp 'many (byte-compile '(lambda nil (recordp '1 'nil))))
(ws 'recordp 'type (byte-compile '(lambda nil (recordp '"zz"))))
(ws 'remhash 'ok (byte-compile '(lambda nil (remhash '1 (make-hash-table)))))
(ws 'remhash 'few (byte-compile '(lambda nil (remhash '1))))
(ws 'remhash 'many (byte-compile '(lambda nil (remhash '1 (make-hash-table) 'nil))))
(ws 'remhash 'type (byte-compile '(lambda nil (remhash '"zz" (make-hash-table)))))
(ws 'run-hook-with-args 'ok (byte-compile '(lambda nil (run-hook-with-args 'car))))
(ws 'run-hook-with-args 'few (byte-compile '(lambda nil (run-hook-with-args))))
(ws 'run-hook-with-args 'type (byte-compile '(lambda nil (run-hook-with-args '"zz"))))
(ws 'run-hook-with-args-until-failure 'ok (byte-compile '(lambda nil (run-hook-with-args-until-failure 'car))))
(ws 'run-hook-with-args-until-failure 'few (byte-compile '(lambda nil (run-hook-with-args-until-failure))))
(ws 'run-hook-with-args-until-failure 'type (byte-compile '(lambda nil (run-hook-with-args-until-failure '"zz"))))
(ws 'run-hook-with-args-until-success 'ok (byte-compile '(lambda nil (run-hook-with-args-until-success 'car))))
(ws 'run-hook-with-args-until-success 'few (byte-compile '(lambda nil (run-hook-with-args-until-success))))
(ws 'run-hook-with-args-until-success 'type (byte-compile '(lambda nil (run-hook-with-args-until-success '"zz"))))
(ws 'run-hooks 'ok (byte-compile '(lambda nil (run-hooks))))
(ws 'sequencep 'ok (byte-compile '(lambda nil (sequencep '1))))
(ws 'sequencep 'few (byte-compile '(lambda nil (sequencep))))
(ws 'sequencep 'many (byte-compile '(lambda nil (sequencep '1 'nil))))
(ws 'sequencep 'type (byte-compile '(lambda nil (sequencep '"zz"))))
(ws 'sin 'ok (byte-compile '(lambda nil (sin '1))))
(ws 'sin 'few (byte-compile '(lambda nil (sin))))
(ws 'sin 'many (byte-compile '(lambda nil (sin '1 'nil))))
(ws 'sin 'type (byte-compile '(lambda nil (sin '"zz"))))
(ws 'special-form-p 'ok (byte-compile '(lambda nil (special-form-p '1))))
(ws 'special-form-p 'few (byte-compile '(lambda nil (special-form-p))))
(ws 'special-form-p 'many (byte-compile '(lambda nil (special-form-p '1 'nil))))
(ws 'special-form-p 'type (byte-compile '(lambda nil (special-form-p '"zz"))))
(ws 'sqrt 'ok (byte-compile '(lambda nil (sqrt '1))))
(ws 'sqrt 'few (byte-compile '(lambda nil (sqrt))))
(ws 'sqrt 'many (byte-compile '(lambda nil (sqrt '1 'nil))))
(ws 'sqrt 'type (byte-compile '(lambda nil (sqrt '"zz"))))
(ws 'string-as-multibyte 'ok (byte-compile '(lambda nil (string-as-multibyte '"a"))))
(ws 'string-as-multibyte 'few (byte-compile '(lambda nil (string-as-multibyte))))
(ws 'string-as-multibyte 'many (byte-compile '(lambda nil (string-as-multibyte '"a" 'nil))))
(ws 'string-as-multibyte 'type (byte-compile '(lambda nil (string-as-multibyte '7))))
(ws 'string-as-unibyte 'ok (byte-compile '(lambda nil (string-as-unibyte '"a"))))
(ws 'string-as-unibyte 'few (byte-compile '(lambda nil (string-as-unibyte))))
(ws 'string-as-unibyte 'many (byte-compile '(lambda nil (string-as-unibyte '"a" 'nil))))
(ws 'string-as-unibyte 'type (byte-compile '(lambda nil (string-as-unibyte '7))))
(ws 'string-bytes 'ok (byte-compile '(lambda nil (string-bytes '"a"))))
(ws 'string-bytes 'few (byte-compile '(lambda nil (string-bytes))))
(ws 'string-bytes 'many (byte-compile '(lambda nil (string-bytes '"a" 'nil))))
(ws 'string-bytes 'type (byte-compile '(lambda nil (string-bytes '7))))
(ws 'string-make-multibyte 'ok (byte-compile '(lambda nil (string-make-multibyte '"a"))))
(ws 'string-make-multibyte 'few (byte-compile '(lambda nil (string-make-multibyte))))
(ws 'string-make-multibyte 'many (byte-compile '(lambda nil (string-make-multibyte '"a" 'nil))))
(ws 'string-make-multibyte 'type (byte-compile '(lambda nil (string-make-multibyte '7))))
(ws 'string-make-unibyte 'ok (byte-compile '(lambda nil (string-make-unibyte '"a"))))
(ws 'string-make-unibyte 'few (byte-compile '(lambda nil (string-make-unibyte))))
(ws 'string-make-unibyte 'many (byte-compile '(lambda nil (string-make-unibyte '"a" 'nil))))
(ws 'string-make-unibyte 'type (byte-compile '(lambda nil (string-make-unibyte '7))))
(ws 'string-to-char 'ok (byte-compile '(lambda nil (string-to-char '"a"))))
(ws 'string-to-char 'few (byte-compile '(lambda nil (string-to-char))))
(ws 'string-to-char 'many (byte-compile '(lambda nil (string-to-char '"a" 'nil))))
(ws 'string-to-char 'type (byte-compile '(lambda nil (string-to-char '7))))
(ws 'string-to-multibyte 'ok (byte-compile '(lambda nil (string-to-multibyte '"a"))))
(ws 'string-to-multibyte 'few (byte-compile '(lambda nil (string-to-multibyte))))
(ws 'string-to-multibyte 'many (byte-compile '(lambda nil (string-to-multibyte '"a" 'nil))))
(ws 'string-to-multibyte 'type (byte-compile '(lambda nil (string-to-multibyte '7))))
(ws 'string-to-number 'ok (byte-compile '(lambda nil (string-to-number '"a"))))
(ws 'string-to-number 'few (byte-compile '(lambda nil (string-to-number))))
(ws 'string-to-number 'many (byte-compile '(lambda nil (string-to-number '"a" 'nil 'nil))))
(ws 'string-to-number 'type (byte-compile '(lambda nil (string-to-number '7))))
(ws 'string-to-unibyte 'ok (byte-compile '(lambda nil (string-to-unibyte '"a"))))
(ws 'string-to-unibyte 'few (byte-compile '(lambda nil (string-to-unibyte))))
(ws 'string-to-unibyte 'many (byte-compile '(lambda nil (string-to-unibyte '"a" 'nil))))
(ws 'string-to-unibyte 'type (byte-compile '(lambda nil (string-to-unibyte '7))))
(ws 'stringp 'ok (byte-compile '(lambda nil (stringp '1))))
(ws 'stringp 'few (byte-compile '(lambda nil (stringp))))
(ws 'stringp 'many (byte-compile '(lambda nil (stringp '1 'nil))))
(ws 'stringp 'type (byte-compile '(lambda nil (stringp '"zz"))))
(ws 'subrp 'ok (byte-compile '(lambda nil (subrp '1))))
(ws 'subrp 'few (byte-compile '(lambda nil (subrp))))
(ws 'subrp 'many (byte-compile '(lambda nil (subrp '1 'nil))))
(ws 'subrp 'type (byte-compile '(lambda nil (subrp '"zz"))))
(ws 'substring 'ok (byte-compile '(lambda nil (substring '"a"))))
(ws 'substring 'few (byte-compile '(lambda nil (substring))))
(ws 'substring 'many (byte-compile '(lambda nil (substring '"a" 'nil 'nil 'nil))))
(ws 'substring 'type (byte-compile '(lambda nil (substring '7))))
(ws 'symbol-name 'ok (byte-compile '(lambda nil (symbol-name 'car))))
(ws 'symbol-name 'few (byte-compile '(lambda nil (symbol-name))))
(ws 'symbol-name 'many (byte-compile '(lambda nil (symbol-name 'car 'nil))))
(ws 'symbol-name 'type (byte-compile '(lambda nil (symbol-name '"zz"))))
(ws 'symbol-value 'ok (byte-compile '(lambda nil (symbol-value 'nil))))
(ws 'symbol-value 'few (byte-compile '(lambda nil (symbol-value))))
(ws 'symbol-value 'many (byte-compile '(lambda nil (symbol-value 'nil 'nil))))
(ws 'symbol-value 'type (byte-compile '(lambda nil (symbol-value '"zz"))))
(ws 'symbol-with-pos-p 'ok (byte-compile '(lambda nil (symbol-with-pos-p '1))))
(ws 'symbol-with-pos-p 'few (byte-compile '(lambda nil (symbol-with-pos-p))))
(ws 'symbol-with-pos-p 'many (byte-compile '(lambda nil (symbol-with-pos-p '1 'nil))))
(ws 'symbol-with-pos-p 'type (byte-compile '(lambda nil (symbol-with-pos-p '"zz"))))
(ws 'symbolp 'ok (byte-compile '(lambda nil (symbolp '1))))
(ws 'symbolp 'few (byte-compile '(lambda nil (symbolp))))
(ws 'symbolp 'many (byte-compile '(lambda nil (symbolp '1 'nil))))
(ws 'symbolp 'type (byte-compile '(lambda nil (symbolp '"zz"))))
(ws 'tan 'ok (byte-compile '(lambda nil (tan '1))))
(ws 'tan 'few (byte-compile '(lambda nil (tan))))
(ws 'tan 'many (byte-compile '(lambda nil (tan '1 'nil))))
(ws 'tan 'type (byte-compile '(lambda nil (tan '"zz"))))
(ws 'test-completion 'ok (byte-compile '(lambda nil (test-completion '"a" '(1 2)))))
(ws 'test-completion 'few (byte-compile '(lambda nil (test-completion '"a"))))
(ws 'test-completion 'many (byte-compile '(lambda nil (test-completion '"a" '(1 2) 'nil 'nil))))
(ws 'test-completion 'type (byte-compile '(lambda nil (test-completion '7 '(1 2)))))
(ws 'truncate 'ok (byte-compile '(lambda nil (truncate '1))))
(ws 'truncate 'few (byte-compile '(lambda nil (truncate))))
(ws 'truncate 'many (byte-compile '(lambda nil (truncate '1 'nil 'nil))))
(ws 'truncate 'type (byte-compile '(lambda nil (truncate '"zz"))))
(ws 'try-completion 'ok (byte-compile '(lambda nil (try-completion '"a" '(1 2)))))
(ws 'try-completion 'few (byte-compile '(lambda nil (try-completion '"a"))))
(ws 'try-completion 'many (byte-compile '(lambda nil (try-completion '"a" '(1 2) 'nil 'nil))))
(ws 'try-completion 'type (byte-compile '(lambda nil (try-completion '7 '(1 2)))))
(ws 'type-of 'ok (byte-compile '(lambda nil (type-of '1))))
(ws 'type-of 'few (byte-compile '(lambda nil (type-of))))
(ws 'type-of 'many (byte-compile '(lambda nil (type-of '1 'nil))))
(ws 'type-of 'type (byte-compile '(lambda nil (type-of '"zz"))))
(ws 'unibyte-string 'ok (byte-compile '(lambda nil (unibyte-string))))
(ws 'vector 'ok (byte-compile '(lambda nil (vector))))
(ws 'vectorp 'ok (byte-compile '(lambda nil (vectorp '1))))
(ws 'vectorp 'few (byte-compile '(lambda nil (vectorp))))
(ws 'vectorp 'many (byte-compile '(lambda nil (vectorp '1 'nil))))
(ws 'vectorp 'type (byte-compile '(lambda nil (vectorp '"zz"))))
(ws 'zerop 'ok (byte-compile '(lambda nil (zerop '1))))
(ws 'zerop 'few (byte-compile '(lambda nil (zerop))))
(ws 'zerop 'many (byte-compile '(lambda nil (zerop '1 'nil))))
(ws 'zerop 'type (byte-compile '(lambda nil (zerop '"zz"))))
;; Hand-written valid arguments for names the generator could not satisfy.
(put 'ws-type 'char-table-extra-slots 2)
(defun ws-ct () (make-char-table 'ws-type ?d))
(ws 'char-table-subtype 'ok (byte-compile '(lambda () (char-table-subtype (ws-ct)))))
(ws 'char-table-parent 'ok (byte-compile '(lambda () (char-table-parent (ws-ct)))))
(ws 'char-table-range 'ok (byte-compile '(lambda () (char-table-range (ws-ct) ?a))))
(ws 'set-char-table-range 'ok (byte-compile '(lambda () (set-char-table-range (ws-ct) ?a 5))))
(ws 'char-table-extra-slot 'ok (byte-compile '(lambda () (char-table-extra-slot (ws-ct) 1))))
(ws 'set-char-table-extra-slot 'ok (byte-compile '(lambda () (set-char-table-extra-slot (ws-ct) 1 3))))
(ws 'set-char-table-parent 'ok (byte-compile '(lambda () (char-table-p (set-char-table-parent (ws-ct) (ws-ct))))))
(ws 'compare-strings 'ok (byte-compile '(lambda () (compare-strings "abc" 0 2 "abd" 0 2))))
(ws 'make-closure 'ok (byte-compile '(lambda () (functionp (make-closure (byte-compile (lambda () 1)))))))
