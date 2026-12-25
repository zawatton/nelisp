;;; tier-map.el --- Snapshot the live runtime's callable tiers -*- lexical-binding: t; -*-

;; Recipe (also used by tier-check.sh): NELISP_HOME=PIN PIN/target/nelisp
;; --cold-load-from PIN/build/nemacs-runtime.dump --load ABS/tier-map.el
;; Output is name, tier, provider TSV. No source catalog is loaded.
;; Profiler engines: tree=0, fx=1, bytecode=2, native=3, subr=4;
;; see nl_prof_tier, m5_fx_run and m5_fx_rec_valid in the runtime builder.
;; A row describes the installed provider, not a promise about all argument
;; shapes: recursion limits, dynamic bindings and entry guards can decline it.
;; Uncompiled/pending closures are tree, never presumed to be FX/native.

(nemacs-runtime-dump-reinit)
;; A bounded, identical warm-up on both sides reaches the lazy providers
;; involved in the r147 package-bytecode regression. No file is created.
(with-temp-buffer
  (dotimes (_ 4)
    (erase-buffer)
    (insert "one\ntwo\n")
    (buffer-line-statistics)
    (current-column))
  (file-truename default-directory))

;; Capture names before installing the observer itself, and stop new lazy
;; compilations while observing. Existing FX/native providers still run.
(defvar selfgate-tier--symbols nil)
(mapatoms (lambda (s) (when (fboundp s) (push s selfgate-tier--symbols))))
(setq nelisp-fx-enabled nil)

(defun selfgate-tier--field (s)
  "Escape TSV delimiters and backslashes in S, without dropping names."
  (let ((i 0) (out nil))
    (while (< i (length s))
      (let ((c (aref s i)))
        (push (cond ((= c 92) "\\\\") ((= c 9) "\\t")
                    ((= c 10) "\\n") ((= c 13) "\\r")
                    (t (char-to-string c))) out))
      (setq i (1+ i)))
    (apply #'concat (nreverse out))))

(defun selfgate-tier--source (file)
  "Remove build-machine prefixes while preserving repository paths."
  (let ((best nil))
    (dolist (part '("/packages/" "/vendor/" "/scripts/" "/lisp/" "/src/" "/gui/"))
      (let ((p (string-match (regexp-quote part) file)))
        (when (and p (or (null best) (< p best))) (setq best p))))
    (if best (substring file (1+ best)) (file-name-nondirectory file))))

(defun selfgate-tier--same (a b)
  "Runtime m5_fx_list_same: compare list elements by identity."
  (while (and (consp a) (consp b) (eq (car a) (car b)))
    (setq a (cdr a) b (cdr b)))
  (eq a b))

(defun selfgate-tier--record (c)
  "Find the live shape, as m5_fx_rec_valid does, without compiling C."
  (let* ((head (gethash (nthcdr 3 c) nelisp--fx-table))
         (rows (and (vectorp head)
                    (cons head (and (>= (length head) 12) (aref head 10)))))
         (found nil))
    (while (and rows (null found))
      (let ((r (car rows)))
        (when (and (vectorp r) (>= (length r) 10)
                   (selfgate-tier--same (nth 1 c) (aref r 8))
                   (selfgate-tier--same (nth 2 c) (aref r 9)))
          (setq found r)))
      (setq rows (cdr rows)))
    found))

(defun selfgate-tier--classify (s sources aot)
  "Return the resolved tier and provider of S, including alias/macro wrappers."
  (let ((fn (symbol-function s)) (seen (list s)) (target s)
        (prefix "") (detail "") (tier nil))
    (while (and fn (symbolp fn) (not (memq fn seen)))
      (setq target fn seen (cons fn seen) prefix "alias:"
            fn (and (fboundp fn) (symbol-function fn))))
    (when (eq (car-safe fn) 'macro)
      (setq prefix (concat prefix "macro:") fn (cdr fn)))
    (setq tier
          (cond
           ((null fn) "missing")
           ((symbolp fn) "cycle")
           ((autoloadp fn) (setq detail (format "autoload=%s;" (nth 1 fn))) "autoload")
           ((native-comp-function-p fn) "native")
           ((subrp fn) "subr")
           ((byte-code-function-p fn)
            (let ((id (gethash fn aot)))
              (if id (progn (setq detail (format "aot-row=%d;" id)) "native")
                "bytecode")))
           (t
            (let* ((c (if (consp fn) fn (nelisp--closure-cons fn)))
                   (r (and (eq (car-safe c) 'closure) (selfgate-tier--record c))))
              (if (not r) "tree"
                (let ((n (aref r 1)))
                  (setq detail (format "fx-owner=%s;" (aref r 4)))
                  (if (<= n -16)
                      (progn (setq detail (concat detail (format "native-row=%d;" (- -16 n))))
                             "native")
                    "fx")))))))
    (list (concat prefix tier)
          (concat (if (eq target s) "" (format "alias=%s;" target))
                  detail (or (gethash target sources) "-")))))

(let ((sources (make-hash-table :test 'eq))
      (aot (make-hash-table :test 'eq)) (rows nil))
  ;; wf_aot_find_in authenticates by live object identity, not symbol name.
  ;; Detached/saved install tables are deliberately excluded.
  (when (and (boundp 'nelisp--aot-table) (vectorp nelisp--aot-table)
             (boundp 'nelisp--aot-lean-words))
    (let ((k (/ (- (length nelisp--aot-table) nelisp--aot-lean-words 1) 2)))
      (when (and (<= 0 k) (<= k 16)
                 (eq (aref nelisp--aot-table (+ nelisp--aot-lean-words (* 2 k))) t))
        (dotimes (i k)
          (let ((f (aref nelisp--aot-table i)))
            (when (byte-code-function-p f) (puthash f i aot)))))))
  ;; Index once, rather than doing symbol-file's history walk for each name.
  (dolist (entry load-history)
    (when (stringp (car entry))
      (let ((file (selfgate-tier--source (car entry))))
        (dolist (item (cdr entry))
          (when (and (consp item) (eq (car item) 'defun)
                     (not (gethash (cdr item) sources)))
            (puthash (cdr item) file sources))))))
  (dolist (s selfgate-tier--symbols)
    (let ((r (selfgate-tier--classify s sources aot)))
      (push (concat (selfgate-tier--field (symbol-name s)) "\t" (car r) "\t"
                    (selfgate-tier--field (nth 1 r)) "\n") rows)))
  (princ "# tier-map-v1; phase=buffer-warm-v1; name\ttier\tprovider\n")
  (dolist (row (sort rows #'string<)) (princ row))
  (princ (format "# complete rows=%d\n" (length rows))))
(kill-emacs 0)
