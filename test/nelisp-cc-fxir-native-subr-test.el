;;; nelisp-cc-fxir-native-subr-test.el --- guarded direct subr lowering -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A :call to a known subr with a directcall id (gethash, puthash, make-vector,
;; make-string, vector, list, concat, substring) stages the evaluated argument
;; words in the window, tests the live function cell (Subr header id byte =
;; directcall id + 17), and on success calls `nc_dsubr_call' (the runtime's
;; `nl_directcall_invoke' entry); otherwise the generic `nc_call' runs on the
;; SAME staged words.  The lowered dialect is evaluated against a fake heap.

;;; Code:

(require 'ert)
(require 'cl-lib)
(defvar nelisp-cc-fxir-native-windows)
(let ((nelisp-cc-fxir-native-windows t))
  (require 'nelisp-cc-fxir-native))
(require 'nelisp-cc-fxir-effects)
(defvar nelisp-cc-fxir-native--temps)
(defvar nelisp-cc-fxir-native--callees)
(defvar nelisp-cc-fxir-native--maxargc)
(defvar nelisp-cc-fxir-native--nbd)
(defvar nelisp-cc-fxir-native--ncatch)
(defvar nelisp-cc-fxir-native--uses-window)
(defvar nelisp-cc-fxir-native--inline-sites)
(defvar nelisp-cc-fxir-native--inline-budget)
(defvar nelisp-cc-fxir-native--inline-count)
(defvar nelisp-cc-fxir-native--direct-ids)
(defvar nelisp-nc--install-tokens)
(defconst nfns--root
  (file-name-directory (directory-file-name (file-name-directory load-file-name))))

(ert-deftest nfns-install-packing-roundtrips-medium-and-escaped-records ()
  "Use the shipped unpacker, including all real native installation rows."
  (let* ((nelisp-nc--install-tokens nelisp-cc-fxir-native--install-tokens)
         (nelisp-cc-fxir-native-windows nil)
         (medium (list 'packing-fixture 4096 1 '(identity)
                       (list :fn (cons :seq (make-list 64 '(:call 5 1 (:slot 0)))))
                       '(1 1 -1)))
         (small '(packing-small 4097 1 nil (:fn (:const 3)) (0 0 -1)))
         (escaped (copy-tree medium))
         unpack)
    (with-temp-buffer
      (insert-file-contents (expand-file-name "scripts/nelisp-fxir-native-install.el" nfns--root))
      (goto-char (point-min))
      (search-forward "(defun nelisp-nc--unpack-row-text ")
      (goto-char (match-beginning 0))
      (setq unpack (eval (cons 'lambda (cddr (read (current-buffer)))) t)))
    (setf (nth 3 escaped) '(packing~literal))
    (let ((plain (prin1-to-string (list (nth 3 medium) (nth 4 medium) (nth 5 medium)))))
      (should (<= 1024 (length plain)))
      (should (< (length plain) 3000)))
    (should (= (aref (nelisp-cc-fxir-native--install-row-text medium) 0) ?~))
    (should-not (= (aref (nelisp-cc-fxir-native--install-row-text small) 0) ?~))
    (should-not (= (aref (nelisp-cc-fxir-native--install-row-text escaped) 0) ?~))
    (dolist (row (append (list medium small escaped) (nelisp-cc-fxir-native-all-rows)))
      (let* ((text (nelisp-cc-fxir-native--install-row-text row))
             (decoded (if (= (aref text 0) ?~) (funcall unpack text) text)))
        (should (equal (car (read-from-string decoded))
                       (list (nth 3 row) (nth 4 row) (nth 5 row))))))))

(defconst nfns-cases
  ;; (NAME NODE CALLEES HEADER-ID)
  '((gethash (:call 1 2 (:slot 0) (:slot 1)) (gethash) 118)
    (gethash3 (:call 1 3 (:slot 0) (:slot 1) (:slot 2)) (gethash) 118)
    (puthash (:call 1 3 (:slot 0) (:slot 1) (:slot 2)) (puthash) 119)
    (make-vector (:call 1 2 (:slot 0) (:slot 1)) (make-vector) 130)
    (make-string (:call 1 2 (:slot 0) (:slot 1)) (make-string) 134)
    (vector (:call 1 2 (:slot 0) (:slot 1)) (vector) 129)
    (list (:call 1 2 (:slot 0) (:slot 1)) (list) 131)
    (concat (:call 1 2 (:slot 0) (:slot 1)) (concat) 132)
    (substring (:call 1 3 (:slot 0) (:slot 1) (:slot 2)) (substring) 133)
    (concat-nested (:call 1 2 (:call 2 1 (:slot 0)) (:slot 1)) (concat f) 132)))

(defun nfns--run (c &optional fixed)
  (let ((nelisp-cc-fxir-native--live-calls (not fixed))
        (nelisp-cc-fxir-native--temps nil)
        (nelisp-cc-fxir-native--callees (copy-sequence (nth 2 c)))
        (nelisp-cc-fxir-native--maxargc 0) (nelisp-cc-fxir-native--nbd 0)
        (nelisp-cc-fxir-native--ncatch 0) (nelisp-cc-fxir-native--uses-window nil)
        (nelisp-cc-fxir-native--inline-sites nil)
        (nelisp-cc-fxir-native--inline-budget 0)
        (nelisp-cc-fxir-native--inline-count 0)
        (nelisp-cc-fxir-native--direct-ids nil))
    (nelisp-cc-fxir-native--lower (nth 1 c))))

(defun nfns--find (form head)
  "All sub-forms of FORM whose car is HEAD."
  (let (acc)
    (cl-labels ((walk (x) (when (consp x)
                            (when (eq (car x) head) (push x acc))
                            (walk (car x)) (walk (cdr x)))))
      (walk form))
    (nreverse acc)))

(ert-deftest nfns-preparation-keeps-arguments-and-result-as-words ()
  (let* ((row '(fixture 901 2 nil (:body (:slot 0)) (0 1 1)))
         (ordinary (nelisp-cc-fxir-native--defun row))
         (prepared (let ((nelisp-cc-fxir-native--word-only t))
                     (nelisp-cc-fxir-native--defun row))))
    (dolist (legacy '(nc_list_words nc_nthcdr nl_abi_word_to_rc))
      (should (nfns--find ordinary legacy))
      (should-not (nfns--find prepared legacy)))
    (should (nfns--find prepared 'm5_fx_slot_list))
    (should (member '(ptr-write-u64 wout 0 l0)
                    (nfns--find prepared 'ptr-write-u64)))))

(ert-deftest nfns-lowering-shape ()
  (dolist (c nfns-cases)
    (let* ((low (nfns--run c)) (stmts (car low)) (all (list stmts (cdr low))))
      ;; Exactly one guarded direct call and one generic call, on the fallback edge.
      (should (= 1 (length (nfns--find all 'nc_dsubr_call))))
      (should (= 1 (length (nfns--find all 'nc_call))))
      (unless (eq (car c) 'concat-nested)
        (should-not (nfns--find all 'nc_call1)))
      (should-not (nfns--find all 'nc_call2))
      (should-not (nfns--find all 'nc_call3))
      ;; The guard compares the header id byte with directcall id + 17.
      (should (member `(= (logand (shr (ptr-read-u64 (- lgfn 6) 0) 8) 255) ,(nth 3 c))
                      (nfns--find all '=)))
      ;; Both calls sit in the arms of the same `if' whose test is the guard.
      (let ((ifs (cl-remove-if-not
                  (lambda (f) (and (nfns--find (nth 2 f) 'nc_dsubr_call)
                                   (nfns--find (nth 3 f) 'nc_call)))
                  (nfns--find all 'if))))
        (should (= 1 (length ifs))))
      (should (nelisp-cc-fxir-native--effects-consistent-p
               (nth 1 c) low (car (nth 2 c)))))))

(ert-deftest nfns-census ()
  (dolist (c nfns-cases)
    (let ((cen (nelisp-cc-fxir-native-call-census (nfns--run c))))
      ;; direct primitive entry + generic fallback; nested case adds its own nc_call1.
      (should (= (plist-get cen :call-outs) (if (eq (car c) 'concat-nested) 3 2)))
      (should (plist-get cen :guards)))))

(ert-deftest nfns-unsupported-argc-stays-generic ()
  ;; gethash with 1 argument is outside the lowered range: plain nc_call1.
  (let* ((c '(g (:call 1 1 (:slot 0)) (gethash) 118))
         (low (nfns--run c)))
    (should-not (nfns--find (list (car low)) 'nc_dsubr_call))
    (should (nfns--find (list (car low)) 'nc_call1))))

(ert-deftest nfns-effects-table ()
  (dolist (e nelisp-cc-fxir-effects-direct-subr-table)
    (should (integerp (plist-get (cdr e) :id)))
    (should (plist-get (cdr e) :may-signal)))
  (should (plist-get (cdr (assq 'gethash nelisp-cc-fxir-effects-direct-subr-table)) :may-call-lisp))
  ;; call-of stays the plain conservative :call class.
  (dolist (e nelisp-cc-fxir-effects-direct-subr-table)
    (should (equal (nelisp-cc-fxir-effects-call-of (car e)) (nelisp-cc-fxir-effects-of :call))))
  (should-not (nelisp-cc-fxir-effects-direct-subr 'gethash 1))
  (should (nelisp-cc-fxir-effects-direct-subr 'gethash 3)))

;; --- Evaluator -------------------------------------------------------------

(defvar nfns--mem nil)
(defvar nfns--evals nil)
(defvar nfns--direct nil)
(defvar nfns--generic nil)

(defun nfns--true (v) (and v (not (eql v 0))))
(defun nfns--xform (f)
  (cond ((not (consp f)) f)
        ((eq (car f) 'if)
         `(if (nfns--true ,(nfns--xform (nth 1 f))) ,(nfns--xform (nth 2 f))
            ,@(mapcar #'nfns--xform (nthcdr 3 f))))
        (t (cons (nfns--xform (car f)) (nfns--xform (cdr f))))))

(defun nfns--eval (case slots hdr &optional fixed policy)
  "Evaluate CASE with SLOTS; HDR is the Subr header word (nil: cell is 0).
Answers (VALUE DIRECT-ARGS GENERIC-ARGS)."
  (let* ((c (assq case nfns-cases))
         (low (nfns--run c fixed))
         (nfns--mem (make-hash-table))
         (nfns--direct nil) (nfns--generic nil)
         (binds (append (cl-loop for i from 0 for s in slots collect (list (intern (format "l%d" i)) s))
                        (cl-loop for i below 6 collect (list (intern (format "t%d" i)) 0))
                        '((st 0) (base 1000) (mem 5000) (env 0) (oslot 0) (nb 0)))))
    (puthash 112 (if (eq policy 'dynamic) 2097152 0) nfns--mem)
    (puthash 176 16000 nfns--mem)
    (puthash 16000 (if (eq policy 'depth) 32768 0) nfns--mem)
    (puthash 20008 (if (eq policy 'profile) 0 -1) nfns--mem)
    (puthash 1008 12006 nfns--mem) (puthash 12000 8 nfns--mem) (puthash 12008 13006 nfns--mem)
    (puthash 13000 4 nfns--mem) (puthash 13024 (if hdr 14006 0) nfns--mem)
    (when hdr (puthash 14000 hdr nfns--mem))
    (cl-flet ((args (n) (cl-loop for i below n collect (gethash (+ 5000 24 (* 8 i)) nfns--mem))))
      (cl-letf (((symbol-function 'nc_readonly_leaf_ok)
                 (eval (cons 'lambda
                             (cddr (cl-find 'nc_readonly_leaf_ok
                                            nelisp-cc-fxir-native--shared-source
                                            :key #'cadr))) t))
                ((symbol-function 'data-addr) (cons 'macro (lambda (_) 20000)))
                ((symbol-function 'ptr-read-u64) (lambda (a o) (gethash (+ a o) nfns--mem 0)))
                ((symbol-function 'heap-read-u64) (lambda (a o) (gethash (+ a o) nfns--mem 0)))
                ((symbol-function 'ptr-write-u64) (lambda (a o v) (puthash (+ a o) v nfns--mem)))
                ((symbol-function 'shr) (lambda (v n) (ash (logand v #xFFFFFFFFFFFFFFFF) (- n))))
                ((symbol-function 'seq) (cons 'macro (lambda (&rest b) (cons 'progn b))))
                ((symbol-function 'nc_call1) (lambda (&rest a) (puthash 5000 (+ 4 1) nfns--mem) 0))
                ((symbol-function 'nc_call2)
                 (lambda (_e _s _mem _out a b)
                   (push (list a b) nfns--generic)
                   (puthash 5000 222 nfns--mem) 0))
                ((symbol-function 'nc_call3)
                 (lambda (_e _s _mem _out a b c)
                   (push (list a b c) nfns--generic)
                   (puthash 5000 222 nfns--mem) 0))
                ((symbol-function 'nc_dsubr_call)
                 (lambda (_e _s _stk argc &rest _) (push (args argc) nfns--direct)
                   (puthash 5000 111 nfns--mem) 0))
                ((symbol-function 'nc_call)
                 (lambda (_e _s _stk argc &rest _) (push (args argc) nfns--generic)
                   (puthash 5000 222 nfns--mem) 0)))
        (let ((v (eval (nfns--xform `(let ,binds ,@(mapcar #'cdr (car low)) ,(cdr low))) nil)))
          (list v (reverse nfns--direct) (reverse nfns--generic)))))))

(ert-deftest nfns-guard-ok-direct ()
  (dolist (c nfns-cases)
    (unless (eq (car c) 'concat-nested)
      (let* ((n (nth 2 (nth 1 c)))
             (slots (cl-loop for i below n collect (+ 100 (* 4 i))))
             (r (nfns--eval (car c) slots (logior 20 (ash (nth 3 c) 8)))))
        (should (equal (car r) 111))
        (should (equal (nth 1 r) (list slots)))
        (should-not (nth 2 r))))))

(ert-deftest nfns-guard-invalidated-generic-same-args ()
  (dolist (hdr (list nil (logior 20 (ash 99 8)) (logior 4 (ash 118 8))))
    (dolist (c nfns-cases)
      (unless (eq (car c) 'concat-nested)
        (let* ((n (nth 2 (nth 1 c)))
               (slots (cl-loop for i below n collect (+ 100 (* 4 i))))
               (r (nfns--eval (car c) slots hdr)))
          (should (equal (car r) 222))
          (should-not (nth 1 r))
          (should (equal (nth 2 r) (list slots))))))))

(ert-deftest nfns-args-evaluated-once-in-order ()
  ;; The nested call (nc_call1) is a top-level statement before the staging, once.
  (let* ((low (nfns--run (assq 'concat-nested nfns-cases)))
         (calls (nfns--find (car low) 'nc_call1)))
    (should (= 1 (length calls)))
    (should (= 1 (length (nfns--find (car low) 'nc_dsubr_call))))
    ;; The nested call is the first statement; the window then receives its
    ;; held result (t0) before slot 1, each written exactly once.
    (should (eq (car (nth 3 (car (car low)))) 'nc_call1))
    (let ((writes (nfns--find (car low) 'ptr-write-u64)))
      (should (equal writes '((ptr-write-u64 (+ mem (* 3 8)) 0 t0)
                              (ptr-write-u64 (+ mem (* 4 8)) 0 l1)))))))

(provide 'nelisp-cc-fxir-native-subr-test)
;;; nelisp-cc-fxir-native-subr-test.el ends here

(ert-deftest nfns-read-lookups-preserve-guard-and-decline ()
  "A successful leaf needs no activation; declines reuse the same arguments."
  (let ((nfns-cases
         '((get (:call 1 2 (:slot 0) (:slot 1)) (get) 116)
           (gethash (:call 1 2 (:slot 0) (:slot 1)) (gethash) 118)
           (gethash3 (:call 1 3 (:slot 0) (:slot 1) (:slot 2)) (gethash) 118))))
    (dolist (case nfns-cases)
      (let* ((n (nth 2 (nth 1 case)))
             (slots (cl-loop for i below n collect (+ 100 (* 4 i))))
             (header (logior 20 (ash (nth 3 case) 8)))
             (helper (if (eq (car case) 'get)
                         'wf_bytecode_w_get_fast 'nl_directcall_hash_get_leaf_w))
             seen)
        (cl-letf (((symbol-function helper)
                   (lambda (&rest args) (push args seen) 3)))
          (let ((result (nfns--eval (car case) slots header t)))
            ;; Nil is an ordinary result, not a decline.
            (should (= (car result) 3))
            (should-not (nth 1 result))
            (should-not (nth 2 result))
            (should (equal seen (list (if (and (eq helper 'nl_directcall_hash_get_leaf_w)
                                               (= n 2))
                                          (append slots '(3)) slots)))))
          ;; Observers, dynamic evaluation and a full activation stack keep
          ;; the normal call boundary, even with a successful leaf available.
          (dolist (policy '(profile dynamic depth))
            (setq seen nil)
            (let ((result (nfns--eval (car case) slots header t policy)))
              (should (= (car result) 222))
              (should-not seen)
              (should (equal (nth 2 result) (list slots)))))
          ;; A changed function cell must bypass the leaf entirely.
          (setq seen nil)
          (let ((result (nfns--eval (car case) slots (logior 20 (ash 99 8)) t)))
            (should (= (car result) 222))
            (should-not seen)
            (should (equal (nth 2 result) (list slots)))))
        (cl-letf (((symbol-function helper) (lambda (&rest _) 0)))
          ;; An invalid symbol, stale index or custom hash test has no leaf
          ;; result. Signal/callback handling belongs to the ordinary call.
          (let ((result (nfns--eval (car case) slots header t)))
            (should (= (car result) 222))
            (should-not (nth 1 result))
            (should (equal (nth 2 result) (list slots)))))))))

(ert-deftest nfns-source-partition-retains-every-definition-once ()
  (let* ((nelisp-cc-fxir-native-windows nil)
         (nelisp-cc-fxir-native--wrapper-names nil)
         (source (nelisp-cc-fxir-native-source))
         (main (cdr (nelisp-cc-fxir-native-partition-source source nil)))
         (direct (cdr (nelisp-cc-fxir-native-partition-source source t)))
         (names (mapcar #'cadr (cdr source))))
    (should main) (should direct)
    (should (= (length names) (+ (length main) (length direct))))
    (should (equal (sort (copy-sequence names) #'string<)
                   (sort (mapcar #'cadr (append main direct)) #'string<)))
    (should-not (cl-intersection (mapcar #'cadr main) (mapcar #'cadr direct)))
    (dolist (form direct)
      (should (memq (cadr form) nelisp-cc-fxir-native--wrapper-names)))))

(ert-deftest nfns-manifest-uses-partitioned-source ()
  (require 'nelisp-standalone-build)
  (let* ((nelisp-cc-fxir-native-windows nil)
         (nelisp-cc-fxir-native--wrapper-names nil)
         (nelisp-cc-fxir-native--source (nelisp-cc-fxir-native-source))
         (collected nil))
    ;; Exercise the reader's actual feature-unit branch. Imports are
    ;; independent of selecting the definitions passed to the compiler.
    (cl-letf (((symbol-function 'nelisp-standalone--unit-inline-imports) (lambda (_) nil))
              ((symbol-function 'nelisp-standalone--cached-unit)
               (lambda (name source &rest _)
                 (push (cons name source) collected))))
      (dolist (name '("fxir-native.o" "fxir-native-direct.o"))
        (nelisp-standalone--unit-for (assoc name nelisp-standalone--manifest))))
    (dolist (pair collected)
      (should (equal (cdr pair)
                     (nelisp-cc-fxir-native-partition-source
                      nelisp-cc-fxir-native--source
                      (equal (car pair) "fxir-native-direct.o")))))))
