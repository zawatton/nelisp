;;; nelisp-subr-object-test.el --- Immutable Subr object in the function cell -*- lexical-binding: t; -*-

;; w2subr.  A directcall primitive's function cell holds a Subr object (header
;; kind 20, packed descriptor in header bits 8-32, the legacy (builtin NAME) list
;; in its one child slot).  `nl_directcall_id' recognises it with a header
;; compare and a descriptor load; every other reader gets the legacy list.

(require 'nelisp-test-lowered-source)
(require 'nelisp-directcall-test)

(defun w2s--src ()
  (with-temp-buffer
    (insert-file-contents (locate-library "nelisp-standalone-build.el"))
    (buffer-string)))

(defun w2s--count (re text)
  (let ((n 0) (pos 0))
    (while (string-match re text pos) (setq n (1+ n) pos (match-end 0)))
    n))

(defun w2s--spec (name)
  (or (assoc name nelisp-standalone--directcall-specs)
      (assoc name nelisp-standalone--eval-prims)))

(defun w2s--has (x form)
  (or (equal x form) (and (consp form) (or (w2s--has x (car form)) (w2s--has x (cdr form))))))

(ert-deftest w2s-descriptor-packs-id-arity-and-watcher-flag ()
  (let ((car-d (nelisp-standalone--subr-desc "car"))
        (list-d (nelisp-standalone--subr-desc "list")))
    (should (= (logand car-d 255) (+ 1 17)))
    (should (= (logand (ash car-d -8) 255) 1))
    (should (= (logand (ash car-d -16) 255) 1))
    (should (= (logand (ash car-d -24) 1) 1))         ; watcher-safe
    (should (= (logand list-d 255) (+ 114 17)))
    (should (= (logand (ash list-d -16) 255) 127))    ; many
    (should (= (logand (ash list-d -24) 1) 0))        ; not marked
    ;; interp2: bits 25-54 hold the interpreter's descriptor.  A primitive of the
    ;; interpreter table with no directcall id has 0 in bits 0-7 (no id), and a
    ;; name in neither table has no descriptor at all.
    (should (= (logand (nelisp-standalone--subr-desc "=") 255) 0))
    (should (> (ash (nelisp-standalone--subr-desc "=") -25) 0))
    (should-not (nelisp-standalone--subr-desc "no-such-builtin"))
    ;; subr1: a builtin with neither part still carries min/max (bits 8-23).
    (let ((d (nelisp-standalone--subr-desc "integerp")))
      (should (= (logand d 255) 0))
      (should (= (logand (ash d -8) 255) 1))
      (should (= (logand (ash d -16) 255) 1)))))

(ert-deftest w2s-interp-descriptor-round-trips-the-subr-table ()
  ;; The header's packed copy of `nl_subr_desc' undoes to the table's own value:
  ;; (logior (logand P 63) (shl (shr P 6) 8)).
  (dolist (spec nelisp-standalone--eval-prims)
    (let* ((name (car spec))
           (d (nelisp-standalone--subr-desc name)))
      (when d
        (let* ((p (ash d -25))
               (full (logior (logand p 63) (ash (ash p -6) 8))))
          (should (= (logand full 255) (nth 1 spec)))                    ; primitive id
          (should (= (logand (ash full -8) 15) (nth 2 spec)))            ; primitive min
          (should (= (logand (ash full -12) 15) (nth 3 spec)))))))       ; primitive max
  (should (< (ash (nelisp-standalone--subr-desc "<") -25) (ash 1 30))))

(ert-deftest w2s-id-of-a-subr-object-is-a-header-compare-and-one-load ()
  (ndc--with-definitions
   (lambda (_)
     (let ((mem (make-hash-table :test #'eql)) (loads 0) (names 0))
       (puthash 40000 (+ 20 (ash (nelisp-standalone--subr-desc "car") 8)) mem)
       (puthash 41000 (+ 20 (ash (nelisp-standalone--subr-desc "list") 8)) mem)
       (puthash 42000 (+ 21 (ash (nelisp-standalone--subr-desc "car") 8)) mem)
       (cl-letf (((symbol-function 'ptr-read-u64)
                  (lambda (p i) (cl-incf loads) (gethash (+ p i) mem)))
                 ((symbol-function 'nl_sym_sid) (lambda (&rest _) (cl-incf names) 0))
                 ((symbol-function 'sexp-name-eq) (lambda (&rest _) (cl-incf names) 1)))
         ;; car: id 1, exactly one argument; the symbol spelling is irrelevant.
         (setq loads 0)
         (should (= (nl_directcall_id 40006 12345 1) 1))
         (should (= loads 1))
         (should (= names 0))
         (should (= (nl_directcall_id 40006 12345 0) 0))
         (should (= (nl_directcall_id 40006 12345 2) 0))
         ;; list: any count up to the 255 cap.
         (should (= (nl_directcall_id 41006 1 0) 114))
         (should (= (nl_directcall_id 41006 1 255) 114))
         (should (= (nl_directcall_id 41006 1 256) 0))
         ;; The token table preserves both negative and regexp IDs.
         (dolist (entry '(("length" 1 -16) ("nelisp--string-match-p-words" 2 390)
                          ("nelisp--re-search-backward-words" 1 395)))
           (let ((desc (nelisp-standalone--subr-desc (nth 0 entry))))
             (puthash 43000 (+ 20 (ash desc 8)) mem)
             (should (= (nl_directcall_id 43006 1 (nth 1 entry)) (nth 2 entry)))))
         ;; another object kind declines.
         (should (= (nl_directcall_id 42006 1 1) 0))
         ;; the descriptor is never read for a negative count.
         (should (= (nl_directcall_id 40006 1 -1) 0)))))))

(defun w2s--subforms (head form)
  "Return every subform of FORM whose car is HEAD."
  (when (consp form)
    (if (eq (car form) head)
        (list form)
      (append (w2s--subforms head (car form)) (w2s--subforms head (cdr form))))))

(defun w2s--words-into (buf form)
  "Return the words FORM writes into the name buffer BUF, in order."
  (mapcar (lambda (w) (nth 3 w))
          (cl-remove-if-not (lambda (w) (eq (nth 1 w) buf))
                            (w2s--subforms 'ptr-write-u64 form))))

(ert-deftest w2s-installer-wraps-exactly-the-directcall-primitives ()
  (let* ((forms (nelisp-standalone--reader-install-builtins-forms))
         (subr (cl-remove-if-not (lambda (f) (ndc--contains 'nl_install_subr f)) forms))
         ;; Private names whose Subr carries the public name in its list.
         (renamed (cl-remove-if-not (lambda (f) (ndc--contains 'nl_install_subr_as f)) forms))
         (one (cl-remove-if-not (lambda (f) (ndc--contains 'nl_install_one f)) forms)))
    (should (= (+ (length subr) (length renamed) (length one)) (length forms)))
    (should (>= (length subr) 21))
    ;; subr1: every builtin with arity metadata (all reader builtins) gets one.
    (should (null one))
    (dolist (f subr)
      ;; The form's name (every name word) carries that name's descriptor.
      (should (cl-some (lambda (sp)
                         (and (cl-every (lambda (w) (w2s--has w f))
                                        (nelisp-standalone--name-words (car sp)))
                              (w2s--has (nelisp-standalone--subr-desc (car sp)) f)))
                       (nelisp-standalone--builtin-arities)))
      (should-not (ndc--contains 'nl_install_one f))
      ;; A private name never goes through the plain installer.
      (dolist (pair nelisp-standalone--subr-public-names)
        (should-not (equal (w2s--words-into 'b f)
                           (nelisp-standalone--name-words (car pair))))))
    ;; The renaming installer serves each listed pair once and nothing else.
    (should (= (length renamed) (length nelisp-standalone--subr-public-names)))
    (dolist (pair nelisp-standalone--subr-public-names)
      (let* ((private (car pair))
             (public (cdr pair))
             (mine (cl-remove-if-not
                    (lambda (f) (equal (w2s--words-into 'b f)
                                       (nelisp-standalone--name-words private)))
                    renamed)))
        (should (= (length mine) 1))
        (let* ((calls (w2s--subforms 'nl_install_subr_as (car mine)))
               (call (car calls)))
          (should (= (length calls) 1))
          ;; (nl_install_subr_as LIST LIST-LEN GLOBALS UNBOUND NAME NAME-LEN SYM DESC ARGV)
          (should (equal (w2s--words-into 'p (nth 1 call))
                         (nelisp-standalone--name-words public)))
          (should (= (nth 2 call) (string-bytes public)))
          (should (eq (nth 5 call) 'b))
          (should (= (nth 6 call) (string-bytes private)))
          ;; The descriptor is that of the installed (private) implementation.
          (should (nelisp-standalone--subr-desc private))
          (should (equal (nth 8 call) (nelisp-standalone--subr-desc private))))))
    (should (ndc--find 'nl_install_subr (nelisp-standalone--directcall-defuns)))
    (should (ndc--find 'nl_install_subr_as (nelisp-standalone--directcall-defuns)))
    (should (ndc--find 'nelisp_env_lookup_function_raw_w (nelisp-standalone--directcall-defuns)))))

(ert-deftest w2s-walkers-trace-the-subr-child-like-a-cell ()
  ;; Mark, image mark, compaction rewrite and the image dump each give kind 20
  ;; the one-slot cell layout, so the wrapped list survives and is relocated.
  (let ((src (w2s--src)))
    ;; 02a1dccef: closures (kind 23) share the same one-slot layout, so the
    ;; walkers' test became (or (= kind 11) (= kind 20) (= kind 23)).
    (should (>= (w2s--count "(or (= kind 11) (= kind 20) (= kind 23))" src) 3))
    (should (>= (w2s--count "(or (= tag 11) (= tag 20) (= tag 23))" src) 1))
    (should (string-match-p "(if (= kind 11) 0 (if (= kind 20) 0 1))" src))))

(ert-deftest w2s-bytecode-call-and-walkers-resolve-the-raw-cell ()
  (let ((f (ndc--find 'wf_bytecode_call nelisp-standalone--applyfn-bytecode-helpers)))
    (should f)
    (should (ndc--contains 'nelisp_env_lookup_function_raw_w f))
    (should-not (ndc--contains 'nelisp_env_lookup_function_w f)))
  (let ((forms (nelisp-standalone--directcall-defuns)))
    ;; The WORD entries delegate to the status bodies, which do the lookup.
    (dolist (pair '((nl_directcall_list_words . nl_directcall_list_words_s)
                    (nl_directcall_apply_words . nl_directcall_apply_words_s)))
      (let ((entry (ndc--find (car pair) forms))
            (f (ndc--find (cdr pair) forms)))
        (should entry)
        (should (ndc--contains (cdr pair) entry))
        (should f)
        (should (ndc--contains 'nelisp_env_lookup_function_raw_s f))
        (dolist (def (list entry f))
          (should-not (ndc--contains 'nelisp_env_lookup_function_w def))
          (should-not (ndc--contains 'nelisp_env_lookup_function_s def)))))))

(ert-deftest w2s-other-readers-get-the-legacy-list ()
  ;; The public lookups answer through the one legacy-form.
  (require 'nelisp-cc-env-lookup-function)
  (let ((legacy (nelisp-cc-env-lookup-function--legacy-form 'w)))
    (dolist (name '(nelisp_env_lookup_function_s
                    nelisp_env_lookup_function_w
                    nelisp_env_lookup_function))
      (should (w2s--has legacy
                        (ndc--find name (cdr nelisp-cc-env-lookup-function--source))))))
  ;; Run that form and the site cache's reader on a Subr object and on a cons.
  (require 'nelisp-cc-fx-call-primitives)
  (let ((mem (make-hash-table :test #'eql))
        (public (eval (ndc--host
                       `(lambda (w) ,(nelisp-cc-env-lookup-function--legacy-form 'w)))
                      t))
        (cached (eval (ndc--host
                       (cons 'lambda
                             (cddr (ndc--find 'm5_fx_cached_function
                                              (cdr nelisp-cc-fx-call-primitives--source)))))
                      t))
        (cell nil))
    (puthash 5000 (+ 20 (ash 7 8)) mem)    ; header of the Subr object 5006
    (puthash 5008 7002 mem)                ; its legacy list
    (cl-letf (((symbol-function 'ptr-read-u8)
               (lambda (p i) (logand (gethash (+ p i) mem 0) 255)))
              ((symbol-function 'ptr-read-u64) (lambda (p i) (gethash (+ p i) mem)))
              ((symbol-function 'nelisp_mirror_lookup_entry_owned) (lambda (&rest _) 100))
              ((symbol-function 'nl_record_slot_word) (lambda (&rest _) cell))
              ((symbol-function 'm5_fx_word_cons_p) (lambda (&rest _) 1)))
      (should (= (funcall public 5006) 7002))
      (should (= (funcall public 7002) 7002))
      (setq cell 5006)
      (should (= (funcall cached 8 0) 7002))
      (setq cell 7002)
      (should (= (funcall cached 8 0) 7002)))))

(ert-deftest w2s-windows-forms-still-carry-no-data-blob ()
  ;; linux-aarch64 reads the blob like x86-64 since the arm64 lane (631b2941f).
  (dolist (target '(windows-x86_64 macos-aarch64))
    (let* ((nelisp-standalone--target target)
           (forms (nelisp-standalone--directcall-defuns)))
      (should-not (cl-find-if (lambda (f) (eq (car f) 'data-blob)) forms))
      (should-not (ndc--contains 'data-addr (ndc--find 'nl_directcall_id forms)))
      (should (ndc--find 'nl_install_subr forms)))))


(ert-deftest w2s-interpreter-symbol-call-reads-the-wrapped-list ()
  ;; The interpreter's fast path reads the cell itself; a Subr must not send it
  ;; down the generic lookup (r5-sum-base-toplevel regression).
  (let ((src (w2s--src)))
    ;; interp2: the header is read once; the list is its second word and the
    ;; interpreter's descriptor its bits 33-62.
    (should (string-match-p "(subr (= (logand hdr 63) 20))" src))
    (should (string-match-p "(w (if subr (ptr-read-u64 (vw-addr vectorlike c) 8) c))" src))
    (should (string-match-p "(dsc (if subr (shr hdr 33) 0))" src))
    (should (string-match-p "(nl_eic_subr_call_w w dsc tail_ptr env head_ptr)" src))))

(provide 'nelisp-subr-object-test)
