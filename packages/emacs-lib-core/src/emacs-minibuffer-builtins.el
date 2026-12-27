;;; emacs-minibuffer-builtins.el --- Unprefixed minibuffer.c builtin bridges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Track C (2026-05-03) — Layer 2.
;;
;; Bridges the Emacs C-core *unprefixed* minibuffer + completion
;; builtins (= `read-from-minibuffer', `read-string', `completing-read',
;; `yes-or-no-p', `y-or-n-p', `read-number', ...) to the existing
;; `emacs-minibuffer-*' prefixed implementation in `emacs-minibuffer.el',
;; mirroring the Phase 11.C'' / J / L1 / D bridge pattern.
;;
;; Why this exists: until Track C the unprefixed names were nil-stubs in
;; `emacs-stub-bulk.el', so standalone NeLisp callers like
;; `(read-string "Filename: ")' silently returned nil even though
;; `emacs-minibuffer.el' provides a full pluggable reader (=
;; `emacs-minibuffer-feed-input' lets tests / future command-loop
;; inject deterministic input).
;;
;; Function definitions use a host-aware install gate: host Emacs keeps
;; its C builtins, while standalone NeLisp overwrites any bootstrap
;; stubs with the real minibuffer substrate.  Variables are still gated
;; on `unless (boundp ...)' so host-owned special variables win.
;;
;; Bridgeable today (= covered by `emacs-minibuffer.el'):
;;
;;   - read-from-minibuffer / read-string / read-no-blanks-input
;;   - read-key / read-buffer / read-file-name / read-directory-name
;;   - read-passwd / read-number
;;   - y-or-n-p / yes-or-no-p
;;   - completing-read
;;   - minibufferp / active-minibuffer-window / minibuffer-window
;;   - minibuffer-prompt / minibuffer-contents
;;   - minibuffer-prompt-end / minibuffer-prompt-width
;;   - exit-minibuffer / abort-recursive-edit / minibuffer-message
;;
;; Plus history defvars: `minibuffer-history' / `command-history' /
;; `file-name-history' / `read-string-history' / `buffer-name-history' /
;; `regexp-history' / `extended-command-history'.

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- minibuffer reads go through the nemacs minibuffer.
;;; Code:

(require 'emacs-minibuffer)

;;;; --- core readers ----------------------------------------------------

(defun emacs-minibuffer-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed as an unprefixed bridge.
The NeLisp reader binds `emacs-version', so use its private stdout
primitive to distinguish standalone execution from host Emacs."
  (or (fboundp 'nelisp--write-stdout-bytes)
      (get symbol 'emacs-stub-bulk)
      (not (fboundp symbol))))

(when (emacs-minibuffer-builtins--install-function-p 'read-from-minibuffer)
  (defalias 'read-from-minibuffer #'emacs-minibuffer-read-from-minibuffer))

(when (emacs-minibuffer-builtins--install-function-p 'read-string)
  (defalias 'read-string #'emacs-minibuffer-read-string))

;;;; --- typed readers ---------------------------------------------------

(when (emacs-minibuffer-builtins--install-function-p 'read-buffer)
  (defalias 'read-buffer #'emacs-minibuffer-read-buffer))

(when (emacs-minibuffer-builtins--install-function-p 'read-command)
  (defalias 'read-command #'emacs-minibuffer-read-command))

;;;; --- confirmation ---------------------------------------------------

(when (emacs-minibuffer-builtins--install-function-p 'yes-or-no-p)
  (defalias 'yes-or-no-p #'emacs-minibuffer-yes-or-no-p))

;;;; --- completion -----------------------------------------------------

(when (emacs-minibuffer-builtins--install-function-p 'completing-read)
  (defalias 'completing-read #'emacs-minibuffer-completing-read))

(defun emacs-minibuffer-builtins--check-arity (name arguments minimum maximum)
  "Check the number of ARGUMENTS against NAME's primitive arity."
  (let ((count (length arguments)))
    (unless (and (>= count minimum) (<= count maximum))
      (signal 'wrong-number-of-arguments (list name count)))))

(defun emacs-minibuffer-builtins--completion-name (item)
  "Return ITEM's string or symbol key as a string, ignoring other keys."
  (let ((key (if (consp item) (car item) item)))
    (cond ((stringp key) key)
          ((symbolp key) (symbol-name key)))))

(defun emacs-minibuffer-builtins--completion-regexp-match-p (regexp name)
  "Match REGEXP against NAME as the completion primitive does."
  ;; GNU minibuf.c calls its regexp engine directly. Keep the internal
  ;; match independent of the public Lisp string-match-p binding.
  (if (fboundp 'nlre--string-match-p-entry)
      (nlre--string-match-p-entry regexp name)
    (string-match-p regexp name)))

(defun emacs-minibuffer-builtins--completion-match-p (string candidate)
  "Check CANDIDATE's prefix and the completion regular expressions."
  (let ((ignore-case (and (boundp 'completion-ignore-case)
                          completion-ignore-case)))
    (and (>= (length candidate) (length string))
         (eq t (compare-strings string 0 nil candidate 0 (length string)
                                ignore-case))
         (let ((patterns (and (boundp 'completion-regexp-list)
                              completion-regexp-list))
               (case-fold-search ignore-case)
               (accepted t))
           (while (and (consp patterns) accepted)
             (unless (emacs-minibuffer-builtins--completion-regexp-match-p
                      (car patterns) candidate)
               (setq accepted nil))
             (setq patterns (cdr patterns)))
           accepted))))

(defun emacs-minibuffer-builtins--obarray-regexps-p (string)
  (let ((case-fold-search completion-ignore-case)
        (patterns completion-regexp-list))
    (while (and (consp patterns)
                (emacs-minibuffer-builtins--completion-regexp-match-p
                 (car patterns) string))
      (setq patterns (cdr patterns)))
    (not (consp patterns))))

(defun emacs-minibuffer-builtins--obarray-regexp-plan (&optional plan)
  "Prepare the active regexp list, or check whether PLAN is still valid."
  (let ((fold (and completion-ignore-case t))
        (patterns completion-regexp-list))
    (when (and (consp patterns)
               (not (bound-and-true-p search-spaces-regexp))
               (not (bound-and-true-p nlre--cap-track))
               (or (not fold)
                   (and (fboundp 'nlre--current-translate-table)
                        (not (nlre--current-translate-table)))))
      (if plan
          (and (eq fold (aref plan 4)) (equal patterns (aref plan 3)))
        ;; A malformed or unsupported regexp must go through the normal
        ;; matcher, which evaluates it only after the prefix and earlier
        ;; regexps have matched.
        (condition-case nil
            (when (and (proper-list-p patterns) (cl-every #'stringp patterns))
              (let* ((snapshot (mapcar #'copy-sequence patterns))
                     (pattern (and (null (cdr snapshot)) (car snapshot))))
                (cond
                 ((and pattern (not fold) (nlre--sm-plain-p pattern 0))
                  (vector pattern nil nil snapshot fold))
                 ((bound-and-true-p nlre--nat-have)
                  (let ((programs
                         (mapcar (lambda (regexp)
                                   (if (nlre--sm-plain-p regexp 0)
                                       (cons regexp nil)
                                     (car (nlre--nat-program regexp fold nil))))
                                 snapshot)))
                    (when (memq nil programs) (setq programs nil))
                    (when programs
                      (vector pattern (vconcat programs)
                              (or nlre--nat-scratch
                                  (setq nlre--nat-scratch (make-string 3200000 0)))
                              snapshot fold)))))))
          (error nil))))))

(defun emacs-minibuffer-builtins--obarray-command-completions (string function)
  "Return command completions for STRING, or 1 if it needs character comparison."
  ;; The walker calls this closure only when it cannot inspect the function
  ;; cell directly. A Lisp callback can change the completion settings, so
  ;; tell the walker whether it can still use the direct path.
  (let ((request (vector nil t nelisp--command-implementation-specs
                         nelisp--commandp-keys)))
    (aset request 0
          (lambda (symbol)
            (let ((name (symbol-name symbol)))
              (prog1
                  (and (emacs-minibuffer-builtins--completion-match-p string name)
                       (funcall function symbol)
                       name)
                (aset request 1 (and (null completion-ignore-case)
                                     (null completion-regexp-list)))
                (aset request 2 nelisp--command-implementation-specs)
                (aset request 3 nelisp--commandp-keys)))))
    (nelisp--intern-table-symbols string t request)))

(defun emacs-minibuffer-builtins--obarray-completions (string collection predicate try)
  (let ((result (if (and (eq collection nelisp--initial-obarray)
                         (null predicate)
                         (null completion-ignore-case)
                         (null completion-regexp-list))
                    (nelisp--intern-table-symbols string (if try 1 t))
                  1)))
    (if (eq result 1)
        (emacs-minibuffer-builtins--obarray-completions-slow string collection predicate try)
      result)))

(defconst emacs-minibuffer-builtins--ascii-case-probe
  (apply #'unibyte-string (number-sequence 0 127)))

(defconst emacs-minibuffer-builtins--ascii-uppercase-probe
  (let ((probe (copy-sequence emacs-minibuffer-builtins--ascii-case-probe)))
    (let ((ch ?a))
      (while (<= ch ?z)
        (aset probe ch (- ch 32))
        (setq ch (1+ ch))))
    probe))

(defun emacs-minibuffer-builtins--update-obarray-filter (filter string)
  "Update FILTER from STRING and the active completion case settings."
  (let* ((prefix (let ((case-fold-search nil))
                   (unless (emacs-minibuffer-builtins--completion-regexp-match-p
                            "[^\000-\177]" string)
                     string)))
         ;; Fold only when the current upcase table agrees with the native
         ;; ASCII filter. Non-ASCII name bytes still go to compare-strings.
         (fold (and prefix completion-ignore-case
                    (fboundp 'nelisp--casify-fast)
                    (equal (nelisp--casify-fast
                            emacs-minibuffer-builtins--ascii-case-probe
                            1 (current-case-table))
                           emacs-minibuffer-builtins--ascii-uppercase-probe))))
    (aset filter 0 (and (or fold (not completion-ignore-case)) prefix))
    (aset filter 1 fold)
    filter))

(defun emacs-minibuffer-builtins--obarray-completions-slow (string collection predicate try)
  (let* ((length (length string))
         (initial (eq collection nelisp--initial-obarray))
         (filter (emacs-minibuffer-builtins--update-obarray-filter
                  (vector nil nil) string))
         ;; GNU calls Fcommandp directly when the predicate is this symbol.
         ;; Function objects and Lisp predicates use their ordinary dispatch.
         (direct-commandp (eq predicate 'commandp))
         (commandp-subr
          (when direct-commandp
            (let ((function (symbol-function 'commandp)))
              (and (subrp function)
                   (equal (subr-name function) "commandp")
                   function))))
         (commands (and initial (not try) (null completion-ignore-case)
                        (null completion-regexp-list) commandp-subr))
         (predicate (if direct-commandp
                        (or commandp-subr #'nelisp--commandp-reference)
                      predicate))
         (result
          (cond
           (commands
            (emacs-minibuffer-builtins--obarray-command-completions string commands))
           ((and initial (not try)
                 (or (and predicate (zerop length))
                     (and (null predicate) completion-regexp-list
                          (aref filter 0) (not (aref filter 1))
                          (not completion-ignore-case))))
            (nelisp--intern-table-symbols
             string 2 (vector predicate 'completion-regexp-list
                              'emacs-minibuffer-builtins--obarray-regexps-p
                              (and completion-regexp-list
                                   (emacs-minibuffer-builtins--obarray-regexp-plan))
                              'emacs-minibuffer-builtins--obarray-regexp-plan
                              (cond
                               (commandp-subr
                                (vector nelisp--command-implementation-specs
                                        nelisp--commandp-keys))
                               ((and (null completion-regexp-list)
                                     (byte-code-function-p predicate))
                                (let ((function (symbol-function 'commandp)))
                                  (when (and (subrp function)
                                             (equal (subr-name function) "commandp"))
                                    (vector 'commandp function
                                            'nelisp--command-implementation-specs
                                            'nelisp--commandp-keys)))))
                              (and (> length 0) string))))
           (t 1)))
         (stop (make-symbol "completion-stop"))
         matches best common multiple)
    (if (eq result 1)
        (progn
          (catch stop
            (nelisp--walk-obarray
             (lambda (symbol)
               (let ((name (symbol-name symbol)))
                 (when (and (or (zerop length)
                                (and initial (aref filter 0) (not (aref filter 1)))
                                (and (>= (length name) length)
                                     (eq t (compare-strings name 0 length string 0 nil
                                                            completion-ignore-case))))
                            (or (null completion-regexp-list)
                                (emacs-minibuffer-builtins--obarray-regexps-p name)))
                   (when (or (null predicate) (funcall predicate symbol))
                     (cond
                      ((not try) (push name matches))
                      ((null best) (setq best name common (length name)))
                      (t
                       (let* ((size (length name))
                              (limit (min common size))
                              (difference (compare-strings best 0 limit name 0 limit
                                                           completion-ignore-case))
                              (shared (if (eq difference t) limit (1- (abs difference)))))
                         (when (or (/= common size) (/= common shared)
                                   (and completion-ignore-case
                                        (not (eq t (compare-strings best 0 limit name 0 limit)))))
                           (setq multiple t))
                         (when (and completion-ignore-case
                                    (or (and (= shared size) (< shared (length best)))
                                        (and (eq (= shared size) (= shared (length best)))
                                             (eq t (compare-strings name 0 length string 0 nil))
                                             (not (eq t (compare-strings best 0 length string 0 nil))))))
                           (setq best name))
                         (setq common shared)
                         (when (and multiple (<= common length) (not completion-ignore-case))
                           (throw stop nil))))))
                   ;; A predicate can change the case settings or mutate STRING.
                   (when (and predicate (> length 0))
                     (emacs-minibuffer-builtins--update-obarray-filter
                      filter string)))))
             collection filter))
          (if try
              (and best (if (and (not multiple) (equal best string)) t
                          (substring best 0 common)))
            (nreverse matches)))
      result)))

(defun emacs-minibuffer-builtins--obarray-test (string collection predicate)
  (let* ((initial (eq collection nelisp--initial-obarray))
         (table (unless initial (emacs-symbol--obarray-table collection)))
         (exact (if initial
                    (if (string= string "nil") '(nil)
                      (let ((symbol (intern-soft string collection)))
                        (and symbol (list symbol))))
                  (let ((symbol (gethash string table)))
                    (and symbol (list symbol)))))
         (match (or exact
                    (when completion-ignore-case
                      (let ((stop (make-symbol "completion-exact")))
                        (catch stop
                          (nelisp--walk-obarray
                           (lambda (symbol)
                             (when (eq t (compare-strings string 0 nil (symbol-name symbol)
                                                            0 nil t))
                               (throw stop (list symbol))))
                           collection [nil])))))))
    (when (and match (emacs-minibuffer-builtins--obarray-regexps-p string))
      (if predicate (funcall predicate (car match)) t))))

;; Keep the primitive behind list completion independent of rebinding
;; the public compare-strings function, as it is in GNU minibuf.c.
(defalias 'emacs-minibuffer-builtins--compare-prefix-range
  (symbol-function 'compare-strings))

(defun emacs-minibuffer-builtins--list-prefix-p (prefix name limit)
  "Check LIMIT characters of PREFIX against NAME without folding case."
  (eq t (emacs-minibuffer-builtins--compare-prefix-range prefix 0 limit name 0 limit)))

(defun emacs-minibuffer-builtins--plain-list-completions (string collection predicate)
  "Collect the names completing STRING in the list COLLECTION, in reverse order."
  (let* ((n (length string))
         ;; ASCII characters compare identically across string representations.
         ;; A predicate can mutate STRING, so only cache the character when
         ;; the walk has no callback.
         (initial (and (null predicate) (= n 1)
                       (< (aref string 0) 128) (aref string 0)))
         (wide-initial
          (and (null predicate) (= n 1) (null initial)
               (let ((char (aref string 0)))
                 ;; Normalize a high unibyte character to its raw byte8
                 ;; equivalent. This also preserves comparison when both
                 ;; arguments are unibyte.
                 (if (multibyte-string-p string) char (+ char #x3fff00)))))
         matches)
    (while (consp collection)
      (let* ((item (car collection))
             (key (if (consp item) (car item) item))
             (name (cond ((stringp key) key)
                         ((symbolp key) (symbol-name key)))))
        ;; minibuf.c reads the next link before calling the predicate.
        (setq collection (cdr collection))
        (when (and name
                   (cond
                    ((or completion-ignore-case completion-regexp-list)
                     (emacs-minibuffer-builtins--completion-match-p string name))
                    ((= n 0) t)
                    (initial (and (> (length name) 0) (eq initial (aref name 0))))
                    (wide-initial
                     (and (> (length name) 0)
                          (let ((char (aref name 0)))
                            (and (>= char 128)
                                 (eq wide-initial
                                     (if (multibyte-string-p name) char
                                       (+ char #x3fff00)))))))
                    (t (emacs-minibuffer-builtins--list-prefix-p string name n)))
                   (or (null predicate) (funcall predicate item)))
          (setq matches (cons name matches)))))
    matches))

(defun emacs-minibuffer-builtins--hash-completions (string collection predicate)
  "Collect matching hash keys, passing keys and values to PREDICATE."
  (let (matches)
    (maphash
     (lambda (key value)
       (let ((name (cond ((stringp key) key)
                         ((symbolp key) (symbol-name key)))))
         (when (and name
                    (emacs-minibuffer-builtins--completion-match-p string name)
                    (or (null predicate) (funcall predicate key value)))
           (setq matches (cons name matches)))))
     collection)
    (nreverse matches)))

(defun emacs-minibuffer-builtins--completion-result (string matches)
  "Return GNU's common prefix or unique exact-match result for MATCHES."
  (cond
   ((null matches) nil)
   ((let ((rest matches) (exact t))
      (while (and rest exact)
        (unless (string= string (car rest)) (setq exact nil))
        (setq rest (cdr rest)))
      exact)
    t)
   (t
    (let* ((best (car matches))
           (common (length best))
           (ignore-case (and (boundp 'completion-ignore-case)
                            completion-ignore-case))
           (remaining (cdr matches)))
      (while remaining
        (let* ((candidate (car remaining))
               (limit (min common (length candidate)))
               (comparison (if (= limit 0) t
                             (compare-strings best 0 limit
                                              candidate 0 limit ignore-case))))
          ;; GNU minibuf.c uses the mismatch position from compare-strings
          ;; to find the shared prefix in one traversal.
          (setq common (if (eq comparison t) limit (1- (abs comparison))))
          ;; Prefer a candidate that is itself the common prefix, then
          ;; a spelling whose prefix agrees with the input's case.
          (when (and ignore-case
                     (or (and (= (length candidate) common)
                              (> (length best) common))
                         (and (or (> (length best) common)
                                  (= (length candidate) common))
                              (not (eq t (compare-strings
                                          string 0 nil best 0 (length string))))
                              (eq t (compare-strings
                                     string 0 nil candidate 0 (length string))))))
            (setq best candidate))
          (setq remaining (cdr remaining))))
      (substring best 0 common)))))

(defun emacs-minibuffer-builtins--try-plain-list (string collection predicate)
  "Find STRING's common completion in COLLECTION without collecting matches."
  (let ((prefix-size (length string)) best (common 0) multiple)
    (while (consp collection)
      (let* ((item (car collection))
             (key (if (consp item) (car item) item))
             (name (cond ((stringp key) key)
                         ((symbolp key) (symbol-name key)))))
        (setq collection (cdr collection))
        (when (and name
                   (if (or completion-ignore-case completion-regexp-list)
                       (emacs-minibuffer-builtins--completion-match-p string name)
                     (or (= prefix-size 0)
                         (emacs-minibuffer-builtins--list-prefix-p string name prefix-size)))
                   (or (null predicate) (funcall predicate item)))
          (let ((size (length name)))
            (if (null best)
                (setq best name common size)
              (let* ((fold completion-ignore-case)
                     (limit (min common size))
                     (shared 0))
                ;; The common case is a short, case-sensitive ASCII prefix.
                ;; Defer Unicode and case-table comparisons to compare-strings.
                (unless fold
                  (while (and (< shared limit)
                              (let ((a (aref best shared)) (b (aref name shared)))
                                (and (< a 128) (eq a b))))
                    (setq shared (1+ shared))))
                (when (and (< shared limit)
                           (or fold (>= (aref best shared) 128)
                               (>= (aref name shared) 128)))
                  (let ((comparison (compare-strings best shared limit
                                                     name shared limit fold)))
                    (setq shared (if (eq comparison t) limit
                                   (+ shared (1- (abs comparison)))))))
                (when (or (not (= common size)) (not (= common shared))
                          (and fold (not (eq t (compare-strings best 0 limit name 0 limit)))))
                  (setq multiple t))
                (when (and fold
                           (or (and (= shared size) (< shared (length best)))
                               (and (eq (= shared size) (= shared (length best)))
                                    (eq t (compare-strings name 0 prefix-size string 0 nil))
                                    (not (eq t (compare-strings best 0 prefix-size string 0 nil))))))
                  (setq best name))
                (setq common shared)
                (when (and multiple (= common prefix-size) (not fold))
                  (setq collection nil))))))))
    (when best
      (if (and (not multiple) (equal best string))
          t
        (substring best 0 common)))))

(defun emacs-minibuffer-builtins--test-list (string collection predicate)
  "Test the first exact name in COLLECTION, with the GNU predicate result."
  (let ((fold completion-ignore-case) item found)
    (while (and (consp collection) (not found))
      (setq item (car collection))
      (let ((name (emacs-minibuffer-builtins--completion-name item)))
        (setq found (and name (eq t (compare-strings string 0 nil name 0 nil fold)))))
      (setq collection (cdr collection)))
    (when (and found item
               (or (null completion-regexp-list)
                   (emacs-minibuffer-builtins--obarray-regexps-p string)))
      (if predicate (funcall predicate item) t))))

(when (emacs-minibuffer-builtins--install-function-p 'try-completion)
  (defun try-completion (&rest arguments)
    "Return the common prefix of completions of STRING in COLLECTION.
The optional PREDICATE receives original collection entries.  Function
collections receive STRING, PREDICATE and nil.  Case folding and regular
expression filtering follow the standard completion variables."
    (emacs-minibuffer-builtins--check-arity 'try-completion arguments 2 3)
    (let ((string (car arguments))
          (collection (cadr arguments))
          (predicate (car (cddr arguments))))
      (unless (stringp string)
        (signal 'wrong-type-argument (list 'stringp string)))
      (cond
       ((or (null collection)
            (and (consp collection) (not (functionp collection))))
        (emacs-minibuffer-builtins--try-plain-list string collection predicate))
       ((or (vectorp collection) (obarrayp collection))
        (emacs-minibuffer-builtins--obarray-completions string collection predicate t))
       ((hash-table-p collection)
        (emacs-minibuffer-builtins--completion-result
         string (emacs-minibuffer-builtins--hash-completions string collection predicate)))
       (t (funcall collection string predicate nil))))))

(when (emacs-minibuffer-builtins--install-function-p 'all-completions)
  (defun all-completions (&rest arguments)
    "Return all completions of STRING in COLLECTION.
The optional PREDICATE receives original list entries, obarray symbols,
or hash keys and values.  Function collections receive STRING, PREDICATE
and t.  Matching honors the standard completion variables."
    (emacs-minibuffer-builtins--check-arity 'all-completions arguments 2 3)
    (let ((string (car arguments))
          (collection (cadr arguments))
          (predicate (car (cddr arguments))))
      (unless (stringp string)
        (signal 'wrong-type-argument (list 'stringp string)))
      (cond
       ((or (null collection)
            (and (consp collection) (not (functionp collection))))
        (nreverse (emacs-minibuffer-builtins--plain-list-completions
                      string collection predicate)))
       ((or (vectorp collection) (obarrayp collection))
        (emacs-minibuffer-builtins--obarray-completions string collection predicate nil))
       ((hash-table-p collection)
        (emacs-minibuffer-builtins--hash-completions string collection predicate))
       (t (funcall collection string predicate t))))))

(when (emacs-minibuffer-builtins--install-function-p 'test-completion)
  (defun test-completion (string collection &optional predicate)
    "Return non-nil if STRING is an exact completion in COLLECTION."
    (unless (stringp string)
      (signal 'wrong-type-argument (list 'stringp string)))
    (cond
     ((or (obarrayp collection) (vectorp collection))
      (emacs-minibuffer-builtins--obarray-test string collection predicate))
     ((and (consp collection) (not (functionp collection)))
      (emacs-minibuffer-builtins--test-list string collection predicate))
     ((hash-table-p collection)
      (nelisp--test-completion-slow string collection predicate))
     (t (emacs-minibuffer-test-completion string collection predicate)))))

(defun complete-with-action (&rest arguments)
  "Perform completion according to ACTION."
  (unless (= (length arguments) 4)
    (signal 'wrong-number-of-arguments (list '(4 . 4) (length arguments))))
  (let ((action (nth 0 arguments))
        (collection (nth 1 arguments))
        (string (nth 2 arguments))
        (predicate (nth 3 arguments)))
    (cond
     ((functionp collection) (funcall collection string predicate action))
     ((eq (car-safe action) 'boundaries) nil)
     ((eq action 'metadata) nil)
     (t (funcall (cond ((null action) #'try-completion)
                       ((eq action t) #'all-completions)
                       (t #'test-completion))
                 string collection predicate)))))

(defun completion-table-dynamic (&rest arguments)
  "Use function FUN as a dynamic completion table."
  (unless (<= 1 (length arguments) 2)
    (signal 'wrong-number-of-arguments (list '(1 . 2) (length arguments))))
  (let ((fun (car arguments))
        (switch-buffer (cadr arguments)))
    (lambda (string predicate action)
      (if (or (eq (car-safe action) 'boundaries) (eq action 'metadata))
          nil
        (with-current-buffer
            (if (not switch-buffer) (current-buffer)
              (let ((window (minibuffer-selected-window)))
                (if (window-live-p window) (window-buffer window)
                  (current-buffer))))
          (complete-with-action action (funcall fun string) string predicate))))))

(defvar emacs-minibuffer-builtins--original-read-multiple-choice
  (and (fboundp 'read-multiple-choice)
       (symbol-function 'read-multiple-choice)))
(when (emacs-minibuffer-builtins--install-function-p 'read-multiple-choice)
  (defun read-multiple-choice (&rest arguments)
    "Ask user to select an entry from CHOICES, prompting with PROMPT."
    (unless (<= 2 (length arguments) 5)
      (signal 'wrong-number-of-arguments
              (list '(2 . 5) (length arguments))))
    (apply emacs-minibuffer-builtins--original-read-multiple-choice arguments)))

(defvar emacs-minibuffer-builtins--original-read-char-from-minibuffer
  (and (fboundp 'read-char-from-minibuffer)
       (symbol-function 'read-char-from-minibuffer)))
(when (emacs-minibuffer-builtins--install-function-p 'read-char-from-minibuffer)
  (defun read-char-from-minibuffer (&rest arguments)
    "Read a character from the minibuffer, prompting for it with PROMPT."
    (unless (<= 1 (length arguments) 3)
      (signal 'wrong-number-of-arguments
              (list '(1 . 3) (length arguments))))
    (apply emacs-minibuffer-builtins--original-read-char-from-minibuffer
           arguments)))

(defvar emacs-minibuffer-builtins--original-read-char-choice
  (and (fboundp 'read-char-choice)
       (symbol-function 'read-char-choice)))
(when (emacs-minibuffer-builtins--install-function-p 'read-char-choice)
  (defun read-char-choice (&rest arguments)
    "Read and return one of the characters in CHARS, prompting with PROMPT."
    (unless (<= 2 (length arguments) 3)
      (signal 'wrong-number-of-arguments
              (list '(2 . 3) (length arguments))))
    (apply emacs-minibuffer-builtins--original-read-char-choice arguments)))

(when (emacs-minibuffer-builtins--install-function-p 'completion-table-with-metadata)
  (defun completion-table-with-metadata (&rest arguments)
    "Return new completion TABLE with METADATA.\nMETADATA should be an alist of completion metadata.  See\n`completion-metadata'  for a list of supported metadata."
    (unless (= (length arguments) 2)
      (signal 'wrong-number-of-arguments
              (list '(2 . 2) (length arguments))))
    (let ((table (car arguments))
          (metadata (cadr arguments)))
      (lambda (string predicate action)
        (if (eq action 'metadata)
            (cons 'metadata metadata)
          (complete-with-action action table string predicate))))))

(when (emacs-minibuffer-builtins--install-function-p 'completion-table-subvert)
  (defun completion-table-subvert (&rest arguments)
    "Return a completion table with S1 replaced by S2."
    (if (= (length arguments) 3)
        (apply #'completion-table-subvert--impl arguments)
      (signal 'wrong-number-of-arguments
              (list '(3 . 3) (length arguments))))))

(defun completion-table-subvert--impl (table s1 s2)
  "Return a completion table from TABLE with S1 replaced by S2.
The result is a completion table which completes strings of the
form (concat S1 S) in the same way as TABLE completes strings of the
form (concat S2 S)."
  (lambda (string pred action)
    (let* ((str (if (string-prefix-p s1 string completion-ignore-case)
                    (concat s2 (substring string (length s1)))))
           (res (if str (complete-with-action action table str pred))))
      (when (or res (eq (car-safe action) 'boundaries))
        (cond
         ((eq (car-safe action) 'boundaries)
          (let ((beg (or (and (eq (car-safe res) 'boundaries) (cadr res)) 0)))
            `(boundaries
              ,(min (length string)
                    (max (length s1)
                         (+ beg (- (length s1) (length s2)))))
              . ,(and (eq (car-safe res) 'boundaries) (cddr res)))))
         ((stringp res)
          (if (string-prefix-p s2 res completion-ignore-case)
              (concat s1 (substring res (length s2)))))
         ((eq action t)
          (let ((bounds (completion-boundaries str table pred "")))
            (if (>= (car bounds) (length s2))
                res
              (let ((re (concat "\\`"
                                (regexp-quote (substring s2 (car bounds))))))
                (delq nil
                      (mapcar (lambda (c)
                                (if (string-match re c)
                                    (substring c (match-end 0))))
                              res))))))
         ;; E.g. action=nil and it's the only completion.
         (res))))))

;;;; --- minibuffer state / control --------------------------------------

(when (emacs-minibuffer-builtins--install-function-p 'minibufferp)
  ;; Alias the substrate so `indirect-function' identity holds; the substrate
  ;; takes (BUFFER LIVE) and host arity enforcement covers extra arguments.
  (defalias 'minibufferp #'emacs-minibuffer-minibufferp))

(when (emacs-minibuffer-builtins--install-function-p 'active-minibuffer-window)
  (defalias 'active-minibuffer-window #'emacs-minibuffer-active-minibuffer-window))

(when (emacs-minibuffer-builtins--install-function-p 'minibuffer-window)
  (defun minibuffer-window (&optional frame)
    "Return the minibuffer window belonging to FRAME."
    (emacs-cc-census-display-b34window01--minibuffer-window frame)))

(when (emacs-minibuffer-builtins--install-function-p 'minibuffer-depth)
  (defalias 'minibuffer-depth #'emacs-minibuffer-minibuffer-depth))

(when (emacs-minibuffer-builtins--install-function-p 'minibuffer-prompt)
  (defalias 'minibuffer-prompt #'emacs-minibuffer-minibuffer-prompt))

(when (emacs-minibuffer-builtins--install-function-p 'minibuffer-contents)
  (defun minibuffer-contents (&rest arguments)
    "Return the accessible contents of the current buffer after its prompt.
In an ordinary buffer return its entire accessible contents, retaining
text properties."
    (emacs-minibuffer-builtins--check-arity 'minibuffer-contents arguments 0 0)
    (buffer-substring (minibuffer-prompt-end) (point-max))))

(when (emacs-minibuffer-builtins--install-function-p 'minibuffer-prompt-width)
  (defun minibuffer-prompt-width (&rest arguments)
    "Return the display width of the minibuffer prompt.
Return 0 if current buffer is not a minibuffer."
    (unless (= (length arguments) 0)
      (signal 'wrong-number-of-arguments
              (list '(0 . 0) (length arguments))))
    (1- (minibuffer-prompt-end))))

(when (emacs-minibuffer-builtins--install-function-p 'minibuffer-prompt-end)
  (defun minibuffer-prompt-end (&rest arguments)
    "Return the end of the current minibuffer's prompt field.
Return `point-min' in an ordinary buffer or when no prompt field exists."
    (emacs-minibuffer-builtins--check-arity 'minibuffer-prompt-end arguments 0 0)
    (let ((start (point-min)))
      (if (minibufferp)
          (or (next-single-property-change start 'field)
              (if (get-text-property start 'field) (point-max) start))
        start))))

(when (emacs-minibuffer-builtins--install-function-p 'abort-recursive-edit)
  (defalias 'abort-recursive-edit (symbol-function 'emacs-minibuffer-abort-recursive-edit)))

;;;; --- history defvars ------------------------------------------------

;; Most callers expect these defvars to exist as the HIST symbol they
;; pass to read-from-minibuffer.  Pre-defining them prevents void-variable
;; under standalone NeLisp.

(unless (boundp 'minibuffer-history)
  (defvar minibuffer-history nil
    "Track C bridge: alias for `emacs-minibuffer-history'."))

(unless (boundp 'command-history)
  (defvar command-history nil
    "Track C bridge: list of commands previously executed."))

(unless (boundp 'file-name-history)
  (defvar file-name-history nil
    "Track C bridge: history list for file-name reads."))

(unless (boundp 'read-string-history)
  (defvar read-string-history nil
    "Track C bridge: default history list for `read-string'."))

(unless (boundp 'buffer-name-history)
  (defvar buffer-name-history nil
    "Track C bridge: history list for `read-buffer'."))

(unless (boundp 'regexp-history)
  (defvar regexp-history nil
    "Track C bridge: history list for regexp prompts."))

(unless (boundp 'extended-command-history)
  (defvar extended-command-history nil
    "Track C bridge: history list for `M-x' / `execute-extended-command'."))

;;;; --- completion compatibility defvars --------------------------------

;; Upstream `minibuffer.el' / `crm.el' assume these specials exist even when
;; the current runtime does not implement visible *Completions* navigation.
;; Keep the default behavior disabled, but make the symbols available so
;; vendor callers such as Magit can execute their real source unchanged.

(unless (boundp 'minibuffer-completion-predicate)
  (defvar minibuffer-completion-predicate nil
    "Predicate for the active minibuffer completion session."))

(unless (boundp 'completion-list-insert-choice-function)
  (defvar completion-list-insert-choice-function nil
    "Function used to insert the selected completion choice."))

(provide 'emacs-minibuffer-builtins)

;;; emacs-minibuffer-builtins.el ends here
