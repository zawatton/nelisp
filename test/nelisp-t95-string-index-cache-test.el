;;; nelisp-t95-string-index-cache-test.el --- T95 cursor safety -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)

(let* ((test-file (or load-file-name buffer-file-name))
       (root (file-name-directory
              (directory-file-name (file-name-directory test-file)))))
  (add-to-list 'load-path (expand-file-name "scripts" root))
  (add-to-list 'load-path (expand-file-name "lisp" root))
  (add-to-list 'load-path (expand-file-name "src" root)))

(require 'nelisp-standalone-build)

(defun nelisp-t95-test--defun (name forms)
  (cl-find-if (lambda (form)
                (and (consp form) (eq (car form) 'defun)
                     (eq (cadr form) name)))
              (if (eq (car-safe forms) 'seq) (cdr forms) forms)))

(defun nelisp-t95-test--member (needle tree)
  (cond
   ((equal needle tree) t)
   ((consp tree)
    (or (nelisp-t95-test--member needle (car tree))
        (nelisp-t95-test--member needle (cdr tree))))))

;; 41a1fa63c moved both bounds into the two entry points over one shared
;; cursor walk, so run the production definitions against an oracle.
(defun nelisp-t95-test--host (form)
  "FORM of production source as host Lisp: integers are true unless 0."
  (cond
   ((atom form) form)
   ((memq (car form) '(if while))
    `(,(car form) (not (memq ,(nelisp-t95-test--host (cadr form)) '(nil 0)))
      ,@(mapcar #'nelisp-t95-test--host (cddr form))))
   (t (cons (if (eq (car form) 'seq) 'progn
              (nelisp-t95-test--host (car form)))
            (mapcar #'nelisp-t95-test--host (cdr form))))))

(defun nelisp-t95-test--call-with-string (string body)
  "Call BODY with the production offset functions installed for STRING.
BODY receives a vector of the byte offset of every character boundary
and a function which forgets the shared cursor."
  (let* ((bytes (encode-coding-string string 'utf-8-unix))
         (offsets (let ((at 0))
                    (vconcat
                     (list 0)
                     (mapcar (lambda (c)
                               (setq at (+ at (string-bytes (string c)))))
                             string))))
         (cursor -1)
         (names '(nl_u8_clen_at nl_u8_walk_back nl_u8_cidx_byte_bounded_incl
                  nl_str_aref_commit nl_str_cached_byte_off
                  nl_str_aref_byte_off nl_str_sub_byte_off))
         (saved (mapcar (lambda (n) (cons n (and (fboundp n) (symbol-function n))))
                        names)))
    (cl-letf (((symbol-function 'nl_bi_strptr) (lambda (_) 0))
              ((symbol-function 'nl_str_charlen_c) (lambda (_) (length string)))
              ((symbol-function 'heap-read-u8) (lambda (_ i) (aref bytes i)))
              ((symbol-function 'nl_aref_cache_lookup) (lambda (_ _) cursor))
              ((symbol-function 'nl_aref_cache_store)
               (lambda (_ _ packed) (setq cursor packed)))
              ;; The long-jump index has its own rows; it is only ever
              ;; asked for a boundary inside the string.
              ((symbol-function 'nl_str_checkpoint_offset)
               (lambda (_ _ _ target)
                 (should (<= 0 target (length string)))
                 (aref offsets target))))
      (unwind-protect
          (progn
            (dolist (n names)
              (let ((form (nelisp-t95-test--defun
                           n nelisp-standalone--applyfn-m5-helpers)))
                (should form)
                (fset n (eval `(lambda ,(nth 2 form)
                                 ,@(mapcar #'nelisp-t95-test--host
                                           (nthcdr 3 form)))
                              t))))
            (funcall body offsets (length bytes) (lambda () (setq cursor -1))))
        (dolist (s saved)
          (if (cdr s) (fset (car s) (cdr s)) (fmakunbound (car s))))))))

(ert-deftest nelisp-t95-string-index-cache-separates-element-and-endpoint-bounds ()
  (dolist (string (list "a" "a\u00e9\u20ac\U0001F600b"
                        (apply #'concat (make-list 130 "a\u00e9\u20ac\U0001F600b"))))
    (nelisp-t95-test--call-with-string
     string
     (lambda (offsets nb forget)
       (let* ((chars (length string))
              (places (delete-dups
                       (cl-remove-if-not
                        (lambda (x) (<= -1 x (1+ chars)))
                        (list -1 0 1 2 (/ chars 2) 255 256 257
                              (- chars 257) (- chars 2) (1- chars)
                              chars (1+ chars))))))
         ;; WARM is the index the cursor was left at, or nil for none.
         (dolist (warm (cons nil (cl-remove-if-not
                                  (lambda (x) (<= 0 x chars)) places)))
           (dolist (target places)
             (dolist (case `((nl_str_aref_byte_off . ,(1- chars))
                             (nl_str_sub_byte_off . ,chars)))
               (funcall forget)
               (when warm (nl_str_sub_byte_off 0 nb warm))
               (should (equal (list case warm target
                                    (funcall (car case) 0 nb target))
                              (list case warm target
                                    (if (<= 0 target (cdr case))
                                        (aref offsets target)
                                      -1))))))))))))

(ert-deftest nelisp-t95-string-index-cache-bypasses-shared-rows-in-parallel ()
  (dolist (name '(nl_aref_cache_lookup nl_aref_cache_store))
    (let ((form (nelisp-t95-test--defun
                 name nelisp-standalone--applyfn-m5-helpers)))
      (should form)
      (should
       (nelisp-t95-test--member
        '(heap-read-u64 (data-addr nl_thread_parallel_ctx) 16)
        form)))))

(ert-deftest nelisp-t95-string-index-cache-bypasses-unpackable-byte-offsets ()
  "Neither side of the shared row may pack offsets from a >2GiB string."
  (dolist (name '(nl_aref_cache_lookup nl_aref_cache_store))
    (let ((form (nelisp-t95-test--defun
                 name nelisp-standalone--applyfn-m5-helpers)))
      (should form)
      (should (nelisp-t95-test--member '(> nb 2147483647) form)))))

(ert-deftest nelisp-t95-string-index-cache-clears-at-every-reuse-boundary ()
  ;; The preparation wrapper delegates only after a complete start index exists.
  (should (nelisp-t95-test--member
           '(nl_gc_collect_recorded_mark_sweep_body mode)
           (nelisp-t95-test--defun 'nl_gc_collect_recorded_mark_sweep
                                   nelisp-standalone--gc-source)))
  (dolist (spec `((nl_gc_collect_recorded_mark_sweep_body
                   ,nelisp-standalone--gc-source)
                  (nl_gc_collect_parked_mark_sweep
                   ,nelisp-standalone--gc-source)
                  (nl_gc_collect ,nelisp-standalone--gc-source)
                  (nl_boundary_reclaim
                   ,nelisp-standalone--reader-boundary-source)))
    (let ((form (nelisp-t95-test--defun (car spec) (cadr spec))))
      (should form)
      (should (nelisp-t95-test--member '(nl_aref_cache_clear) form)))))

(provide 'nelisp-t95-string-index-cache-test)

;;; nelisp-t95-string-index-cache-test.el ends here
