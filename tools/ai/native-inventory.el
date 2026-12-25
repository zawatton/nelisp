;;; native-inventory.el --- Static handwritten dialect census -*- lexical-binding: t; -*-
;; Recipe (from any directory, no build and no source evaluation):
;; ulimit -v 8388608
;; taskset -c CPU emacs -Q --batch -l tools/ai/native-inventory.el -f nk-inventory-main
;; Add --check after -f nk-inventory-main to compare without writing.
;; CPU must be an idle CPU allowed by the lane owner.
(require 'cl-lib)
(require 'lisp-mode)
(require 'subr-x)

(defconst nk-inventory-root
  (expand-file-name "../.." (file-name-directory (or load-file-name buffer-file-name))))
(defconst nk-inventory-prefix "\\(?:m5\\|nl\\|wf\\|bf\\|nc\\|nk\\)_[[:alnum:]_]+")
(defvar nk-inventory-outside nil)
(defvar nk-inventory-templates nil)

(defun nk-inventory-class (name)
  "Return (classification module reason), conservatively by name family.
These are discovery candidates, not approval to expose a stable ABI."
  (cond
   ((string-match-p "\\(?:tty_\\|frame_scratch\\|logic_write\\|obarray_\\|sxh_\\)" name)
    '("subsystem-specific" "runtime-other" "owner-specific state or table protocol"))
   ((string-match-p "\\`m5_rx_" name) '("subsystem-specific" "regexp" "regexp lane owns contract"))
   ((string-match-p "\\(?:gc_\\|sweep_\\|dump_\\|boot_\\|mark_\\|freelist_\\|arena_\\|chunk_\\|alloc_check\\|alloc_diag\\)" name)
    '("subsystem-specific" "gc-image" "collector/image state"))
   ((string-match-p "\\(?:prin\\|print\\|format\\)" name) '("subsystem-specific" "printer" "rendering policy"))
   ((string-match-p "\\(?:fx_\\|bytecode_\\|eic_\\|eval_\\|jit_\\|\\`nc_\\)" name)
    '("subsystem-specific" "evaluator-fx" "execution engine state"))
   ((string-match-p "\\(?:bignum_\\|\\`nl_\\(?:val_\\|imm_\\|word_\\)\\)" name)
    '("generic-primitive" "nk-value" "integer or tagged representation candidate"))
   ((string-match-p "\\(?:gb_\\|byte_at\\|strlen\\|strptr\\|string_tag_p\\|unibyte_tag_p\\|ascii_.*p\\|count_chars\\)" name)
    '("generic-primitive" "nk-text" "text access candidate; mutation adapters need contract review"))
   ((string-match-p "\\(?:utf8\\|push_char\\|decode_char\\|encode_char\\)" name)
    '("generic-primitive" "nk-utf8" "encoding candidate"))
   ((string-match-p "\\(?:string_search\\|bytes_equal\\|str.*cmp\\|str.*compare\\|memcmp\\)" name)
    '("generic-primitive" "nk-search" "search or comparison candidate"))
   ((string-match-p "\\(?:case_\\|syntax_\\|category_\\|downcase\\|upcase\\|char_table\\)" name)
    '("generic-primitive" "nk-chars" "character table candidate"))
   ((string-match-p "hash" name) '("generic-primitive" "nk-hash" "hash candidate; table policy may remain private"))
   ((string-match-p "\\(?:alloc\\|cons_car_word\\|cons_cdr_word\\|mut_str\\|make_vector\\)" name)
    '("generic-primitive" "nk-alloc" "allocation/object access candidate"))
   ((string-match-p "\\(?:align_up\\|zero_fill\\|memcpy\\|memmove\\|copy_bytes\\|cstr_len\\|seq2\\)" name)
    '("generic-primitive" "nk-mem" "raw memory/integer candidate"))
   (t '("subsystem-specific" "runtime-other" "retain with present owner until reviewed"))))

(defun nk-inventory-heads (form)
  "Collect literal call heads; retain quoted/template heads as static evidence."
  (let ((todo (list form)) out)
    (while todo
      (let ((x (pop todo)))
        (when (consp x)
          (when (and (symbolp (car x))
                     (string-match-p (concat "\\`" nk-inventory-prefix "\\'") (symbol-name (car x))))
            (push (symbol-name (car x)) out))
          (push (car x) todo) (push (cdr x) todo))))
    (sort (delete-dups out) #'string<)))

(defun nk-inventory-normalize (form args)
  "Normalize argument names only. Constants, locals, callees remain significant."
  (cond ((symbolp form) (or (cdr (assq form args)) form))
        ((consp form) (cons (nk-inventory-normalize (car form) args)
                            (nk-inventory-normalize (cdr form) args)))
        (t form)))

(defun nk-inventory-scan (file)
  "Read static definitions, including inactive platform variants, without eval."
  (with-temp-buffer
    (insert-file-contents file)
    (emacs-lisp-mode)
    (let ((case-fold-search nil) rows spans)
      (goto-char (point-min))
      (while (re-search-forward (concat "(defun[ \n\t]+\\(" nk-inventory-prefix "\\)\\_>") nil t)
        (let* ((start (match-beginning 0)) (name (match-string-no-properties 1))
               (state (save-excursion (syntax-ppss start))))
          (unless (or (nth 3 state) (nth 4 state))
            (let* ((end (scan-sexps start 1))
                   (form (save-excursion (goto-char start) (read (current-buffer))))
                   (args (nth 2 form))
                   (normalized (nk-inventory-normalize (cdddr form)
                                (cl-loop for a in args for i from 0
                                         collect (cons a (intern (format "ARG%d" i))))))
                   (line (line-number-at-pos start))
                   (comment (save-excursion
                              (goto-char start) (beginning-of-line)
                              (let ((stop (point)))
                                (while (and (> (point) (point-min))
                                            (progn (forward-line -1) (looking-at "[ \t]*;;"))))
                                (string-trim (buffer-substring-no-properties (line-end-position) stop))))))
              (push (cons start end) spans)
              (push (list :name name :file (file-relative-name file nk-inventory-root)
                          :line line :end-line (line-number-at-pos end)
                          :chars (- end start) :bytes (string-bytes (buffer-substring-no-properties start end))
                          :args (prin1-to-string args) :calls (nk-inventory-heads (cdddr form))
                          :hash (secure-hash 'sha256 (prin1-to-string normalized))
                          :comment (replace-regexp-in-string "[ \t\n\r]+" " " comment)
                          :class (nk-inventory-class name)) rows)))))
      ;; Call heads outside the static definitions: dispatch arms, generated
      ;; wrappers and build templates. Do not pretend these are runtime callers.
      (setq spans (nreverse spans))
      (goto-char (point-min))
      (while (re-search-forward (concat "(\\(" nk-inventory-prefix "\\)\\_>") nil t)
        (let* ((pos (match-beginning 0)) (name (match-string-no-properties 1))
               (state (save-excursion (syntax-ppss pos))))
          (while (and spans (> pos (cdar spans))) (pop spans))
          (unless (or (nth 3 state) (nth 4 state)
                      (and spans (<= (caar spans) pos (cdar spans))))
            (push (cons name (format "<form>@%s:%d" (file-relative-name file nk-inventory-root)
                                     (line-number-at-pos pos))) nk-inventory-outside))))
      ;; Computed names cannot be reported as linked words. Preserve their
      ;; source templates separately so the census does not silently lose them.
      (goto-char (point-min))
      (while (re-search-forward "(defun[ \t\n]+," nil t)
        (let* ((start (match-beginning 0))
               (state (save-excursion (syntax-ppss start))))
          (unless (or (nth 3 state) (nth 4 state))
            (let* ((end (scan-sexps start 1))
                   (form (save-excursion (goto-char start) (read (current-buffer)))))
              (push (list (file-relative-name file nk-inventory-root)
                          (line-number-at-pos start) (line-number-at-pos end)
                          (prin1-to-string (nth 1 form)) (prin1-to-string (nth 2 form))
                          (mapconcat #'identity (nk-inventory-heads (cdddr form)) ";"))
                    nk-inventory-templates)))))
      (nreverse rows))))

(defun nk-inventory-cell (value)
  (let ((cell (replace-regexp-in-string "[\t\n\r]+" " " (format "%s" (or value "")))))
    (if (string-empty-p cell) "-" cell)))

(defun nk-inventory-render (rows)
  (let ((callers (make-hash-table :test 'equal))
        (bodies (make-hash-table :test 'equal)))
    (dolist (entry nk-inventory-outside) (push (cdr entry) (gethash (car entry) callers)))
    (dolist (r rows)
      (push (format "%s@%s:%d" (plist-get r :name) (plist-get r :file) (plist-get r :line))
            (gethash (plist-get r :hash) bodies))
      (dolist (callee (plist-get r :calls))
        (push (format "%s@%s:%d" (plist-get r :name) (plist-get r :file) (plist-get r :line))
              (gethash callee callers))))
    (concat "name\tfile\tline\tend_line\tsource_lines\tsource_bytes\targs\tclassification\tmodule\tclassification_basis\tstatic_callers\tstatic_callees\tbody_sha256\tduplicate_evidence\tsource_header\n"
            (mapconcat
             (lambda (r)
               (let* ((class (plist-get r :class))
                      (peers (gethash (plist-get r :hash) bodies)))
                 (mapconcat #'nk-inventory-cell
                  (list (plist-get r :name) (plist-get r :file) (plist-get r :line) (plist-get r :end-line)
                        (1+ (- (plist-get r :end-line) (plist-get r :line))) (plist-get r :bytes)
                        (plist-get r :args) (nth 0 class) (nth 1 class) (nth 2 class)
                        (mapconcat #'identity (sort (delete-dups (gethash (plist-get r :name) callers)) #'string<) ";")
                        (mapconcat #'identity (plist-get r :calls) ";") (plist-get r :hash)
                        (concat
                         (if (> (length peers) 1) (concat "arg-normalized-body-equal:" (mapconcat #'identity (sort (copy-sequence peers) #'string<) ";")) "")
                         (or (cdr (assoc (plist-get r :name)
                                   '(("m5_rx_byte" . "near:heap-read-u8; negative descriptor adds gap translation; design N1")
                                     ("m5_rx_u64" . "near:ptr-read-u64; gap-crossing byte assembly; design N2")
                                     ("m5_rx_dec" . "near:nl_gb_dec; delegates after gap translation/clipping; design N3")
                                     ("m5_rx_leads" . "near:nl_gb_leads; splits physical intervals; design N4")
                                     ("m5_count_chars" . "near:nl_gb_leads; continuation-byte predicate shared; design N5")))) ""))
                        (plist-get r :comment)) "\t"))) rows "\n") "\n")))

(defun nk-inventory-catalog (rows)
  (concat "<!-- Generated by tools/ai/native-inventory.el; do not edit. -->\n# Native kit discovery catalog\n\n"
          "These are reusable **candidates**, classified by name family, not a supported API.\n"
          "Descriptions quote adjacent source comment headers where available; otherwise the\n"
          "identifier is expanded as an explicitly undocumented contract. Read the linked body\n"
          "and native-kit.org before reuse. Platform variants are separate rows.\n\n"
          "Regenerate: `emacs -Q --batch -l tools/ai/native-inventory.el -f nk-inventory-main`.\n"
          "The TSV contains every scanned word, callers, sizes and exact-body evidence;\n"
          "the design document records semantic near-duplicates and deferred regexp helpers.\n\n"
          "| Module | Current word | Description from source header |\n|---|---|---|\n"
          (mapconcat
           (lambda (r)
             (let ((header (plist-get r :comment)))
               (format "| %s | [%s](../%s#L%d) | %s |"
                       (nth 1 (plist-get r :class)) (plist-get r :name) (plist-get r :file) (plist-get r :line)
                       (replace-regexp-in-string "|" "\\\\|"
                        (if (string-empty-p header)
                            (concat (replace-regexp-in-string "_" " " (plist-get r :name)) " — contract header pending.")
                          (truncate-string-to-width (replace-regexp-in-string ";;+ *" "" header) 200 nil nil "…"))))))
           (cl-remove-if-not (lambda (r) (equal (car (plist-get r :class)) "generic-primitive")) rows) "\n") "\n"
          (with-temp-buffer
            (insert-file-contents (expand-file-name "tools/ai/native-kit-guide.inc" nk-inventory-root))
            (buffer-string))))

(defun nk-inventory-main ()
  "Generate inventory and discovery catalog; --check fails on stale output."
  (let* ((check (member "--check" command-line-args-left))
         (nk-inventory-outside nil)
         (nk-inventory-templates nil)
         (files (sort (cl-mapcan (lambda (dir) (directory-files-recursively
                                              (expand-file-name dir nk-inventory-root) "\\.el\\'"))
                                 '("scripts" "lisp" "src")) #'string<))
         (rows (cl-mapcan #'nk-inventory-scan files)))
    (setq command-line-args-left (delete "--check" command-line-args-left))
    (dolist (output (list (cons "tools/ai/native-inventory.tsv" (nk-inventory-render rows))
                          (cons "tools/ai/native-inventory-templates.tsv"
                                (concat "file\tline\tend_line\tname_expression\targs\tstatic_callees\n"
                                        (mapconcat (lambda (r) (mapconcat #'nk-inventory-cell r "\t"))
                                                   (nreverse nk-inventory-templates) "\n") "\n"))
                          (cons "docs/native-kit-catalog.md" (nk-inventory-catalog rows))))
      (let ((file (expand-file-name (car output) nk-inventory-root)))
        (if check
            (unless (equal (cdr output) (with-temp-buffer (insert-file-contents file) (buffer-string)))
              (error "Stale generated output: %s" (car output)))
          (with-temp-file file (insert (cdr output))))))
    (princ (format "native-inventory: files=%d definitions=%d reusable-candidates=%d mode=%s\n"
                   (length files) (length rows)
                   (cl-count-if (lambda (r) (equal (car (plist-get r :class)) "generic-primitive")) rows)
                   (if check "check" "generate")))))

(provide 'native-inventory)
;;; native-inventory.el ends here
