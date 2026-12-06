;;; par-read-speed.el --- Public reader streams and cursor positions -*- lexical-binding: t; -*-

(defun par-read-speed-value (value)
  ;; Print byte strings and multibyte strings without depending on the
  ;; terminal's encoding of raw bytes.
  (if (stringp value)
      (list (multibyte-string-p value) (string-to-list value))
    value))

(defun par-read-speed-stream (kind input)
  (with-temp-buffer
    (set-buffer-multibyte (multibyte-string-p input))
    (insert input)
    (goto-char (point-min))
    (let* ((marker (copy-marker (point)))
           (out (condition-case err
                    (if (eq kind 'string)
                        (let ((result (read-from-string input)))
                          (list (par-read-speed-value (car result)) (cdr result)))
                      (par-read-speed-value (read (if (eq kind 'buffer)
                                                      (current-buffer) marker))))
                  ((end-of-file invalid-read-syntax)
                   (if (eq (cadr err) (current-buffer))
                       (list (car err) 'input-buffer)
                     err)))))
      (list out (point) (marker-position marker)))))

(let ((load-file-name "reader-fixture") (print-circle t)
      (print-escape-nonascii t) (print-escape-multibyte t))
  (dolist (input '("#@6 junk\037after"
                   "#@1 junk\037after"
                   "#@99 a\037 ok\037tail"
                   "#@1\037ignored\037after"
                   "#@0\037after"
                   "#@00 ignore\037everything"
                   "#@0001 ignored\037after"
                   "#@1 \037#@5 junk\037[one two]"
                   "(first #@2 skip\037last)"
                   "\"#@5 untouched\""
                   "; #@5 ignored\n[plain 7]"
                   "#$"
                   "[#1=(aliased value) #1#]"
                   "#[0 \"\\300\\207\" [nil] 1]"
                   "#s(reader-record 7 2.5)"
                   "?\\C-x"
                   "\"\\300\\x41\""
                   "\"λ\\x3b2\""
                   "\"ascii\""
                   "2.5e-3"
                   "#@1 no-terminator"
                   "#@1 \037("
                   "#@1 \037)"
                   ")"))
    (prin1 (mapcar (lambda (kind) (par-read-speed-stream kind input))
                   '(string buffer marker)))
    (terpri)))

(defvar par-read-speed-loaded nil)

(let ((file (make-temp-file "par-read-speed-" nil ".elc"))
      (coding-system-for-write 'no-conversion))
  (unwind-protect
      (progn
        ;; The file count covers a separator inside the skipped data and
        ;; another at its end.  A Lisp stream stops at the first one.
        (write-region (concat ";ELC\037\0\0\0\n;;; in Emacs version 31.1\n"
                              "#@6 x\037yz\037(setq par-read-speed-loaded 'counted)\n"
                              "#@00 (setq par-read-speed-loaded 'unexpected)\n")
                      nil file nil 'silent)
        (load file nil t t)
        (prin1 (list 'file-stream par-read-speed-loaded
                     (read-from-string "#@6 x\037yz\037after")))
        (terpri))
    (delete-file file)))

;; The same cursor hint is used after editing and after a backward seek.
;; Reading through a marker in another buffer preserves the caller's point.
(let ((input (generate-new-buffer " *read-speed input*")))
  (unwind-protect
      (let (marker first)
        (with-current-buffer input
          (insert (make-string 2300 ?\s) "λ next")
          (goto-char 2301)
          (setq marker (point-marker) first (read input))
          (goto-char 2301)
          (delete-char 1)
          (insert "φ")
          (goto-char 2301))
        (let ((before (point)))
          (prin1 (list 'edited-hint (symbol-name first)
                       (symbol-name (read marker)) (marker-position marker)
                       (symbol-name (read input)) (with-current-buffer input (point))
                       (= before (point))))
          (terpri))
        (with-current-buffer input
          (narrow-to-region 2301 2302)
          (goto-char (point-min))
          (prin1 (list 'narrowed (symbol-name (read input)) (point)
                       (condition-case err (read input)
                         (end-of-file (list (car err) (eq (cadr err) input))))))
          (terpri)))
    (kill-buffer input)))

(prin1 (list 'string-bounds
             (read-from-string "pré λ-tail" 4 5)
             (read-from-string "é [two] tail" -10 -5)
             (condition-case err (read-from-string "abc" 4)
               (args-out-of-range err))))
(terpri)

(let ((read-circle nil) (standard-input "(foo bar 1)"))
  (prin1 (list 'reader-fallback (read) (read-from-string standard-input)))
  (terpri))
