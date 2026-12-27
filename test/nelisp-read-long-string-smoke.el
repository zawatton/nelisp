;;; nelisp-read-long-string-smoke.el --- one long escaped literal -*- lexical-binding: t; -*-

;; Run by `standalone-reader-read-string-escapes-smoke' on the standalone
;; runtime.  Reading one string literal that holds an escape used to take one
;; native frame pair per character (about 480 bytes each) and to die with
;; SIGSEGV near 2.7 million characters.

(defun nelisp-read-long-string-smoke--peak-kb ()
  "Peak resident kB of this process, or nil without /proc."
  (when (file-readable-p "/proc/self/status")
    (with-temp-buffer
      (insert-file-contents "/proc/self/status")
      (goto-char (point-min))
      (when (re-search-forward "VmHWM:[^0-9]*\\([0-9]+\\)" nil t)
        (string-to-number (match-string 1))))))

;; The Elisp reader (`read-circle' nil) must give the native reader's result,
;; also when raw bytes and plain ASCII come from a multibyte source.
(defun nelisp-read-long-string-smoke--readers-differ ()
  "Return the literals that the two readers read differently."
  (let ((bad nil))
    (dolist (literal '("\"ab\\302\\300cd\\n\"" "\"abc\"" "\"\\M-abc\""
                       "\"ab\\302\u3042cd\"" "\"a\\n\\u3042\""))
      (dolist (source (list literal (concat literal "\u3042")))
        (let ((native (let ((read-circle t)) (car (read-from-string source))))
              (elisp (let ((read-circle nil)) (car (read-from-string source)))))
          (unless (and (eq (multibyte-string-p native) (multibyte-string-p elisp))
                       (equal (append native nil) (append elisp nil)))
            (push source bad)))))
    bad))

(let* ((size 4000000)
       (source (concat "\"\\n" (make-string size ?a) "\""))
       (before (nelisp-read-long-string-smoke--peak-kb))
       (value (car (read-from-string source)))
       (after (nelisp-read-long-string-smoke--peak-kb))
       (grown (and before after (- after before))))
  (princ (format "length=%d grown-kB=%s %s\n" (length value) grown
                 (if (and (= (length value) (1+ size))
                          (null (nelisp-read-long-string-smoke--readers-differ))
                          ;; 10 bytes per character.
                          (or (null grown) (< grown (/ (* 10 size) 1024))))
                     "OK" "BAD"))))

;;; nelisp-read-long-string-smoke.el ends here
