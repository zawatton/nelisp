;;; check-prelink-leaves.el --- Decode check for closure helpers -*- lexical-binding: t; -*-

;; The authenticated prelink closure refuses indirect control flow (a jump
;; table) and instructions the decoder cannot read, but only says so at the end
;; of a program build.  This checks single functions in a few seconds:
;;
;;   emacs -Q --batch -L lisp -L scripts -L src \
;;     -l tools/dev/check-prelink-leaves.el NAME... [-- IMAGE NAME...]
;;
;; Names before `--' are compiled from their source in the standalone build;
;; names after IMAGE are read from that built binary (unchanged callees).
;; It does not check the closure's helper count or total size.

(require 'cl-lib)
(require 'nelisp-standalone-build)
(require 'nelisp-x86-64-decode)

(defun check-prelink-leaves--form (name)
  "Return the defun of NAME quoted in a `nelisp-standalone--' constant."
  (let (found)
    (mapatoms
     (lambda (symbol)
       (when (and (not found) (boundp symbol)
                  (string-prefix-p "nelisp-standalone--" (symbol-name symbol))
                  (consp (symbol-value symbol)))
         (let ((stack (list (symbol-value symbol))) (steps 0))
           (while (and stack (not found) (< steps 200000))
             (let ((tree (pop stack)))
               (setq steps (1+ steps))
               (while (consp tree)
                 (if (and (eq (car tree) 'defun) (eq (car-safe (cdr tree)) name))
                     (setq found tree tree nil)
                   (push (car tree) stack)
                   (setq tree (cdr tree))))))))))
    (or found (error "No source for %s" name))))

(defun check-prelink-leaves--text (name text)
  "Decode TEXT of function NAME; print the verdict and return non-nil if good."
  (let ((size (length text)) (pos 0) bad)
    (while (and (< pos size) (not bad))
      (condition-case err
          (let ((insn (nelisp-x86-64-decode-insn text pos size pos)))
            (if (and (aref insn 2) (not (eq (aref insn 3) 'imm)))
                (setq bad (format "indirect control flow at %#x" pos))
              (setq pos (+ pos (aref insn 0)))))
        (nelisp-x86-64-decode-error
         (setq bad (format "undecoded at %#x: %S" pos (cdr err))))))
    (princ (format "%s %d bytes: %s\n" name size (or bad "ok")))
    (not bad)))

(defun check-prelink-leaves--compiled (name)
  (let* ((unit (nelisp-standalone--compile-to-unit
                "probe.o" (list 'seq (check-prelink-leaves--form (intern name)))))
         (text (cdr (assq 'text (plist-get unit :sections)))))
    (check-prelink-leaves--text name text)))

(defun check-prelink-leaves--image (image name)
  "Check NAME of the built IMAGE: from its symbol to the next text symbol."
  (let (start end)
    (with-temp-buffer
      (call-process "nm" nil t nil "-n" "--defined-only" image)
      (goto-char (point-min))
      (unless (re-search-forward (format "^\\([0-9a-f]+\\) [Tt] %s$"
                                         (regexp-quote name))
                                 nil t)
        (error "No symbol %s in %s" name image))
      (setq start (string-to-number (match-string 1) 16))
      (while (and (not end) (re-search-forward "^\\([0-9a-f]+\\) [Tt] " nil t))
        (let ((address (string-to-number (match-string 1) 16)))
          (when (> address start) (setq end address)))))
    (let ((text (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (let ((coding-system-for-read 'binary))
                    (call-process
                     "objdump" nil t nil "-d" (format "--start-address=%#x" start)
                     (format "--stop-address=%#x" end) image))
                  (goto-char (point-min))
                  (let (bytes)
                    (while (re-search-forward
                            "^ *[0-9a-f]+:\t\\(\\(?:[0-9a-f][0-9a-f] \\)+\\)" nil t)
                      (dolist (hex (split-string (match-string 1)))
                        (push (string-to-number hex 16) bytes)))
                    (apply #'unibyte-string (nreverse bytes))))))
      (check-prelink-leaves--text name text))))

(let ((names command-line-args-left) (image nil) (good t))
  (setq command-line-args-left nil)
  (while names
    (let ((name (pop names)))
      (if (equal name "--")
          (setq image (pop names))
        (unless (if image
                    (check-prelink-leaves--image image name)
                  (check-prelink-leaves--compiled name))
          (setq good nil)))))
  (kill-emacs (if good 0 1)))

;;; check-prelink-leaves.el ends here
