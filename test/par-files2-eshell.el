;; -*- lexical-binding: t -*-
;; The default of this option depends on whether the user is root.
(setq eshell-rm-interactive-query nil)
(defvar f2-root nil)
(setq f2-root (file-name-as-directory (expand-file-name "w" (make-temp-file "f2" t))))
(make-directory f2-root t)
(setq inhibit-message t default-directory f2-root)
;; Button data names the installed lisp/ directory; print it as LISP/.
(require 'em-basic)
(defvar f2-lisp (file-name-directory
                 (directory-file-name
                  (file-name-directory (locate-library "em-basic")))))
(defun f2-norm (s)
  (setq s (string-replace f2-lisp "LISP/" s))
  ;; The user name differs per machine.
  (when (equal s (prin1-to-string (user-login-name))) (setq s "\"USER\""))
  (replace-regexp-in-string (regexp-quote (directory-file-name f2-root)) "ROOT" s t t))
(defmacro f2 (label &rest body)
  `(let ((v (condition-case e (progn ,@body) (error (list 'ERR (car e) (cdr e))))))
     (princ (format "%s: %s\n" ,label (f2-norm (prin1-to-string v))))))
(defun f2-write (name text)
  (let ((p (expand-file-name name f2-root)))
    (make-directory (file-name-directory p) t)
    (write-region text nil p nil 'silent)
    p))
(defun f2-wait (&optional buf)
  (let ((p (get-buffer-process (or buf (current-buffer)))) (n 0))
    (while (and p (process-live-p p) (< (setq n (1+ n)) 300)) (accept-process-output p 0.05))
    (accept-process-output nil 0.1)))
(defun f2-buf (name)
  (with-current-buffer name (buffer-substring-no-properties (point-min) (point-max))))
(require 'eshell)
(require 'em-unix)
;; It defaults to t for root only.
(setq eshell-rm-interactive-query nil)
(require 'esh-mode)
(f2-write "x.txt" "hello\nworld\n")
(f2-write "y.txt" "b\na\n")
(setq eshell-directory-name (expand-file-name "es" f2-root) eshell-history-file-name nil eshell-last-dir-ring-file-name nil
      eshell-banner-message "" eshell-prompt-function (lambda () "$ ") eshell-prompt-regexp "^\\$ ")
(f2 "command-string" (eshell-command-result "echo hi"))
(defun f2-e (cmd) (let ((v (eshell-command-result cmd))) v))
;; The help button of `which' names the file by its installed path: keep the file's own name.
(defun f2-own-names (v)
  (let ((i 0))
    (while (< i (length v))
      (let ((a (get-text-property i 'help-args v)) (e (or (next-single-property-change i 'help-args v) (length v))))
        (when (and (consp (cdr-safe a)) (stringp (cadr a)))
          (put-text-property i e 'help-args (list (car a) (file-name-nondirectory (cadr a))) v))
        (setq i e))))
  v)
(dolist (c '("echo a b" "echo (+ 1 2)" "echo {echo nested}" "echo ${echo sub}" "echo $f2-var-unset" "setq f2-v 5" "echo $f2-v" "(* 6 7)" "+ 1 2"
             "echo *.txt" "ls" "ls -a" "pwd" "cat x.txt" "cat x.txt | wc -l" "seq 3 | sort -r" "cat y.txt | sort | head -n 1"
             "which echo" "basename /a/b.txt" "dirname /a/b.txt" "env | grep -c ^HOME=" "printnl a b c" "length (list 1 2 3)"
             "echo 1; echo 2" "false && echo no" "false || echo yes" "true && echo yes" "for i in 1 2 3 { echo $i }" "if {true} {echo t} {echo f}"
             "echo \"q $f2-v\"" "echo 'q $f2-v'" "cp x.txt z.txt" "cat z.txt" "mv z.txt w.txt" "ls" "rm w.txt" "ls" "mkdir d1" "cd d1" "pwd" "cd .." "rmdir d1"
             "du -s x.txt" "diff x.txt y.txt" "date +%Y" "whoami" "uname" "echo $?" "nosuchcommand_f2" "*cat x.txt" "export F2X=1" "echo $F2X" "history"))
  (f2 c (let ((v (f2-e c))) (if (stringp v) (replace-regexp-in-string "[0-9]+ +[A-Z][a-z][a-z] +[0-9]+ +[0-9:]+" "N" (f2-own-names (copy-sequence v))) v))))
(f2 "redirect-buffer" (let ((b (get-buffer-create "f2out"))) (f2-e "echo redirected > #<buffer f2out>") (with-current-buffer b (buffer-string))))
(f2 "redirect-file" (f2-e "echo one > o.txt") (f2-e "echo two >> o.txt") (f2-e "cat o.txt"))
(f2 "eshell-buffer" (eshell) (list major-mode (buffer-substring-no-properties (point-min) (point-max))))
(defun f2-in (s) (goto-char (point-max)) (insert s) (eshell-send-input) (let ((n 0)) (while (and (eshell-interactive-process-p) (< (setq n (1+ n)) 100)) (accept-process-output nil 0.05))) (accept-process-output nil 0.05))
(f2 "interactive" (f2-in "echo hi") (f2-in "cat x.txt") (f2-in "cat x.txt | tr a-z A-Z") (f2-in "seq 2") (buffer-substring-no-properties (point-min) (point-max)))
(f2 "prev-input" (goto-char (point-max)) (eshell-previous-matching-input-from-input 1) (buffer-substring-no-properties eshell-last-output-end (point-max)))
(f2 "last-output" (delete-region eshell-last-output-end (point-max)) (f2-in "echo zz") (buffer-substring-no-properties (eshell-beginning-of-output) (eshell-end-of-output)))
(f2 "kill-output" (eshell-delete-output) (buffer-substring-no-properties (point-min) (point-max)))
