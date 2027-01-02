;;; nelisp-windows-backslash-path-test.el --- backslash path names -*- lexical-binding: t; -*-

;; GNU Emacs on Windows accepts `\' as a directory separator, in drive and
;; UNC names; elsewhere it is an ordinary character.

(require 'ert)

(defconst nelisp-windows-backslash-path-test--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name)))))

(defun nelisp-windows-backslash-path-test--eval (form)
  "Evaluate FORM in the standalone binary and return the value it prints."
  (let ((binary (or (getenv "NELISP_BIN")
                    (expand-file-name
                     (if (eq system-type 'windows-nt)
                         "target/nelisp.exe"
                       "target/nelisp")
                     nelisp-windows-backslash-path-test--root))))
    (unless (file-executable-p binary)
      (ert-skip "standalone binary is not built"))
    (with-temp-buffer
      (should (equal 0 (call-process
                        binary nil t nil "--eval"
                        (format "(progn (princ \"<<\") (prin1 %S) (princ \">>\") nil)"
                                form))))
      (goto-char (point-min))
      (should (re-search-forward "<<\\(\\(?:.\\|\n\\)*\\)>>" nil t))
      (car (read-from-string (match-string 1))))))

(defun nelisp-windows-backslash-path-test--backslashes (name)
  (subst-char-in-string ?/ ?\\ name))

(ert-deftest nelisp-windows-backslash-path-program ()
  (skip-unless (eq system-type 'windows-nt))
  (let* ((program (nelisp-windows-backslash-path-test--backslashes
                   (expand-file-name "System32/cmd.exe" (getenv "SystemRoot"))))
         (directory (substring (file-name-directory
                                (subst-char-in-string ?\\ ?/ program))
                               0 -1))
         (backslash-directory
          (nelisp-windows-backslash-path-test--backslashes directory))
         (mixed (concat backslash-directory "/cmd.exe"))
         (missing (concat backslash-directory "\\no-such-program.exe")))
    (should
     (equal
      (nelisp-windows-backslash-path-test--eval
       `(list (call-process ,program nil nil nil "/c" "exit 0")
              (call-process ,mixed nil nil nil "/c" "exit 0")
              (equal (executable-find ,program) ,program)
              (file-executable-p ,program)
              (file-directory-p ,backslash-directory)
              (condition-case err
                  (call-process ,missing nil nil nil)
                (file-missing (car err)))
              (executable-find ,missing)))
      '(0 0 t t t file-missing nil)))))

(ert-deftest nelisp-windows-backslash-path-unc ()
  (skip-unless (eq system-type 'windows-nt))
  (should
   (equal
    (nelisp-windows-backslash-path-test--eval
     '(list (expand-file-name "\\\\srv\\share\\a\\..\\b")
            (expand-file-name "//srv/share/x")
            (expand-file-name "y" "\\\\srv\\share\\d\\")
            (expand-file-name "\\w" "//srv/share/d/")
            (expand-file-name "../.." "//srv/share/d/")
            (expand-file-name "///a" "c:/")))
    (list "//srv/share/b" "//srv/share/x" "//srv/share/d/y" "//srv/share/w"
          "//srv" "c:/a"))))

(ert-deftest nelisp-windows-backslash-path-unc-predicates ()
  (skip-unless (eq system-type 'windows-nt))
  (let* ((root (subst-char-in-string ?\\ ?/ (getenv "SystemRoot")))
         (unc (nelisp-windows-backslash-path-test--backslashes
               (concat "//localhost/" (substring root 0 1) "$" (substring root 2)
                       "/System32"))))
    (skip-unless (file-directory-p unc))
    (should
     (equal
      (nelisp-windows-backslash-path-test--eval
       `(list (file-exists-p ,(concat unc "\\cmd.exe"))
              (file-readable-p ,(concat unc "\\cmd.exe"))
              (file-directory-p ,unc)
              (file-exists-p ,(concat unc "\\no-such-file"))))
      '(t t t nil)))))

(ert-deftest nelisp-windows-backslash-path-ordinary-elsewhere ()
  (skip-unless (not (eq system-type 'windows-nt)))
  (should (equal (nelisp-windows-backslash-path-test--eval
                  '(list (expand-file-name "/a\\b") (expand-file-name "//a/b")))
                 '("/a\\b" "//a/b"))))
