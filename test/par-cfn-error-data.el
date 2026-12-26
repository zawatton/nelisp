;;; par-cfn-error-data.el --- argument errors of C functions, by cause -*- lexical-binding: t; -*-

;; One group per cause found by test/robust-fuzz.py.  libxml-parse-*-region
;; are left out: GNU's answer depends on how it was built.
(with-temp-buffer
  (insert "one two three\n")
  (let ((other (generate-new-buffer " *other*")))
    (dolist (form '((make-pipe-process) (make-pipe-process nil) (make-pipe-process 1)
                    (make-pipe-process 1 2) (make-pipe-process :name)
                    (make-process nil) (make-process) (make-serial-process)
                    (make-serial-process nil) (make-serial-process 1 2)
                    (make-serial-process :port "x") (serial-process-configure nil)
                   
                   
                    (unencodable-char-position 1 1 1) (unencodable-char-position 1 -1 'utf-8)
                    (unencodable-char-position 1 1 'no-such-coding)
                    (unencodable-char-position "a" 1 'utf-8)
                    (unencodable-char-position 1 3 'utf-8)
                    (unencodable-char-position 0 2 'us-ascii nil "é")
                    (inotify-add-watch 1 1 1) (inotify-add-watch [1] [1] [1])
                    (translate-region-internal "a" 1 1) (translate-region-internal 1 1.5 "a")
                    (translate-region-internal 1 1 1) (translate-region-internal 3 1 "")
                    (replace-region-contents "a" 1 "x") (replace-region-contents 1 1.5 "x")
                    (replace-region-contents 1 1 [1 2])
                    (internal-get-lisp-face-attribute 1 1)
                    (internal-get-lisp-face-attribute "no-such-face" :family)
                    (frame-after-make-frame "a" "b") (frame-after-make-frame 1 1)
                    (set-binary-mode 1 1) (font-spec nil nil 1) (font-spec -1)
                    (font-spec :family) (window-list 1) (window-list t)
                    (run-hooks 1) (run-hooks nil 2)))
      (prin1 (cons form (condition-case err (progn (eval form t) 'ok) (error err))))
      (terpri))
    ;; The selected window shows another buffer than the current one.
    (dolist (form '((recenter) (font-at 1) (font-at 1.5) (font-at 1 1)
                    (font-at 5 nil "ab") (font-at "a" nil "ab")))
      (prin1 (cons form (condition-case err (progn (eval form t) 'ok) (error err))))
      (terpri))
    (kill-buffer other)))
