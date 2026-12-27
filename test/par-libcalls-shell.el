;;; par-libcalls-shell.el --- main functions of comint, compile, pcomplete, help-mode, tramp -*- lexical-binding: t; -*-

(defmacro par-try (form)
  `(progn (prin1 (condition-case err ,form (error (list 'error (car err))))) (terpri)))

(require 'comint) (require 'compile) (require 'pcomplete) (require 'help-mode) (require 'tramp)
(par-try (list (comint-quote-filename "a b") (comint--unquote&requote-argument "a\\ b" 3 #'identity)))
(par-try (with-temp-buffer (comint-mode) (list major-mode (derived-mode-p 'fundamental-mode) (ring-p comint-input-ring) comint-prompt-regexp)))
(par-try (with-temp-buffer (comint-mode) (comint-add-to-input-history "ls") (comint-add-to-input-history "pwd") (ring-elements comint-input-ring)))
(par-try (with-temp-buffer (insert "foo.c:12:3: error: bad\nbar.c:4: warning: meh\n") (compilation-mode) (font-lock-ensure) (goto-char (point-min))
                           (compilation-next-error 1) (list (line-number-at-pos) major-mode)))
(par-try (compilation-mode-line-percent nil))
(par-try (with-temp-buffer (insert "cmd -a \"b c\" d") (let ((pcomplete-parse-arguments-function #'pcomplete-parse-comint-arguments)) (list (pcomplete-quote-argument "a b")))))
(par-try (with-temp-buffer (let ((standard-output (current-buffer))) (help-mode) (list major-mode buffer-read-only (keymapp help-mode-map)))))
(par-try (progn (describe-function 'car) (with-current-buffer "*Help*" (goto-char (point-min)) (list major-mode (and (search-forward "car" nil t) t)))))
(par-try (let ((v (tramp-dissect-file-name "/ssh:user@host#22:/tmp/x")))
           (list (tramp-file-name-method v) (tramp-file-name-user v) (tramp-file-name-host v) (tramp-file-name-port v) (tramp-file-name-localname v))))
(par-try (list (tramp-tramp-file-p "/ssh:h:/f") (file-remote-p "/ssh:h:/f") (tramp-file-local-name "/ssh:h:/f/g")))
