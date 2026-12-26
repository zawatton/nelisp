;;; -*- lexical-binding: t; -*-
(require 'ansi-osc)
(require 'button)

(defun par-cxelisp1-ansi-osc-handlers-call (name thunk)
  (condition-case error-data
      (prin1 (list name (funcall thunk)))
    (error (prin1 (list name 'error error-data))))
  (terpri))

(par-cxelisp1-ansi-osc-handlers-call
 'title-empty
 (lambda () (let ((ansi-osc-window-title nil))
              (ansi-osc-window-title-handler "2" "")
              ansi-osc-window-title)))
(par-cxelisp1-ansi-osc-handlers-call
 'title-unicode
 (lambda () (let ((ansi-osc-window-title nil))
              (ansi-osc-window-title-handler "2" "λ title")
              ansi-osc-window-title)))
(par-cxelisp1-ansi-osc-handlers-call
 'title-repeat
 (lambda () (let ((ansi-osc-window-title "old"))
              (ansi-osc-window-title-handler "2" "new")
              ansi-osc-window-title)))

(par-cxelisp1-ansi-osc-handlers-call
 'directory-valid
 (lambda () (let ((default-directory "/"))
              (ansi-osc-directory-tracker "7" "file:///tmp/")
              default-directory)))
(par-cxelisp1-ansi-osc-handlers-call
 'directory-nonfile
 (lambda () (let ((default-directory "/"))
              (ansi-osc-directory-tracker "7" "https://example.com/tmp")
              default-directory)))
(par-cxelisp1-ansi-osc-handlers-call
 'directory-bad-path
 (lambda () (let ((default-directory "/"))
              (ansi-osc-directory-tracker "7" "file:///no-such-cxelisp1-dir/")
              default-directory)))

(par-cxelisp1-ansi-osc-handlers-call
 'hyperlink-open
 (lambda () (with-temp-buffer
              (goto-char (point-max))
              (setq ansi-osc-hyperlink--state nil)
              (ansi-osc-hyperlink-handler "8" ";https://example.com")
              (cdr ansi-osc-hyperlink--state))))
(par-cxelisp1-ansi-osc-handlers-call
 'hyperlink-close
 (lambda () (with-temp-buffer
              (insert "link")
              (setq ansi-osc-hyperlink--state
                    (cons (copy-marker (point-min)) "https://example.com"))
              (ansi-osc-hyperlink-handler "8" ";")
              (list (button-type (button-at (point-min)))
                    (button-get (button-at (point-min)) 'browse-url-data)
                    ansi-osc-hyperlink--state))))

(par-cxelisp1-ansi-osc-handlers-call
 'compilation-nil
 (lambda () (with-temp-buffer
              (insert "A\e]2;title\aB")
              (setq compilation-filter-start (point-min)
                    ansi-osc-for-compilation-buffer nil
                    ansi-osc--marker nil)
              (ansi-osc-compilation-filter)
              (buffer-string))))
(par-cxelisp1-ansi-osc-handlers-call
 'compilation-filter
 (lambda () (with-temp-buffer
              (insert "A\e]2;title\aB")
              (setq compilation-filter-start (point-min)
                    ansi-osc-for-compilation-buffer 'filter
                    ansi-osc--marker nil)
              (ansi-osc-compilation-filter)
              (buffer-string))))
(par-cxelisp1-ansi-osc-handlers-call
 'compilation-apply
 (lambda () (with-temp-buffer
              (insert "A\e]2;title\aB")
              (setq compilation-filter-start (point-min)
                    ansi-osc-for-compilation-buffer t
                    ansi-osc-handlers nil
                    ansi-osc--marker nil)
              (ansi-osc-compilation-filter)
              (buffer-string))))
