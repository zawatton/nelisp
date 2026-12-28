;;; par-read-symbol-shorthands.el --- File-local reader aliases -*- lexical-binding: t; -*-
(when (boundp 'nelisp--current-buffer)
  (require 'emacs-fileio-builtins)
  (require 'emacs-load)
  (require 'emacs-buffer)
  (require 'emacs-cc-census-buffer-w202)
  (require 'emacs-cc-eval-region-1)
  (condition-case nil (require 'emacs-files-gnu) (error nil)))

(defvar par-rss-result)
(defvar par-rss-inner)
(defvar par-rss-inner-file)

(let ((source (make-temp-file "par-rss-" nil ".el"))
      (par-rss-inner-file (make-temp-file "par-rss-inner-" nil ".el")))
  (unwind-protect
      (progn
        (with-temp-file par-rss-inner-file
          (insert ";; -*- lexical-binding: t -*-\n"
                  "(setq par-rss-inner (symbol-name 'p!q-same))\n"))
        (with-temp-file source
          (insert ";; -*- lexical-binding: t -*-\n"
                  "(setq par-rss-result\n"
                  "      (list (symbol-name 'p!short) (symbol-name 'p!q-long)\n"
                  "            (symbol-name '#_p!q-literal) (symbol-name '##)\n"
                  "            (symbol-name (intern-soft \"p!q-long\"))\n"
                  "            (symbol-name '#:p!q-uninterned)))\n"
                  "(load par-rss-inner-file nil t t)\n"
                  "(setq par-rss-result\n"
                  "      (append par-rss-result (list par-rss-inner (symbol-name 'p!q-same))))\n"
                  ";; Local " "Variables:\n"
                  ";; read-symbol-shorthands: ((\"p!\" . \"short-\")\n"
                  ";;                          (\"p!q-\" . \"long-\"))\n"
                  ";; End:\n;; "
                  (make-string 2300 ?あ) "\n"))
        (load source nil t t)
        (prin1 (cons 'source par-rss-result))
        (terpri)
        (prin1 (list 'outside (symbol-name (read "p!q-same"))
                     (intern-soft "p!q-long") (symbol-name (read "##"))))
        (terpri))
    (delete-file source)
    (delete-file par-rss-inner-file)))

(with-temp-buffer
  (setq-local read-symbol-shorthands '(("xy" . "expanded-")))
  (insert ";; -*- lexical-binding: t -*-\n"
          "(setq par-rss-result (list 'xy!eval '#_xy!literal '## '+))\n")
  (eval-buffer)
  (erase-buffer)
  (insert "xy!read #_xy!read ##")
  (goto-char (point-min))
  (prin1 (list 'buffer (mapcar #'symbol-name par-rss-result)
               (symbol-name (read (current-buffer)))
               (symbol-name (read (current-buffer)))
               (let ((read-symbol-shorthands '(("" . "empty-"))))
                 (list (symbol-name (read (current-buffer)))
                       (symbol-name (read "+"))
                       (symbol-name (intern "+"))))
               (symbol-name (intern "xy!intern"))
               (symbol-name (intern-soft "xy!read"))
               (let ((array (obarray-make)))
                 (intern "xy!private" array)
                 (list (symbol-name (intern-soft "xy!private" array))
                       (unintern "xy!private" array)
                       (intern-soft "xy!private" array)))))
  (terpri))

(with-temp-buffer
  (setq-local read-symbol-shorthands '(("xy" . "caller-")))
  (let ((source (generate-new-buffer " *par-rss-source*")))
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq-local read-symbol-shorthands '(("xy" . "source-")))
            (insert ";; -*- lexical-binding: t -*-\n"
                    "(setq par-rss-inner (current-buffer)\n"
                    "      par-rss-result (list 'xy!other (read \"xy!runtime\")))\n"))
          (eval-buffer source)
          (with-current-buffer source
            (erase-buffer)
            (insert "xy!other")
            (goto-char (point-min)))
          (prin1 (list 'other-buffer (mapcar #'symbol-name par-rss-result)
                       (symbol-name (read source)) (eq par-rss-inner (current-buffer))))
          (terpri))
      (kill-buffer source))))
