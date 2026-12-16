;;; gui-sidecar-probe.el --- Fresh GUI paint and bytecode evidence -*- lexical-binding: t; -*-

;; Run interactively with -Q -l this file under Xvfb on GNU and NeLisp.
;; GUI_PROBE_OUT names the TSV output; GUI_PROBE_LAUNCH_AT is the parent
;; process's wall clock just before launch. GUI_PROBE_FOLD=1 adds Org folds.
;; Keep startup/redisplay tracing off: it disables retained paint paths.
(require 'org)

(let* ((fold (equal (getenv "GUI_PROBE_FOLD") "1"))
       (buffer (get-buffer-create "gui-sidecar-journal.org"))
       (long (apply #'concat (make-list 12 "長い本文の行です some ASCII words; ")))
       (started (string-to-number (or (getenv "GUI_PROBE_LAUNCH_AT") "0")))
       (rows nil))
  (switch-to-buffer buffer)
  (dotimes (day 19)
    (insert (format "* 2026-01-%02d\n" (1+ day)))
    (dotimes (heading 3)
      (insert (format "** 日本語の見出し%d\n" heading))
      (dotimes (body 4)
        (insert (if (= body 2) long "日本語の本文テキストです some body text") "\n"))))
  (org-mode)
  (when fold (org-overview))
  (goto-char (point-max))
  (forward-line -3)
  (dolist (step '(first up insert up2 insert2 up3 insert3))
    (pcase step
      ((or 'up 'up2 'up3) (forward-line -1))
      ((or 'insert 'insert2 'insert3) (insert "x")))
    (let ((before (float-time)))
      (redisplay t)
      (let ((after (float-time)))
        (push (format "time\t%s\t%.6f" step (- after before)) rows)
        (when (and (eq step 'first) (> started 0))
          (push (format "time\tlaunch-to-first\t%.6f" (- after started)) rows)))))
  (push (format "fixture\tfold\t%S\tchars\t%d\tpoint\t%d\twindow-start\t%d"
                fold (buffer-size) (point) (window-start)) rows)
  (dolist (name '(nelisp-gui-pango-row nelisp-gui-pango--paint-frame
                  nelisp-gui-pango--paint-retained-edit
                  nelisp-gui-pango--paint-retained-cursor
                  nelisp-gui-scrollbar-paint))
    (when (fboundp name)
      (push (format "cell\t%s\t%S\t%s" name
                    (byte-code-function-p (symbol-function name))
                    (symbol-file name 'defun)) rows)))
  (with-temp-file (or (getenv "GUI_PROBE_OUT")
                     (error "Set GUI_PROBE_OUT"))
    (insert (mapconcat #'identity (nreverse rows) "\n") "\n")))
(kill-emacs 0)
