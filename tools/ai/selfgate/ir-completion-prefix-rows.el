;;; ir-completion-prefix-rows.el --- Nonempty synthetic completion -*- lexical-binding: t; -*-
;; No owner configuration. Fixture creation is outside the measured loop.
(load (expand-file-name "test/fixtures/completion-packages/orderless.el") nil t t)
(defvar selfgate-prefix-directory (make-temp-file "completion-prefix" t))
(dotimes (i 500)
  (write-region "" nil (expand-file-name
                        (format "file-%03d-%s.txt" i (if (= (% i 2) 0) "alpha" "beta"))
                        selfgate-prefix-directory) nil 'silent))
(defvar selfgate-prefix-input (concat (file-name-as-directory selfgate-prefix-directory) "fi"))
(defvar selfgate-orderless-strings
  (let (out) (dotimes (i 3000) (push (format "forward-command-%04d" i) out)) (nreverse out)))
(defun selfgate-completion-file-prefix (n)
  (let ((completion-styles '(basic partial-completion))
        (completion-category-defaults nil) (completion-category-overrides nil)
        (completion-ignore-case nil) (read-file-name-completion-ignore-case nil)
        (completion-ignored-extensions nil))
    (dotimes (_ n)
      (setq selfgate-sink
            (completion-all-completions selfgate-prefix-input #'completion-file-name-table
                                        nil (length selfgate-prefix-input)))))
  (when (and (> n 0) (/= (safe-length selfgate-sink) 500)) (error "Prefix candidates lost"))
  (princ "IR-ROW-COMPLETE\n"))
(defun selfgate-completion-orderless-forw (n)
  (let ((completion-styles '(orderless))
        (completion-category-defaults nil) (completion-category-overrides nil)
        (completion-ignore-case nil))
    (dotimes (_ n)
      (setq selfgate-sink (completion-all-completions "forw" selfgate-orderless-strings nil 4))))
  (when (and (> n 0) (/= (safe-length selfgate-sink) 3000)) (error "Orderless candidates lost"))
  (princ "IR-ROW-COMPLETE\n"))
