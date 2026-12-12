;;; ir-pyfl-row.el --- First 200 lines of CPython argparse -*- lexical-binding: t; -*-

(defconst selfgate-python-file
  (expand-file-name "cpython/argparse.py" (file-name-directory load-file-name)))

(defun selfgate-python-fontify (n screen)
  (unless (= n 1) (error "Expected a single cold fontification"))
  (let ((enable-local-variables nil) (enable-local-eval nil))
    (find-file selfgate-python-file))
  (unless (eq major-mode 'python-mode) (error "Expected python-mode"))
  (let ((end (if screen 1501
               (save-excursion (goto-char 1) (forward-line 200) (point)))))
    (pcf-ir-request 0)
    (font-lock-ensure 1 end)
    (pcf-ir-request 1)
    (unless (and (eq (get-text-property 3 'face) 'font-lock-comment-face)
                 (eq (get-text-property 160 'face) 'font-lock-doc-face)
                 (or screen (eq (get-text-property 6541 'face) 'font-lock-keyword-face)))
      (error "Incomplete Python highlighting"))
    (princ "IR-ROW-COMPLETE\n")))

(defun selfgate-pyfl (n)
  (selfgate-python-fontify n nil))
