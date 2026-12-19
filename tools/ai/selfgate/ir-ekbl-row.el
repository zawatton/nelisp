;;; ir-ekbl-row.el --- Typing with buffer-local mode variables -*- lexical-binding: t; -*-

;; `ekbd' types in a buffer whose mode variables are all global.  Evil and
;; other packages make theirs buffer-local, and such alists can't be cached.
;; r156 was 29% slower at typing with evil while `ekbd' had improved by 7%.

;;; Code:

(defun selfgate-ekbl (n)
  "Execute a 1000-character keyboard macro N times with local mode variables."
  (let ((alist nil))
    (dotimes (i 60)
      (let ((var (intern (format "selfgate-ekbl-mode-%d" i)))
            (map (make-sparse-keymap)))
        (set var nil)
        (define-key map [f12] #'ignore)
        (push (cons var map) alist)))
    (setq minor-mode-map-alist (append alist minor-mode-map-alist))
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (fundamental-mode)
      (dotimes (i 8)
        (set (make-local-variable (intern (format "selfgate-ekbl-mode-%d" (* i 7))))
             (< i 2)))
      (let ((keys (make-string 1000 ?a)))
        (dotimes (_ n)
          (erase-buffer)
          (execute-kbd-macro keys)
          (unless (= (buffer-size) 1000) (error "Keyboard macro lost input"))))))
  (princ "IR-ROW-COMPLETE\n"))

;;; ir-ekbl-row.el ends here
