;;; ir-kbm-row.el --- 200-event keyboard macro row -*- lexical-binding: t; -*-

(defun selfgate-kbm (iterations)
  "Run ITERATIONS of a byte-compiled 200-event motion / insert macro."
  (let* ((map (make-sparse-keymap))
         (macro (make-vector 200 ?a))
         (buffer (get-buffer-create " *selfgate-kbm*"))
         (old-buffer (window-buffer (selected-window))))
    (dotimes (i 100)
      (aset macro (* 2 i) 'left)
      (aset macro (1+ (* 2 i)) ?a))
    (define-key map [left] #'backward-char)
    (define-key map "a" #'self-insert-command)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (erase-buffer)
            (insert "z")
            (goto-char (point-max))
            (use-local-map map))
          (set-window-buffer (selected-window) buffer)
          (let ((step (byte-compile (lambda () (execute-kbd-macro macro)))))
            (unless (byte-code-function-p step)
              (error "Expected a byte-compiled keyboard macro caller"))
            (dotimes (_ iterations)
              (funcall step)))
          ;; Check the entire result and final point outside the timed loop.
          (with-current-buffer buffer
            (unless (and (equal (buffer-string)
                                (concat (make-string (* iterations 100) ?a)
                                        "z"))
                         (= (point) 2))
              (error "Keyboard macro result or point mismatch"))))
      (set-window-buffer (selected-window) old-buffer)
      (when (buffer-live-p buffer) (kill-buffer buffer)))
    (princ "IR-ROW-COMPLETE\n")))
