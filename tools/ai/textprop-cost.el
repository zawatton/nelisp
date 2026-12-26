;;; textprop-cost.el --- census cells for text-property writes -*- lexical-binding: t; -*-

;; Loaded by tools/ai/textprop-cost.py into GNU Emacs and into the runtime.
;; A cell is (OP OBJECT INTERVALS VARIANT).

(require 'bytecomp)
(defvar tpc-object nil)
(defvar tpc-a 0)
(defvar tpc-b 0)
(defvar tpc-markers nil)
(defvar tpc-template nil)
(defvar tpc-sink nil)

(defun tpc-setup (op object n variant)
  "Make the object of a cell: N intervals, for VARIANT."
  (let* ((len (* 5 (max n 40)))
         (mid (* 5 (/ (max n 40) 2))))
    (if (eq object 'str)
        (setq tpc-object (make-string len ?a) tpc-a mid)
      (switch-to-buffer (get-buffer-create "tpc"))
      (buffer-disable-undo)
      (insert (make-string len ?a))
      (setq tpc-object nil tpc-a (1+ mid)))
    (setq tpc-b (+ tpc-a 8))
    (let ((base (if (eq object 'str) 0 1))
          (i 0))
      (while (< i (/ n 2))
        (put-text-property (+ base (* 10 i)) (+ base (* 10 i) 5) 'q i tpc-object)
        (setq i (1+ i))))
    (when (memq op '(remove remove-list))
      (put-text-property tpc-a tpc-b 'p 0 tpc-object))
    (setq tpc-template (propertize "abcdefgh" 'face 'bold))
    (cond ((eq variant 'undo) (buffer-enable-undo))
          ((eq variant 'hooks)
           (add-hook 'before-change-functions #'ignore nil t)
           (add-hook 'after-change-functions #'ignore nil t))
          ((eq variant 'markers)
           (dotimes (i 100) (push (copy-marker (1+ (* i (/ len 100)))) tpc-markers))))
    nil))

(defun tpc-form (op)
  "The body of one iteration of OP; `i' is the iteration number."
  (pcase op
    ('put '(put-text-property tpc-a tpc-b 'p (logand i 1) tpc-object))
    ('put-same '(put-text-property tpc-a tpc-b 'p 0 tpc-object))
    ('add '(add-text-properties tpc-a tpc-b (if (= (logand i 1) 0) '(p 1 r 2) '(p 3 r 4))
                                tpc-object))
    ('set '(set-text-properties tpc-a tpc-b (if (= (logand i 1) 0) '(p 1) '(p 2)) tpc-object))
    ('remove '(progn (put-text-property tpc-a tpc-b 'p 1 tpc-object)
                     (remove-text-properties tpc-a tpc-b '(p nil) tpc-object)))
    ('remove-list '(progn (put-text-property tpc-a tpc-b 'p 1 tpc-object)
                          (remove-list-of-text-properties tpc-a tpc-b '(p) tpc-object)))
    ('face '(progn (set-text-properties tpc-a tpc-b nil tpc-object)
                   (add-face-text-property tpc-a tpc-b 'bold nil tpc-object)))
    ('alter '(alter-text-property tpc-a tpc-b 'p #'ignore tpc-object))
    ('fontlock '(with-silent-modifications
                  (remove-list-of-text-properties tpc-a tpc-b '(face) tpc-object)
                  (put-text-property tpc-a (+ tpc-a 3) 'face 'font-lock-keyword-face tpc-object)
                  (put-text-property (+ tpc-a 4) tpc-b 'face 'font-lock-string-face tpc-object)
                  (put-text-property tpc-a tpc-b 'fontified t tpc-object)))
    ('propertize '(setq tpc-sink (propertize "abcdefgh" 'face 'bold 'p 1)))
    ('insert '(progn (goto-char tpc-a) (insert tpc-template)
                     (delete-region tpc-a (+ tpc-a 8))))
    (_ (error "Unknown op %S" op))))

(defun tpc-run (op count)
  "Run OP COUNT times in a byte-compiled loop; OP nil runs the empty loop."
  (let* ((byte-optimize nil)
         (byte-compile-warnings nil)
         (fn (byte-compile
              `(lambda (n)
                 (let ((i 0))
                   (while (< i n)
                     ,(if op (tpc-form op) nil)
                     (setq i (1+ i))))))))
    (funcall fn count)))
(provide 'textprop-cost)
;;; textprop-cost.el ends here
